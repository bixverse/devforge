# fast pkgdown -----------------------------------------------------------------

#' A faster pkgdown build
#'
#' @description Builds the same site as
#' `pkgdown::build_site_github_pages(install = FALSE)`, with pkgdown itself
#' doing the work. The help files are parsed once and the reference pages spread
#' over several processes, next to the articles, the home page and the news.
#' The markdown copies of the pages and the search index follow, side by side
#' as well.
#'
#' @details What differs from pkgdown:
#'
#' \itemize{
#'   \item The seed is set for each topic, not once for all of them. Examples
#'   with random numbers show other values than a pkgdown build, but the same
#'   ones no matter how the topics were spread.
#'   \item A package website that does not answer is given up on after
#'   `link_timeout` seconds instead of 60. Links to it are left out either way.
#'   \item Every page that fails is reported, not only the first.
#'   \item Threads per process are limited as in [fast_check()].
#'   \item Sites need Bootstrap 5.
#' }
#'
#' This reaches into a few functions that pkgdown and downlit do not export, so
#' a new version of either can break it.
#'
#' @param pkg String. Path to the package root. The package has to be installed.
#' Defaults to `"."`.
#' @param dest_dir String. Where the site goes, relative to `pkg`. Is emptied
#' first. Defaults to `"docs"`.
#' @param examples Boolean. Run the examples. Defaults to `TRUE`.
#' @param run_dont_run Boolean. Run the examples in `\dontrun{}` too. Defaults
#' to `FALSE`.
#' @param seed Integer. Seed for the examples. Defaults to `1014L`.
#' @param jobs Integer. Number of processes. Defaults to the number of cores.
#' @param link_timeout Integer. Seconds to wait for the website of a package
#' that is linked to. Defaults to `5L`.
#' @param cache_dir String. Holds the timings of the last run, which decide what
#' is started first.
#' @param timeout Numeric. Seconds after which a single process is killed.
#' Defaults to `Inf`.
#' @param .verbose Boolean. Report progress. Defaults to `TRUE`.
#'
#' @returns data.frame with the columns `stage` and `seconds`, invisibly.
#'
#' @export
fast_pkgdown <- function(
  pkg = ".",
  dest_dir = "docs",
  examples = TRUE,
  run_dont_run = FALSE,
  seed = 1014L,
  jobs = parallel::detectCores(),
  link_timeout = 5L,
  cache_dir = tools::R_user_dir("devforge", "cache"),
  timeout = Inf,
  .verbose = TRUE
) {
  checkmate::assertFileExists(file.path(pkg, "DESCRIPTION"))
  checkmate::qassert(dest_dir, "S1")
  checkmate::qassert(examples, "B1")
  checkmate::qassert(run_dont_run, "B1")
  checkmate::qassert(seed, "X1")
  checkmate::qassert(jobs, "X1[1,)")
  checkmate::qassert(link_timeout, "X1[1,)")
  checkmate::qassert(cache_dir, "S1")
  checkmate::assertNumber(timeout, lower = 1)
  checkmate::qassert(.verbose, "B1")
  # brings downlit and fs along
  if (!requireNamespace("pkgdown", quietly = TRUE)) {
    stop("`fast_pkgdown()` needs the pkgdown package.", call. = FALSE)
  }

  desc <- read.dcf(file.path(pkg, "DESCRIPTION"))[1L, ]
  run <- list(
    pkg = desc[["Package"]],
    version = desc[["Version"]],
    jobs = as.integer(jobs),
    timeout = timeout,
    verbose = .verbose,
    cache_dir = make_dir(cache_dir),
    check_dir = make_dir(tempfile("fast_pkgdown_")),
    env = c(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  )
  if (!requireNamespace(run$pkg, quietly = TRUE)) {
    stop(sprintf("`%s` has to be installed.", run$pkg), call. = FALSE)
  }

  parsed <- run_stage(run, "parse", {
    site <- pkgdown::as_pkgdown(pkg, override = list(destination = dest_dir))
    if (site$bs_version < 5) {
      stop("`fast_pkgdown()` needs a Bootstrap 5 template.", call. = FALSE)
    }
    pkgdown::clean_site(site)
    pkgdown::init_site(site)
    list(site = site)
  })
  spec <- list(
    pkg = parsed$site,
    examples = examples,
    run_dont_run = run_dont_run,
    seed = as.integer(seed),
    link_timeout = as.integer(link_timeout),
    repos = getOption("repos")
  )
  pages <- run_stage(run, "pages", build_pages(run, spec))
  extras <- run_stage(run, "extras", build_extras(run, spec))
  invisible(rbind(
    parsed$timings,
    pages$timings,
    pool_timings(pages$done),
    extras$timings,
    pool_timings(extras$done)
  ))
}

#' Build everything that does not need the other pages
#'
#' @param run List. The settings assembled by [fast_pkgdown()].
#' @param spec List. What the workers need to know about the site.
#'
#' @returns A list with `done`, the finished jobs.
#'
#' @keywords internal
build_pages <- function(run, spec) {
  checkmate::assertList(run)
  checkmate::assertList(spec)
  own <- file.path(run$check_dir, "site", seq_len(run$jobs))
  purrr::walk(own, make_dir)
  done <- run_site_jobs(
    run,
    spec,
    single = c("articles", "home"),
    shared = "reference",
    destinations = own
  )
  # only the pages, each worker also has a copy of the assets
  built <- file.path(own, "reference")
  target <- make_dir(file.path(spec$pkg$dst_path, "reference"))
  purrr::walk(built[dir.exists(built)], \(dir) {
    file.copy(list.files(dir, full.names = TRUE), target, recursive = TRUE)
  })
  list(done = done)
}

#' Build what is derived from the finished pages
#'
#' @inheritParams build_pages
#'
#' @returns A list with `done`, the finished jobs.
#'
#' @keywords internal
build_extras <- function(run, spec) {
  checkmate::assertList(run)
  checkmate::assertList(spec)
  site <- spec$pkg
  pkgdown <- asNamespace("pkgdown")
  pkgdown$build_sitemap(site)
  # before the redirects add theirs
  spec$pages <- as.character(pkgdown$get_site_paths(site))
  markdown <- !isFALSE(site$meta$`llm-docs`)
  done <- run_site_jobs(
    run,
    spec,
    single = "search",
    shared = if (markdown) "markdown",
    destinations = rep(site$dst_path, run$jobs)
  )
  if (markdown) {
    index <- file.path(
      site$dst_path,
      c("index.md", "reference/index.md", "articles/index.md")
    )
    index <- purrr::map(index[file.exists(index)], \(path) {
      c(readLines(path, warn = FALSE, encoding = "UTF-8"), "")
    })
    writeLines(
      utils::head(purrr::list_c(index), -1L),
      file.path(site$dst_path, "llms.txt"),
      useBytes = TRUE
    )
  }
  pkgdown$check_built_site(site)
  pkgdown$build_github_pages(site)
  list(done = done)
}

#' Run parts of the site build and stop if one of them failed
#'
#' @param run List. The settings assembled by [fast_pkgdown()].
#' @param spec List. What the workers need to know about the site.
#' @param single Character vector. Parts that take one process each.
#' @param shared String or `NULL`. The part that all workers share.
#' @param destinations Character vector. Where each worker of the shared part
#' writes to.
#'
#' @returns List of finished jobs from [run_pool()].
#'
#' @keywords internal
run_site_jobs <- function(run, spec, single, shared, destinations) {
  checkmate::assertList(run)
  checkmate::assertList(spec)
  checkmate::qassert(single, "S+")
  checkmate::qassert(shared, c("0", "S1"))
  checkmate::qassert(destinations, "S+")
  spec_file <- tempfile("spec_", run$check_dir, ".rds")
  saveRDS(spec, spec_file)
  job <- \(id, part, destination) {
    pool_job(
      id = id,
      kind = part,
      command = file.path(R.home("bin"), "Rscript"),
      args = c(
        "--vanilla",
        runner("site.R"),
        part,
        spec_file,
        make_dir(file.path(run$check_dir, "claims", part)),
        seconds_file(run, part),
        destination
      ),
      wd = run$check_dir,
      log = file.path(run$check_dir, paste0(id, ".log"))
    )
  }
  done <- run_pool(
    run,
    c(
      purrr::map(single, \(part) job(part, part, spec$pkg$dst_path)),
      if (!is.null(shared)) {
        purrr::imap(destinations, \(destination, i) {
          job(sprintf("%s_%d", shared, i), shared, destination)
        })
      }
    )
  )
  tasks <- if (is.null(shared)) {
    list()
  } else {
    read_claims(file.path(run$check_dir, "claims", shared))
  }
  if (length(tasks) > 0L) {
    save_seconds(seconds_file(run, shared), tasks)
  }
  problems <- find_problems(tasks, done)
  if (length(problems) > 0L) {
    stop(
      paste(c("The site could not be built.", problems), collapse = "\n"),
      call. = FALSE
    )
  }
  done
}
