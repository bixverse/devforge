# Worker for fast_pkgdown(), builds one part of the site.
#
# Usage: Rscript site.R <part> <spec.rds> <claims dir> <seconds> <destination>
# The part parse saves the pkgdown object to the destination. The parts
# reference and markdown are shared between several workers. Those of
# reference write to a destination of their own, because htmltools replaces the
# files of a widget each time an example prints one.

local({
  args <- commandArgs(TRUE)
  part <- args[[1L]]
  spec <- readRDS(args[[2L]])
  claims <- args[[3L]]
  seconds <- args[[4L]]
  destination <- args[[5L]]
  options(repos = spec$repos)

  # The first part, the others get what it saved to the destination. pkgdown
  # starts quarto for each vignette to read its title, one after the other.
  if (part == "parse") {
    quarto_inspect <- getFromNamespace("quarto_inspect", "quarto")
    vignettes <- list.files(
      file.path(spec$path, "vignettes"),
      pattern = "\\.qmd$",
      recursive = TRUE,
      full.names = TRUE
    )
    # as in pkgdown, files with an underscore are not vignettes
    vignettes <- vignettes[!grepl("(^|/)_", sub(spec$path, "", vignettes))]
    known <- parallel::mclapply(
      vignettes,
      quarto_inspect,
      mc.cores = if (.Platform$OS.type == "windows") 1L else spec$jobs
    )
    names(known) <- normalizePath(vignettes)
    utils::assignInNamespace(
      "quarto_inspect",
      \(input = ".", ...) {
        res <- known[[normalizePath(input)]]
        if (is.list(res)) res else quarto_inspect(input, ...)
      },
      "quarto"
    )
    site <- pkgdown::as_pkgdown(
      spec$path,
      override = list(destination = spec$dest_dir)
    )
    if (site$bs_version < 5) {
      stop("`fast_pkgdown()` needs a Bootstrap 5 template.", call. = FALSE)
    }
    pkgdown::clean_site(site)
    pkgdown::init_site(site)
    saveRDS(site, destination)
    quit(status = 0L)
  }

  pkg <- spec$pkg
  pkg$dst_path <- fs::path_abs(destination)

  this <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
  source(file.path(dirname(this), "claims.R"), local = TRUE)
  pkgdown <- asNamespace("pkgdown")

  # Autolinking asks the website of every package it meets for a pkgdown.yml. A
  # site that is down would hold the build for the 60 seconds R waits.
  fetch_yaml <- getFromNamespace("fetch_yaml", "downlit")
  utils::assignInNamespace(
    "fetch_yaml",
    \(url) {
      old <- options(timeout = spec$link_timeout)
      on.exit(options(old))
      fetch_yaml(url)
    },
    "downlit"
  )

  # navbar, footer and dependencies are the same for every page of a depth, but
  # get assembled for each one
  data_template <- pkgdown$data_template
  templates <- list()
  utils::assignInNamespace(
    "data_template",
    \(pkg = ".", depth = 0L) {
      key <- paste0("depth_", depth)
      if (is.null(templates[[key]])) {
        templates[[key]] <<- data_template(pkg, depth = depth)
      }
      templates[[key]]
    },
    "pkgdown"
  )

  build_reference <- function() {
    tasks <- order_tasks(pkg$topics$name, seconds)
    if (all_claimed(tasks, claims)) {
      return(invisible())
    }
    pkg <- pkgdown$section_init(pkg, "reference")
    env <- if (spec$examples) {
      pkgdown$examples_env(pkg, seed = spec$seed, devel = FALSE)
    }
    claim_tasks(tasks, claims, \(task) {
      # per topic, or the output would depend on who got which topics before
      set.seed(spec$seed)
      if (requireNamespace("htmlwidgets", quietly = TRUE)) {
        htmlwidgets::setWidgetIdSeed(spec$seed)
      }
      row <- pkg$topics[match(task, pkg$topics$name), ]
      pkgdown$build_reference_topic(
        purrr::transpose(row)[[1L]],
        pkg = pkg,
        lazy = FALSE,
        examples_env = env,
        run_dont_run = spec$run_dont_run
      )
      character()
    })
  }

  build_markdown <- function() {
    tasks <- order_tasks(spec$pages, seconds)
    claim_tasks(tasks, claims, \(task) {
      page <- fs::path(pkg$dst_path, task)
      pkgdown$convert_md(
        page,
        fs::path_ext_set(page, "md"),
        pkgdown$full_url(pkg, task)
      )
      character()
    })
  }

  switch(
    part,
    reference = build_reference(),
    markdown = build_markdown(),
    articles = {
      pkgdown::build_articles(pkg, lazy = FALSE, quiet = FALSE)
      pkgdown::build_tutorials(pkg)
    },
    home = {
      pkgdown::build_home(pkg, preview = FALSE)
      pkgdown::build_news(pkg)
      # no topics leaves the index and the figures
      pkgdown::build_reference(pkg, examples = FALSE, topics = character())
    },
    search = {
      pkgdown::build_redirects(pkg)
      pkgdown::build_search(pkg)
    }
  )
})
