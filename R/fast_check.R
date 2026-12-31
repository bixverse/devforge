# fast check -------------------------------------------------------------------

# Ported from fastrcmdcheck (https://github.com/grantn5/fastrcmdcheck),
# MIT, Copyright (c) 2026 Grant Neilson.

#' A faster R CMD check
#'
#' @description Runs the checks of `R CMD check` with less waiting. The package
#' is compiled once, then R's own static checks, the tests, the examples and
#' the vignettes run side by side against that one installation. Tests and
#' examples are spread over several processes that each pick up the next file
#' when they are done with the last one, slowest first once `cache_dir` holds
#' the timings of an earlier run.
#'
#' With `sccache` on the `PATH`, Rust crates are cached between runs. This
#' includes packages with the rextendr Makevars, whose `--print` flag otherwise
#' stops sccache from caching any of them.
#'
#' @details What differs from `R CMD check`:
#'
#' \itemize{
#'   \item Test files run in separate processes, so a file that relies on what
#'   an earlier one left behind can fail. Suites are only split up when the
#'   driver in `tests/` is a plain `tinytest::test_package("pkg")` or
#'   `testthat::test_check("pkg")`, any other script runs as is.
#'   \item Examples do not get compared to `.Rout.save` files or timed.
#'   \item Vignettes are built once, the consistency checks on `inst/doc` are
#'   skipped.
#'   \item Threads per process are limited to the cores divided by `jobs`, but
#'   at least two. `RAYON_NUM_THREADS`, `OMP_NUM_THREADS`,
#'   `OPENBLAS_NUM_THREADS` and `VECLIB_MAXIMUM_THREADS` are left alone if set.
#' }
#'
#' @param pkg String. Path to the package root. Defaults to `"."`.
#' @param args Character vector. Arguments for `R CMD check`, for example
#' `"--as-cran"`. Defaults to `"--no-manual"`.
#' @param build_args Character vector. Arguments for `R CMD build`. Defaults to
#' `"--no-manual"`.
#' @param tests Boolean. Run the tests. Defaults to `TRUE`.
#' @param examples Boolean. Run the examples. Defaults to `TRUE`.
#' @param vignettes Boolean. Build the vignettes. Defaults to `TRUE`.
#' @param jobs Integer. Number of processes and compile jobs. Defaults to the
#' number of cores.
#' @param cache_dir String. Holds the staged sources, the timings and, unless
#' sccache is configured already, its cache. Persist this one between CI runs.
#' @param check_dir String or `NULL`. Where the logs go. `NULL` uses a
#' temporary directory.
#' @param error_on String. Raise an R error for problems at or above this level.
#' One of `c("never", "error", "warning", "note")`.
#' @param timeout Numeric. Seconds after which a single process is killed.
#' Defaults to `Inf`.
#' @param .verbose Boolean. Report progress and print the result. Defaults to
#' `TRUE`.
#'
#' @returns A `FastCheck` object, invisibly. A list with
#' \itemize{
#'   \item package - String. Name of the package.
#'   \item version - String. Version of the package.
#'   \item checks - data.frame with the columns `check`, `status`, `details`.
#'   \item errors, warnings, notes - Character vectors with the problems.
#'   \item timings - data.frame with the columns `stage` and `seconds`. Also
#'   written to `timings.csv` in `check_dir`.
#'   \item check_dir - String. Where the logs are.
#' }
#'
#' @export
fast_check <- function(
  pkg = ".",
  args = "--no-manual",
  build_args = "--no-manual",
  tests = TRUE,
  examples = TRUE,
  vignettes = TRUE,
  jobs = parallel::detectCores(),
  cache_dir = tools::R_user_dir("devforge", "cache"),
  check_dir = NULL,
  error_on = c("never", "error", "warning", "note"),
  timeout = Inf,
  .verbose = TRUE
) {
  error_on <- match.arg(error_on)
  checkmate::assertFileExists(file.path(pkg, "DESCRIPTION"))
  checkmate::qassert(args, "S*")
  checkmate::qassert(build_args, "S*")
  checkmate::qassert(tests, "B1")
  checkmate::qassert(examples, "B1")
  checkmate::qassert(vignettes, "B1")
  checkmate::qassert(jobs, "X1[1,)")
  checkmate::qassert(cache_dir, "S1")
  checkmate::qassert(check_dir, c("0", "S1"))
  checkmate::assertChoice(error_on, c("never", "error", "warning", "note"))
  checkmate::assertNumber(timeout, lower = 1)
  checkmate::qassert(.verbose, "B1")

  desc <- read.dcf(file.path(pkg, "DESCRIPTION"))[1L, ]
  run <- list(
    pkg = desc[["Package"]],
    version = desc[["Version"]],
    jobs = as.integer(jobs),
    timeout = timeout,
    verbose = .verbose,
    cache_dir = make_dir(cache_dir),
    check_dir = make_dir(check_dir %||% tempfile("fast_check_"))
  )
  run$lib <- make_dir(file.path(run$check_dir, "lib"))
  run$env <- c(
    R_LIBS = paste(c(run$lib, .libPaths()), collapse = .Platform$path.sep),
    # asks up to three time servers in turn, a minute each when firewalled
    `_R_CHECK_SYSTEM_CLOCK_` = Sys.getenv("_R_CHECK_SYSTEM_CLOCK_", "FALSE")
  )

  built <- run_stage(run, "build", check_build(run, pkg, build_args))
  timings <- built$timings
  checks <- built$checks
  if (is.null(checks)) {
    stage <- stage_sources(run, built$tarball)
    installed <- run_stage(run, "install", check_install(run, stage))
    timings <- rbind(timings, installed$timings)
    checks <- installed$checks
  }
  if (is.null(checks)) {
    donttest <- any(c("--as-cran", "--run-donttest") %in% args)
    jobs_list <- c(
      list(static_job(run, built$tarball, installed$log, args)),
      if (vignettes) vignette_jobs(run, stage, desc),
      if (tests) test_jobs(run, stage),
      if (examples) worker_jobs(run, "examples", source = donttest)
    )
    res <- run_stage(run, "checks", list(done = run_pool(run, jobs_list)))
    timings <- rbind(timings, res$timings, pool_timings(res$done))
    checks <- rbind(collect_static(run), collect_jobs(run, res$done))
  }

  utils::write.csv(
    timings,
    file.path(run$check_dir, "timings.csv"),
    row.names = FALSE
  )
  res <- new_fast_check(run, checks, timings)
  if (.verbose) {
    print(res)
  }
  counts <- lengths(res[c("errors", "warnings", "notes")])
  levels <- match(error_on, c("never", "error", "warning", "note")) - 1L
  if (sum(counts[seq_len(levels)]) > 0L) {
    stop(
      sprintf(
        "Check found %d error(s), %d warning(s) and %d note(s).",
        counts[[1L]],
        counts[[2L]],
        counts[[3L]]
      ),
      call. = FALSE
    )
  }
  invisible(res)
}

# stages -----------------------------------------------------------------------

#' Run and time one stage of the check
#'
#' @param run List. The settings assembled by [fast_check()].
#' @param stage String. Name of the stage.
#' @param expr Expression that returns a list.
#'
#' @returns The list, with a `timings` data.frame added.
#'
#' @keywords internal
run_stage <- function(run, stage, expr) {
  checkmate::assertList(run)
  checkmate::qassert(stage, "S1")
  if (run$verbose) {
    message(sprintf("%s %s: %s", run$pkg, run$version, stage))
  }
  # expr is a promise, this is where the work happens
  seconds <- system.time(res <- expr)[["elapsed"]]
  if (run$verbose) {
    message(sprintf("  done in %.1fs", seconds))
  }
  res$timings <- data.frame(stage = stage, seconds = seconds)
  res
}

#' Build the source tarball
#'
#' @param run List. The settings assembled by [fast_check()].
#' @param pkg String. Path to the package root.
#' @param build_args Character vector. Arguments for `R CMD build`.
#'
#' @returns A list with `tarball` and `checks`, the latter `NULL` on success.
#'
#' @keywords internal
check_build <- function(run, pkg, build_args) {
  checkmate::assertList(run)
  checkmate::assertDirectoryExists(pkg)
  checkmate::qassert(build_args, "S*")
  out <- run_r(
    run,
    c(
      "build",
      # built later on, against the installed package
      union(build_args, "--no-build-vignettes"),
      normalizePath(pkg)
    ),
    log = "00build.log"
  )
  tarball <- file.path(
    run$check_dir,
    sprintf("%s_%s.tar.gz", run$pkg, run$version)
  )
  failed <- out$status != 0L || !file.exists(tarball)
  list(
    tarball = tarball,
    checks = if (failed) {
      check_row("checking package build", "ERROR", tail_log(out$log))
    }
  )
}

#' Install the package once, with the compiler caches in place
#'
#' @param run List. The settings assembled by [fast_check()].
#' @param stage String. Path to the staged sources.
#'
#' @returns A list with `log` and `checks`, the latter `NULL` on success.
#'
#' @keywords internal
check_install <- function(run, stage) {
  checkmate::assertList(run)
  checkmate::assertDirectoryExists(stage)
  out <- run_r(
    run,
    c(
      "INSTALL",
      paste0("--library=", run$lib),
      "--no-multiarch",
      "--no-html",
      stage
    ),
    log = "00install.out",
    env = c(
      compile_env(run),
      # the 'checking compiled code' step reads these
      `_R_SHLIB_BUILD_OBJECTS_SYMBOL_TABLES_` = "TRUE"
    )
  )
  list(
    log = out$log,
    checks = if (out$status != 0L) {
      check_row(
        sprintf("checking whether package '%s' can be installed", run$pkg),
        "ERROR",
        tail_log(out$log, 40L)
      )
    }
  )
}

#' Unpack the tarball to a path that is the same on every run
#'
#' @description Absolute paths are part of what sccache hashes, so a temporary
#' directory would miss the cache each time.
#'
#' @param run List. The settings assembled by [fast_check()].
#' @param tarball String. Path to the source tarball.
#'
#' @returns String. Path to the unpacked package.
#'
#' @keywords internal
stage_sources <- function(run, tarball) {
  checkmate::assertList(run)
  checkmate::assertFileExists(tarball)
  root <- make_dir(file.path(run$cache_dir, "stage"))
  stage <- file.path(root, run$pkg)
  unlink(stage, recursive = TRUE, force = TRUE)
  utils::untar(tarball, exdir = root)
  stage
}

#' Environment variables for a parallel and cached compile
#'
#' @param run List. The settings assembled by [fast_check()].
#'
#' @returns Named character vector.
#'
#' @keywords internal
compile_env <- function(run) {
  checkmate::assertList(run)
  env <- c(
    MAKEFLAGS = sprintf("-j%d", run$jobs),
    CARGO_BUILD_JOBS = as.character(run$jobs)
  )
  sccache <- Sys.which("sccache")[[1L]]
  wrapper <- Sys.getenv("RUSTC_WRAPPER")
  # somebody else's wrapper is not ours to replace
  if (!nzchar(sccache) || !basename(wrapper) %in% c("", "sccache")) {
    return(env)
  }
  # cargo cannot launch a shell script on Windows
  if (.Platform$OS.type == "windows") {
    env <- c(env, RUSTC_WRAPPER = sccache)
  } else {
    shim <- file.path(run$cache_dir, "rustc-wrapper.sh")
    file.copy(runner("rustc-wrapper.sh"), shim, overwrite = TRUE)
    Sys.chmod(shim, "0755")
    env <- c(env, RUSTC_WRAPPER = shim, DEVFORGE_SCCACHE = sccache)
  }
  configured <- nzchar(Sys.getenv(c("SCCACHE_DIR", "SCCACHE_GHA_ENABLED")))
  if (!any(configured)) {
    env <- c(env, SCCACHE_DIR = file.path(run$cache_dir, "sccache"))
  }
  # Started by the compilation, the server would be cleaned up along with it and
  # lose what it is still writing. Fails if there is one already, which is fine.
  processx::run(
    sccache,
    "--start-server",
    env = c("current", env),
    stdout = NULL,
    stderr = NULL,
    error_on_status = FALSE
  )
  env
}

# jobs -------------------------------------------------------------------------

#' Describe a process for the pool
#'
#' @param id String. Unique name of the job.
#' @param kind String. What the job belongs to in the report.
#' @param command String. The executable.
#' @param args Character vector. Its arguments.
#' @param wd String. Working directory.
#' @param log String. File that receives stdout and stderr.
#'
#' @returns A list with the arguments.
#'
#' @keywords internal
pool_job <- function(id, kind, command, args, wd, log) {
  checkmate::qassert(id, "S1")
  checkmate::qassert(kind, "S1")
  checkmate::qassert(command, "S1")
  checkmate::qassert(args, "S+")
  checkmate::assertDirectoryExists(wd)
  checkmate::qassert(log, "S1")
  list(
    id = id,
    kind = kind,
    command = command,
    args = args,
    wd = wd,
    log = log
  )
}

#' The job for the static checks of R CMD check
#'
#' @param run List. The settings assembled by [fast_check()].
#' @param tarball String. Path to the source tarball.
#' @param install_log String. Path to the log of the installation.
#' @param args Character vector. Arguments for `R CMD check`.
#'
#' @returns A [pool_job()].
#'
#' @keywords internal
static_job <- function(run, tarball, install_log, args) {
  checkmate::assertList(run)
  checkmate::assertFileExists(tarball)
  checkmate::assertFileExists(install_log)
  checkmate::qassert(args, "S*")
  pool_job(
    id = "static",
    kind = "static",
    command = file.path(R.home("bin"), "R"),
    args = c(
      "CMD",
      "check",
      paste0("--install=check:", install_log),
      paste0("--library=", run$lib),
      "--no-build-vignettes",
      "--ignore-vignettes",
      "--no-tests",
      "--no-examples",
      args,
      tarball
    ),
    wd = run$check_dir,
    log = file.path(run$check_dir, "00static.log")
  )
}

#' Jobs for the tests of a package
#'
#' @param run List. The settings assembled by [fast_check()].
#' @param stage String. Path to the staged sources.
#'
#' @returns List of [pool_job()].
#'
#' @keywords internal
test_jobs <- function(run, stage) {
  checkmate::assertList(run)
  checkmate::assertDirectoryExists(stage)
  test_dir <- file.path(stage, "tests")
  drivers <- list.files(test_dir, pattern = "\\.[rR]$")
  purrr::list_flatten(purrr::map(drivers, \(driver) {
    code <- readLines(file.path(test_dir, driver), warn = FALSE)
    kind <- driver_kind(code, run$pkg)
    source <- switch(
      kind,
      tinytest = file.path(run$lib, run$pkg, "tinytest"),
      testthat = file.path(test_dir, "testthat"),
      test_dir
    )
    if (kind != "script") {
      return(worker_jobs(run, kind, source = source))
    }
    wd <- copy_into(source, run, driver)
    list(pool_job(
      id = driver,
      kind = "tests",
      command = file.path(R.home("bin"), "Rscript"),
      args = c("--vanilla", driver),
      wd = wd,
      log = file.path(dirname(wd), "test.log")
    ))
  }))
}

#' Work out whether a test driver can be split up
#'
#' @param code Character vector. The lines of the driver.
#' @param pkg String. Name of the package.
#'
#' @returns String. One of `c("tinytest", "testthat", "script")`.
#'
#' @keywords internal
driver_kind <- function(code, pkg) {
  checkmate::qassert(code, "S*")
  checkmate::qassert(pkg, "S1")
  code <- paste(sub("#.*$", "", code), collapse = "\n")
  # any further argument could change what runs, so only the bare call counts
  calls <- sprintf(
    "%s\\(\\s*[\"']%s[\"']\\s*\\)",
    c(tinytest = "test_package", testthat = "test_check"),
    gsub(".", "\\.", pkg, fixed = TRUE)
  )
  hit <- purrr::map_lgl(calls, \(call) grepl(call, code))
  c("tinytest", "testthat", "script")[c(which(hit), 3L)[[1L]]]
}

#' Jobs for workers that share a list of tasks
#'
#' @param run List. The settings assembled by [fast_check()].
#' @param kind String. One of `c("tinytest", "testthat", "examples")`.
#' @param source String. Directory with the tests, of which every worker gets
#' its own copy. For examples a boolean, whether to run `\donttest{}` code.
#'
#' @returns List of [pool_job()].
#'
#' @keywords internal
worker_jobs <- function(run, kind, source) {
  checkmate::assertList(run)
  checkmate::assertChoice(kind, c("tinytest", "testthat", "examples"))
  checkmate::qassert(source, c("S1", "B1"))
  claims <- make_dir(file.path(run$check_dir, "claims", kind))
  purrr::map(seq_len(run$jobs), \(i) {
    id <- sprintf("%s_%d", kind, i)
    if (is.character(source)) {
      source <- copy_into(source, run, id)
      wd <- source
    } else {
      wd <- make_dir(file.path(run$check_dir, "work", id))
    }
    pool_job(
      id = id,
      kind = kind,
      command = file.path(R.home("bin"), "Rscript"),
      args = c(
        "--vanilla",
        runner("worker.R"),
        kind,
        run$pkg,
        run$lib,
        claims,
        seconds_file(run, kind),
        source
      ),
      wd = wd,
      log = file.path(run$check_dir, paste0(id, ".log"))
    )
  })
}

#' Jobs for the vignettes, one each
#'
#' @param run List. The settings assembled by [fast_check()].
#' @param stage String. Path to the staged sources.
#' @param desc Named character vector. The DESCRIPTION fields.
#'
#' @returns List of [pool_job()].
#'
#' @keywords internal
vignette_jobs <- function(run, stage, desc) {
  checkmate::assertList(run)
  checkmate::assertDirectoryExists(stage)
  checkmate::assertCharacter(desc, names = "unique")
  docs <- tools::pkgVignettes(dir = stage)$docs
  builders <- if ("VignetteBuilder" %in% names(desc)) {
    gsub("\\s", "", desc[["VignetteBuilder"]])
  } else {
    ""
  }
  purrr::map(docs, \(doc) {
    id <- basename(doc)
    wd <- copy_into(dirname(doc), run, id)
    pool_job(
      id = id,
      kind = "vignettes",
      command = file.path(R.home("bin"), "Rscript"),
      args = c("--vanilla", runner("vignette.R"), id, builders),
      wd = wd,
      log = file.path(run$check_dir, paste0(id, ".log"))
    )
  })
}

# pool -------------------------------------------------------------------------

#' Run jobs side by side
#'
#' @description Starts the jobs in the order given, never more than `run$jobs`
#' at once.
#'
#' @param run List. The settings assembled by [fast_check()].
#' @param jobs List of [pool_job()].
#'
#' @returns The jobs, with `status` and `seconds` added. The status is `NA` for
#' a job that hit the timeout.
#'
#' @keywords internal
run_pool <- function(run, jobs) {
  checkmate::assertList(run)
  checkmate::assertList(jobs, min.len = 1L)
  # never one thread: races cannot show up and code that splits its work by
  # thread count would take a path that users do not
  threads <- as.character(max(2L, parallel::detectCores() %/% run$jobs))
  limits <- c(
    "RAYON_NUM_THREADS",
    "OMP_NUM_THREADS",
    "OPENBLAS_NUM_THREADS",
    "VECLIB_MAXIMUM_THREADS"
  )
  limits <- limits[!nzchar(Sys.getenv(limits))]
  env <- c(
    "current",
    run$env,
    `_R_CHECK_PACKAGE_NAME_` = run$pkg,
    stats::setNames(rep(threads, length(limits)), limits)
  )
  running <- list()
  done <- list()
  while (length(jobs) > 0L || length(running) > 0L) {
    while (length(jobs) > 0L && length(running) < run$jobs) {
      job <- jobs[[1L]]
      jobs <- jobs[-1L]
      job$process <- processx::process$new(
        job$command,
        job$args,
        wd = job$wd,
        env = env,
        stdout = job$log,
        stderr = "2>&1",
        cleanup_tree = TRUE
      )
      job$start <- proc.time()[["elapsed"]]
      running[[job$id]] <- job
    }
    processx::poll(
      purrr::map(running, \(job) job$process$get_poll_connection()),
      200L
    )
    for (job in running) {
      job$seconds <- proc.time()[["elapsed"]] - job$start
      expired <- job$seconds > run$timeout && job$process$is_alive()
      if (expired) {
        job$process$kill_tree()
        job$process$wait()
      }
      if (job$process$is_alive()) {
        next
      }
      job$status <- if (expired) NA_integer_ else job$process$get_exit_status()
      job$process <- NULL
      running[[job$id]] <- NULL
      done[[job$id]] <- job
      if (run$verbose) {
        message(sprintf("  %-28s %6.1fs", job$id, job$seconds))
      }
    }
  }
  done
}

#' Time spent per process
#'
#' @param done List. What [run_pool()] returned.
#'
#' @returns data.frame with the columns `stage` and `seconds`.
#'
#' @keywords internal
pool_timings <- function(done) {
  checkmate::assertList(done, names = "unique")
  data.frame(
    stage = paste0("checks/", names(done)),
    seconds = purrr::map_dbl(done, "seconds"),
    row.names = NULL
  )
}

# results ----------------------------------------------------------------------

#' One line of the check report
#'
#' @param check String. What was checked.
#' @param status String. One of `c("OK", "NOTE", "WARNING", "ERROR")`, or any
#' other status `R CMD check` prints.
#' @param details Character vector. The output, collapsed into one string.
#'
#' @returns data.frame with one row.
#'
#' @keywords internal
check_row <- function(check, status, details = character()) {
  checkmate::qassert(check, "S1")
  checkmate::qassert(status, "S1")
  checkmate::qassert(details, "S*")
  data.frame(
    check = check,
    status = status,
    details = paste(details, collapse = "\n")
  )
}

#' Read the log of R CMD check
#'
#' @param lines Character vector. The lines of `00check.log`.
#'
#' @returns data.frame with the columns `check`, `status` and `details`.
#'
#' @keywords internal
parse_check_log <- function(lines) {
  checkmate::qassert(lines, "S*")
  statuses <- "(OK|NOTE|WARNING|ERROR|NONE|SKIPPED|INFO)"
  inline <- paste0("\\s*\\.\\.\\.\\s*(\\[[^]]*\\]\\s*)?", statuses, "\\s*$")
  own_line <- paste0("^\\s*", statuses, "\\s*$")
  lines <- lines[!startsWith(lines, "Status:")]
  block <- cumsum(startsWith(lines, "* "))
  blocks <- split(lines[block > 0L], block[block > 0L])
  purrr::list_rbind(purrr::map(unname(blocks), \(block) {
    head <- sub("^\\* ", "", block[[1L]])
    body <- block[-1L]
    if (grepl(inline, head)) {
      status <- sub(paste0("^.*", statuses, "\\s*$"), "\\1", head)
      return(check_row(sub(inline, "", head), status, body))
    }
    # checks that print while they run put the status on a line of its own
    hit <- grep(own_line, body)
    if (length(hit) == 0L) {
      return(NULL)
    }
    check_row(
      sub("\\s*\\.\\.\\.\\s*$", "", head),
      trimws(body[[hit[[1L]]]]),
      body[-hit[[1L]]]
    )
  }))
}

#' Collect the static checks
#'
#' @param run List. The settings assembled by [fast_check()].
#'
#' @returns data.frame with the columns `check`, `status` and `details`.
#'
#' @keywords internal
collect_static <- function(run) {
  checkmate::assertList(run)
  log <- file.path(run$check_dir, paste0(run$pkg, ".Rcheck"), "00check.log")
  if (!file.exists(log)) {
    return(check_row(
      "checking static checks",
      "ERROR",
      tail_log(file.path(run$check_dir, "00static.log"))
    ))
  }
  parse_check_log(readLines(log, warn = FALSE, encoding = "UTF-8"))
}

#' Collect everything that ran next to the static checks
#'
#' @param run List. The settings assembled by [fast_check()].
#' @param done List. What [run_pool()] returned.
#'
#' @returns data.frame with one row per kind of job.
#'
#' @keywords internal
collect_jobs <- function(run, done) {
  checkmate::assertList(run)
  checkmate::assertList(done, names = "unique")
  kinds <- purrr::map_chr(done, "kind")
  # a check that died early leaves a log that looks fine up to that point
  static <- done$static
  crashed <- !identical(static$status, 0L) &&
    !any(collect_static(run)$status == "ERROR")
  purrr::list_rbind(c(
    if (crashed) {
      list(check_row("checking static checks", "ERROR", tail_log(static$log)))
    },
    purrr::map(setdiff(unique(kinds), "static"), \(kind) {
      tasks <- read_claims(file.path(run$check_dir, "claims", kind))
      if (length(tasks) > 0L) {
        save_seconds(seconds_file(run, kind), tasks)
      }
      problems <- find_problems(tasks, done[kinds == kind])
      check_row(
        paste("checking", kind),
        if (length(problems) > 0L) "ERROR" else "OK",
        problems
      )
    })
  ))
}

#' Read what the workers recorded
#'
#' @param claims String. Directory with the claims, may not exist.
#'
#' @returns List with one element per task: `task`, `problems` and `seconds`.
#' The latter is `NA` for a task that never finished.
#'
#' @keywords internal
read_claims <- function(claims) {
  checkmate::qassert(claims, "S1")
  purrr::map(list.files(claims, full.names = TRUE), \(dir) {
    result <- file.path(dir, "result.rds")
    res <- if (file.exists(result)) {
      readRDS(result)
    } else {
      list(
        problems = "The process ended before this was finished.",
        seconds = NA_real_
      )
    }
    c(task = readLines(file.path(dir, "task")), res)
  })
}

#' Collect what went wrong
#'
#' @param tasks List. What [read_claims()] returned.
#' @param done List. Finished jobs from [run_pool()].
#'
#' @returns Character vector, empty if all is well.
#'
#' @keywords internal
find_problems <- function(tasks, done) {
  checkmate::assertList(tasks)
  checkmate::assertList(done)
  failed <- purrr::keep(tasks, \(task) length(task$problems) > 0L)
  as.character(purrr::list_c(c(
    purrr::map(failed, \(task) {
      c(paste0(task$task, ":"), indent(task$problems))
    }),
    purrr::map(unname(done), job_problems)
  )))
}

#' Remember how long the tasks took for the next run
#'
#' @param path String. The file to write.
#' @param tasks List. What [read_claims()] returned.
#'
#' @returns `path`, invisibly.
#'
#' @keywords internal
save_seconds <- function(path, tasks) {
  checkmate::qassert(path, "S1")
  checkmate::assertList(tasks)
  seconds <- stats::setNames(
    purrr::map_dbl(tasks, "seconds"),
    purrr::map_chr(tasks, "task")
  )
  saveRDS(seconds, path)
  invisible(path)
}

#' File with how long the tasks of a kind took last time
#'
#' @param run List. The settings assembled by [fast_check()].
#' @param kind String. What the tasks are, for example `"tinytest"`.
#'
#' @returns String.
#'
#' @keywords internal
seconds_file <- function(run, kind) {
  checkmate::assertList(run)
  checkmate::qassert(kind, "S1")
  dir <- make_dir(file.path(run$cache_dir, "seconds"))
  file.path(dir, sprintf("%s_%s.rds", run$pkg, kind))
}

#' Describe a job that did not exit cleanly
#'
#' @param job List. A finished job from [run_pool()].
#'
#' @returns Character vector, empty if all is well.
#'
#' @keywords internal
job_problems <- function(job) {
  checkmate::assertList(job)
  if (identical(job$status, 0L)) {
    return(character())
  }
  reason <- if (is.na(job$status)) {
    "timed out"
  } else {
    sprintf("exited with status %d", job$status)
  }
  c(sprintf("%s %s:", job$id, reason), indent(tail_log(job$log)))
}

#' Assemble the result
#'
#' @param run List. The settings assembled by [fast_check()].
#' @param checks data.frame with the columns `check`, `status` and `details`.
#' @param timings data.frame with the columns `stage` and `seconds`.
#'
#' @returns A `FastCheck` object.
#'
#' @keywords internal
new_fast_check <- function(run, checks, timings) {
  checkmate::assertList(run)
  checkmate::assertDataFrame(checks)
  checkmate::assertDataFrame(timings)
  pick <- \(status) {
    hit <- checks[checks$status == status, ]
    trimws(sprintf("%s ... %s\n%s", hit$check, status, hit$details), "right")
  }
  structure(
    list(
      package = run$pkg,
      version = run$version,
      checks = checks,
      errors = pick("ERROR"),
      warnings = pick("WARNING"),
      notes = pick("NOTE"),
      timings = timings,
      check_dir = run$check_dir
    ),
    class = "FastCheck"
  )
}

#' Print a check result
#'
#' @param x A `FastCheck` object from [fast_check()].
#' @param ... Not used.
#'
#' @returns `x`, invisibly.
#'
#' @keywords internal
#'
#' @export
print.FastCheck <- function(x, ...) {
  checkmate::assertClass(x, "FastCheck")
  stages <- x$timings[!grepl("/", x$timings$stage, fixed = TRUE), ]
  cat(
    c(x$notes, x$warnings, x$errors),
    sprintf(
      "%s %s: %d error(s), %d warning(s), %d note(s) in %.1fs (%s)",
      x$package,
      x$version,
      length(x$errors),
      length(x$warnings),
      length(x$notes),
      sum(stages$seconds),
      toString(sprintf("%s %.1fs", stages$stage, stages$seconds))
    ),
    paste("Logs:", x$check_dir),
    sep = "\n\n"
  )
  cat("\n")
  invisible(x)
}

# helpers ----------------------------------------------------------------------

#' Create a directory and return its full path
#'
#' @param path String. The directory.
#'
#' @returns String. The normalised path.
#'
#' @keywords internal
make_dir <- function(path) {
  checkmate::qassert(path, "S1")
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  normalizePath(path, winslash = "/", mustWork = TRUE)
}

#' Give a job its own copy of a directory
#'
#' @param source String. The directory to copy.
#' @param run List. The settings assembled by [fast_check()].
#' @param id String. The job the copy is for.
#'
#' @returns String. Path to the copy.
#'
#' @keywords internal
copy_into <- function(source, run, id) {
  checkmate::assertDirectoryExists(source)
  checkmate::assertList(run)
  checkmate::qassert(id, "S1")
  target <- make_dir(file.path(run$check_dir, "work", id))
  file.copy(source, target, recursive = TRUE, copy.date = TRUE)
  file.path(target, basename(source))
}

#' Path to a script in `inst/runners`
#'
#' @param name String. The file name.
#'
#' @returns String.
#'
#' @keywords internal
runner <- function(name) {
  checkmate::qassert(name, "S1")
  system.file("runners", name, package = "devforge", mustWork = TRUE)
}

#' Run an R CMD tool in the check directory
#'
#' @param run List. The settings assembled by [fast_check()].
#' @param args Character vector. The tool and its arguments.
#' @param log String. Name of the log file.
#' @param env Named character vector. Further environment variables.
#'
#' @returns A list with `status` and `log`, the path to the log file.
#'
#' @keywords internal
run_r <- function(run, args, log, env = character()) {
  checkmate::assertList(run)
  checkmate::qassert(args, "S+")
  checkmate::qassert(log, "S1")
  checkmate::qassert(env, "S*")
  log <- file.path(run$check_dir, log)
  out <- processx::run(
    file.path(R.home("bin"), "R"),
    c("CMD", args),
    wd = run$check_dir,
    env = c("current", run$env, env),
    stdout = log,
    stderr = "2>&1",
    timeout = run$timeout,
    error_on_status = FALSE,
    cleanup_tree = TRUE
  )
  list(status = if (out$timeout) NA_integer_ else out$status, log = log)
}

#' The last lines of a log
#'
#' @param log String. Path to the log.
#' @param n Integer. Number of lines. Defaults to `25L`.
#'
#' @returns Character vector.
#'
#' @keywords internal
tail_log <- function(log, n = 25L) {
  checkmate::qassert(log, "S1")
  checkmate::qassert(n, "X1[1,)")
  if (!file.exists(log)) {
    return("No log was written.")
  }
  utils::tail(readLines(log, warn = FALSE), n)
}
