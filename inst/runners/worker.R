# Worker for fast_check(), runs test files or the examples of Rd topics.
#
# Usage: Rscript worker.R <kind> <package> <library> <claims dir> <seconds> <source>
# <seconds> is the file with how long each task took last time, may not exist.
# <source> is a private copy of the test directory, or for examples whether to
# run \donttest{} code.

local({
  args <- commandArgs(TRUE)
  kind <- args[[1L]]
  pkg <- args[[2L]]
  lib <- args[[3L]]
  claims <- args[[4L]]
  seconds <- args[[5L]]
  src <- args[[6L]]
  this <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
  source(file.path(dirname(this), "claims.R"), local = TRUE)

  if (kind == "examples") {
    rd <- tools::Rd_db(pkg, lib.loc = lib)
    tasks <- sort(names(rd), method = "radix")
  } else {
    pattern <- if (kind == "tinytest") "^test.*\\.[rR]$" else "^test-.*\\.[rR]$"
    tasks <- sort(list.files(src, pattern = pattern), method = "radix")
  }
  tasks <- order_tasks(tasks, seconds)
  if (all_claimed(tasks, claims)) {
    quit(status = 0L)
  }

  library(pkg, lib.loc = lib, character.only = TRUE)

  run_tinytest <- function(task) {
    out <- tinytest::run_test_file(
      file.path(src, task),
      at_home = FALSE,
      verbose = 1,
      color = FALSE
    )
    failed <- vapply(out, isFALSE, logical(1L))
    vapply(out[failed], format, character(1L), type = "long")
  }

  run_testthat <- function(task) {
    out <- testthat::test_file(
      file.path(src, task),
      package = pkg,
      load_package = "installed",
      reporter = "check",
      stop_on_failure = FALSE
    )
    broken <- c("expectation_failure", "expectation_error")
    unlist(lapply(out, \(test) {
      failed <- Filter(\(x) inherits(x, broken), test$results)
      # code that fails outside of test_that() has no name
      name <- if (length(test$test) != 1L || is.na(test$test)) {
        "outside of test_that()"
      } else {
        test$test
      }
      vapply(
        failed,
        \(x) paste0(name, ": ", conditionMessage(x)),
        character(1L)
      )
    }))
  }

  run_example <- function(task) {
    file <- tempfile(fileext = ".R")
    tools::Rd2ex(
      rd[[task]],
      file,
      commentDontrun = TRUE,
      commentDonttest = !as.logical(src)
    )
    # Rd2ex writes nothing for a topic without examples
    if (!file.exists(file)) {
      return(character())
    }
    RNGkind("default", "default", "default")
    set.seed(1)
    old <- options()
    grDevices::pdf(file = NULL)
    on.exit({
      options(old)
      grDevices::graphics.off()
      rm(list = ls(globalenv(), all.names = TRUE), envir = globalenv())
    })
    source(file, echo = TRUE, max.deparse.length = Inf, encoding = "UTF-8")
    character()
  }

  run <- switch(
    kind,
    tinytest = run_tinytest,
    testthat = run_testthat,
    examples = run_example
  )
  options(warn = 1)
  search_path <- search()
  claim_tasks(tasks, claims, \(task) {
    # which tasks share a worker is chance, a package that one of them attached
    # must not make the next one pass
    on.exit(
      for (extra in setdiff(search(), search_path)) {
        detach(extra, character.only = TRUE)
      }
    )
    run(task)
  })
})
