# Worker for fast_check(). Several of these run side by side and claim tasks
# (test files or Rd topics) until none are left. A claim is a directory:
# creating one is atomic, so exactly one worker wins it. The result goes inside,
# which means a claim without a result is a task that took its worker down.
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

  if (kind == "examples") {
    rd <- tools::Rd_db(pkg, lib.loc = lib)
    tasks <- sort(names(rd), method = "radix")
  } else {
    pattern <- if (kind == "tinytest") "^test.*\\.[rR]$" else "^test-.*\\.[rR]$"
    tasks <- sort(list.files(src, pattern = pattern), method = "radix")
  }
  # longest first, so that nobody starts a slow one when the rest is done
  if (file.exists(seconds)) {
    known <- readRDS(seconds)[tasks]
    known[is.na(known)] <- Inf
    tasks <- tasks[order(-known)]
  }
  if (length(list.files(claims)) >= length(tasks)) {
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
    out <- as.data.frame(testthat::test_file(
      file.path(src, task),
      package = pkg,
      load_package = "installed",
      reporter = "check",
      stop_on_failure = FALSE
    ))
    out$test[out$failed > 0 | out$error]
  }

  search_path <- search()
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
      for (extra in setdiff(search(), search_path)) {
        detach(extra, character.only = TRUE)
      }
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
  wd <- getwd()

  for (i in seq_along(tasks)) {
    claim <- file.path(claims, sprintf("%05d", i))
    if (!dir.create(claim, showWarnings = FALSE)) {
      next
    }
    writeLines(tasks[[i]], file.path(claim, "task"))
    cat(sprintf("\n### %s\n", tasks[[i]]))
    start <- proc.time()[["elapsed"]]
    problems <- tryCatch(run(tasks[[i]]), error = \(e) {
      paste("Error:", conditionMessage(e))
    })
    setwd(wd)
    if (length(problems) > 0L) {
      writeLines(problems)
    }
    saveRDS(
      list(
        problems = problems,
        seconds = proc.time()[["elapsed"]] - start
      ),
      file.path(claim, "result.rds")
    )
  }
})
