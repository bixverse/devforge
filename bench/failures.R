# Packages that are broken in one way each. fast_check() has to notice, and
# agree with rcmdcheck on which part is at fault.
out <- file.path(tempdir(), "fixtures")
w <- function(pkg, path, ...) {
  file <- file.path(out, pkg, path)
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  writeLines(c(...), file)
}
fixture <- function(pkg, example = "f(1)", r = "f <- function(x) x + 1",
                    suggests = "tinytest", builder = NULL) {
  w(pkg, "DESCRIPTION", paste("Package:", pkg), "Title: Fixture for a Test",
    "Version: 0.1.0",
    "Authors@R: person('A', 'B', email = 'a@b.org', role = c('aut', 'cre'))",
    "Description: Is broken in one way.", "License: GPL-3", "Encoding: UTF-8",
    paste("Suggests:", suggests), builder)
  w(pkg, "NAMESPACE", "export(f)")
  w(pkg, "R/f.R", r)
  w(pkg, "man/f.Rd", "\\name{f}", "\\alias{f}", "\\title{Add One}",
    "\\usage{f(x)}", "\\arguments{\\item{x}{Number.}}", "\\value{Number.}",
    "\\description{Adds one.}", sprintf("\\examples{%s}", example))
}
tiny <- function(pkg, ...) {
  w(pkg, "tests/tinytest.R", sprintf("tinytest::test_package(\"%s\")", pkg))
  w(pkg, "inst/tinytest/test_good.R", "expect_equal(f(1), 2)")
  w(pkg, "inst/tinytest/test_other.R", ...)
}
that <- function(pkg, ...) {
  w(pkg, "tests/testthat.R", "library(testthat)", sprintf("library(%s)", pkg),
    sprintf("test_check(\"%s\")", pkg))
  w(pkg, "tests/testthat/helper.R", "two <- 2")
  w(pkg, "tests/testthat/test-good.R",
    "test_that('good', expect_equal(f(1), two))")
  w(pkg, "tests/testthat/test-other.R", ...)
}
vignette <- function(pkg, code) {
  w(pkg, "vignettes/v.Rmd", "---", "title: V", "output: rmarkdown::html_vignette",
    "vignette: >", "  %\\VignetteIndexEntry{V}",
    "  %\\VignetteEngine{knitr::rmarkdown}", "  %\\VignetteEncoding{UTF-8}",
    "---", "", "```{r}", code, "```")
}
knit <- "tinytest, knitr, rmarkdown"

fixture("good"); tiny("good", "expect_true(TRUE)")
fixture("testfail"); tiny("testfail", "expect_equal(f(1), 3)")
fixture("testerror"); tiny("testerror", "stop('boom')")
fixture("testcrash"); tiny("testcrash", "tools::pskill(Sys.getpid(), 9L)")
fixture("testquit"); tiny("testquit", "quit(status = 0L)")
fixture("testslow"); tiny("testslow", "Sys.sleep(600)")
fixture("exfail", example = "stop('boom')"); tiny("exfail", "expect_true(TRUE)")
fixture("thatgood", suggests = "testthat"); that("thatgood", "test_that('x', expect_true(TRUE))")
fixture("thatfail", suggests = "testthat"); that("thatfail", "test_that('x', expect_true(FALSE))")
fixture("thaterror", suggests = "testthat"); that("thaterror", "stop('boom')")
fixture("scriptfail"); w("scriptfail", "tests/run.R", "stop('boom')")
fixture("undocumented", r = "f <- function(x, y) x + 1"); tiny("undocumented", "expect_true(TRUE)")
fixture("installfail", r = "f <- function(x) {"); tiny("installfail", "expect_true(TRUE)")
fixture("viggood", suggests = knit, builder = "VignetteBuilder: knitr"); vignette("viggood", "viggood::f(1)")
fixture("vigfail", suggests = knit, builder = "VignetteBuilder: knitr"); vignette("vigfail", "stop('boom')")

expected <- c(good = "", testfail = "E", testerror = "E", testcrash = "E",
  testquit = "E", testslow = "E", exfail = "E", thatgood = "", thatfail = "E",
  thaterror = "E", scriptfail = "E", undocumented = "W", installfail = "E",
  viggood = "", vigfail = "E")
code <- \(x) paste(c(if (length(x$errors)) "E", if (length(x$warnings)) "W"), collapse = "")
# cached from here on, the probes of parallel forks get in each other's way
invisible(pkgbuild::has_build_tools())
res <- parallel::mclapply(names(expected), \(pkg) {
  x <- devforge::fast_check(file.path(out, pkg), cache_dir = tempfile(),
    timeout = if (pkg == "testslow") 20 else 300, jobs = 2L, .verbose = FALSE)
  y <- if (pkg != "testslow") rcmdcheck::rcmdcheck(file.path(out, pkg),
    args = "--no-manual", quiet = TRUE, error_on = "never",
    build_args = c("--no-manual", if (pkg != "viggood") "--no-build-vignettes"))
  list(ours = code(x), theirs = if (is.null(y)) NA_character_ else code(y),
    text = substr(c(x$errors, x$warnings, x$notes), 1, 900), notes = c(length(x$notes), length(y$notes)))
}, mc.cores = 4L, mc.preschedule = FALSE)
names(res) <- names(expected)
for (pkg in names(res)) {
  cat("\n=====", pkg, "\n")
  if (inherits(res[[pkg]], "try-error")) print(res[[pkg]]) else cat(res[[pkg]]$text, sep = "\n")
}
ours <- vapply(res, \(x) x$ours, "")
theirs <- vapply(res, \(x) x$theirs, "")
tab <- data.frame(expected, ours, rcmdcheck = theirs, ok = expected == ours)
cat("\n"); print(tab)
stops <- try(devforge::fast_check(file.path(out, "testfail"), cache_dir = tempfile(), error_on = "error", .verbose = FALSE), silent = TRUE)
cat("\nerror_on raises:", inherits(stops, "try-error"), "\n", stops)
if (!all(tab$ok) || !inherits(stops, "try-error")) quit(status = 1L)
