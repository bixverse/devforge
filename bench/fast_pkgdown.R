# Times fast_pkgdown() against pkgdown on one package and compares the sites.
#
# Usage: Rscript bench/fast_pkgdown.R <package dir> <output dir> <plain>
#
# The package has to be installed. Runs both tools with examples, where random
# numbers may differ. If <plain> is true also without them, where the pages
# have to be identical.

args <- commandArgs(TRUE)
pkg <- normalizePath(args[[1L]])
dir.create(args[[2L]], recursive = TRUE, showWarnings = FALSE)
out <- normalizePath(args[[2L]])
plain <- as.logical(args[[3L]])

# where the time goes before the first page is built
profile <- file.path(out, "parse.prof")
Rprof(profile, interval = 0.05)
invisible(pkgdown::as_pkgdown(pkg))
Rprof(NULL)
cat("\nas_pkgdown\n")
print(head(summaryRprof(profile)$by.total[, 1:2], 45L))

calls <- c(
  pkgdown = "pkgdown::build_site_github_pages('%s', dest_dir = '%s', examples = %s, new_process = FALSE, install = FALSE)",
  fast_pkgdown = sprintf(
    "write.csv(devforge::fast_pkgdown('%%s', dest_dir = '%%s', examples = %%s, cache_dir = '%s'), '%s', row.names = FALSE)",
    file.path(out, "cache"),
    file.path(out, "%s")
  )
)

run_once <- function(tool, scenario, examples) {
  id <- paste(tool, scenario, sep = "_")
  message(sprintf("%s %s", format(Sys.time(), "%H:%M:%S"), id))
  site <- file.path(out, id)
  call <- if (tool == "pkgdown") {
    sprintf(calls[[tool]], pkg, site, examples)
  } else {
    sprintf(calls[[tool]], pkg, site, examples, paste0(id, ".stages.csv"))
  }
  log <- file.path(out, paste0(id, ".log"))
  seconds <- system.time(
    res <- processx::run(
      file.path(R.home("bin"), "Rscript"),
      c("-e", call),
      stdout = log,
      stderr = "2>&1",
      error_on_status = FALSE
    )
  )[["elapsed"]]
  if (res$status != 0L) {
    writeLines(tail(readLines(log, warn = FALSE), 60L))
  }
  data.frame(
    tool = tool,
    scenario = scenario,
    seconds = round(seconds, 1),
    status = res$status
  )
}

compare <- function(scenario_a, scenario_b) {
  a <- file.path(out, scenario_a)
  b <- file.path(out, scenario_b)
  in_a <- list.files(a, recursive = TRUE, all.files = TRUE)
  in_b <- list.files(b, recursive = TRUE, all.files = TRUE)
  both <- intersect(in_a, in_b)
  same <- unname(
    tools::md5sum(file.path(a, both)) == tools::md5sum(file.path(b, both))
  )
  cat(sprintf(
    "\n%s vs %s: %d files, %d identical\n",
    scenario_a,
    scenario_b,
    length(both),
    sum(same)
  ))
  cat("only in the first: ", head(setdiff(in_a, in_b), 20L), "\n")
  cat("only in the second:", head(setdiff(in_b, in_a), 20L), "\n")
  differs <- both[!same]
  cat("differ:", head(differs, 60L), sep = "\n  ")
  text <- head(grep("\\.(html|md|txt|xml|yml)$", differs, value = TRUE), 6L)
  for (file in text) {
    cat("\n---", file, "\n")
    diff <- processx::run(
      "diff",
      c(file.path(a, file), file.path(b, file)),
      error_on_status = FALSE
    )
    writeLines(substr(head(strsplit(diff$stdout, "\n")[[1L]], 12L), 1L, 300L))
  }
}

runs <- rbind(
  if (plain) run_once("pkgdown", "plain", FALSE),
  if (plain) run_once("fast_pkgdown", "plain", FALSE),
  run_once("pkgdown", "examples", TRUE),
  run_once("fast_pkgdown", "examples", TRUE),
  run_once("fast_pkgdown", "again", TRUE)
)
write.csv(runs, file.path(out, "runs.csv"), row.names = FALSE)
cat(sprintf("\ncores: %d, %s\n\n", parallel::detectCores(), basename(pkg)))
print(runs, row.names = FALSE)
for (stages in Sys.glob(file.path(out, "*.stages.csv"))) {
  cat("\n", basename(stages), "\n")
  print(read.csv(stages), row.names = FALSE)
}
if (plain) {
  compare("pkgdown_plain", "fast_pkgdown_plain")
}
compare("pkgdown_examples", "fast_pkgdown_examples")
compare("fast_pkgdown_examples", "fast_pkgdown_again")
