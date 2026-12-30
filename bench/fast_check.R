# Times fast_check() against rcmdcheck on one package.
#
# Usage: Rscript bench/fast_check.R <package dir> <output dir> <repeats>
#
# Every repeat runs these, each in a fresh process:
#   cold     nothing cached, for rcmdcheck and fast_check
#   warm     same sources again
#   changed  the package's own crate was edited, its dependencies were not
#   threads_one, threads_all  as warm, with that many Rayon threads per process
# Writes runs.csv, stages.csv and the problems each tool found.
#
# In a container set BENCH_JOBS, detectCores() sees the cores of the host.

args <- commandArgs(TRUE)
pkg <- normalizePath(args[[1L]])
dir.create(args[[2L]], recursive = TRUE, showWarnings = FALSE)
out <- normalizePath(args[[2L]])
repeats <- as.integer(args[[3L]])
jobs <- as.integer(Sys.getenv("BENCH_JOBS", parallel::detectCores()))

# same package with one more function in the crate
edited <- file.path(out, "edited", basename(pkg))
dir.create(dirname(edited), showWarnings = FALSE)
file.copy(pkg, dirname(edited), recursive = TRUE)
edit_crate <- function(i) {
  cat(
    sprintf("\npub fn devforge_bench_%d() -> i32 {\n    %d\n}\n", i, i),
    file = file.path(edited, "src", "rust", "src", "lib.rs"),
    append = TRUE
  )
}

run_env <- c(
  "current",
  NOT_CRAN = "true",
  SCCACHE_DIR = file.path(out, "sccache"),
  SCCACHE_GHA_ENABLED = "",
  RUSTC_WRAPPER = if (nzchar(Sys.which("sccache"))) "sccache" else ""
)

sccache <- function(...) {
  if (nzchar(Sys.which("sccache"))) {
    processx::run("sccache", c(...), env = run_env, error_on_status = FALSE)
  }
}

# rss of single processes misses that several run at once, so this samples what
# the machine has left
start_memory <- function(file) {
  if (!file.exists("/proc/meminfo")) {
    return(NULL)
  }
  loop <- "while :; do grep MemAvailable /proc/meminfo; sleep 1; done"
  processx::process$new("sh", c("-c", loop), stdout = file)
}

peak_memory <- function(sampler, file) {
  if (is.null(sampler)) {
    return(NA_real_)
  }
  sampler$kill()
  free <- as.numeric(gsub("[^0-9]", "", readLines(file)))
  round((free[[1L]] - min(free)) / 1024^2, 2)
}

calls <- list(
  rcmdcheck = "rcmdcheck::rcmdcheck('%s', args = c('--no-manual', '--ignore-vignettes'), build_args = c('--no-manual', '--no-build-vignettes'), error_on = 'never', check_dir = '%s')",
  fast_check = "devforge::fast_check('%s', check_dir = '%s', cache_dir = '%s', jobs = %d, vignettes = FALSE)"
)

run_once <- function(tool, scenario, i) {
  id <- sprintf("%s_%s_%d", tool, scenario, i)
  message(sprintf("%s %s", format(Sys.time(), "%H:%M:%S"), id))
  check_dir <- file.path(out, id)
  log <- file.path(out, paste0(id, ".log"))
  if (scenario == "cold") {
    # the server keeps the settings it was started with
    sccache("--stop-server")
    unlink(file.path(out, c("sccache", "cache")), recursive = TRUE)
  }
  if (scenario == "changed") {
    edit_crate(i)
  }
  source <- if (scenario == "changed") edited else pkg
  env <- run_env
  if (startsWith(scenario, "threads")) {
    n <- if (scenario == "threads_one") 1L else jobs
    env <- c(env, RAYON_NUM_THREADS = as.character(n))
  }
  sccache("--zero-stats")
  memory_log <- file.path(out, paste0(id, ".mem"))
  sampler <- start_memory(memory_log)
  call <- if (tool == "rcmdcheck") {
    sprintf(calls[[tool]], source, check_dir)
  } else {
    sprintf(calls[[tool]], source, check_dir, file.path(out, "cache"), jobs)
  }
  seconds <- system.time(
    res <- processx::run(
      file.path(R.home("bin"), "Rscript"),
      c("-e", call),
      env = env,
      stdout = log,
      stderr = "2>&1",
      error_on_status = FALSE
    )
  )[["elapsed"]]
  peak <- peak_memory(sampler, memory_log)
  cat(sccache("--show-stats")$stdout, file = log, append = TRUE)

  check_log <- Sys.glob(file.path(check_dir, "*.Rcheck", "00check.log"))
  checks <- devforge:::parse_check_log(readLines(check_log))
  bad <- checks[checks$status %in% c("NOTE", "WARNING", "ERROR"), ]
  writeLines(
    paste(bad$status, bad$check),
    file.path(out, paste0(id, ".problems"))
  )
  stages <- file.path(check_dir, "timings.csv")
  if (file.exists(stages)) {
    stages <- cbind(run = id, read.csv(stages))
    write.table(
      stages,
      file.path(out, "stages.csv"),
      sep = ",",
      row.names = FALSE,
      col.names = !file.exists(file.path(out, "stages.csv")),
      append = TRUE
    )
  }
  data.frame(
    tool = tool,
    scenario = scenario,
    rep = i,
    seconds = round(seconds, 1),
    peak_gb = peak,
    status = res$status,
    problems = nrow(bad)
  )
}

runs <- NULL
for (i in seq_len(repeats)) {
  runs <- rbind(
    runs,
    run_once("rcmdcheck", "cold", i),
    run_once("fast_check", "cold", i),
    run_once("fast_check", "warm", i),
    run_once("fast_check", "changed", i),
    run_once("fast_check", "threads_one", i),
    run_once("fast_check", "threads_all", i)
  )
  write.csv(runs, file.path(out, "runs.csv"), row.names = FALSE)
}

cat(sprintf(
  "\njobs: %d, %s, %s\n\n",
  jobs,
  R.version$platform,
  basename(pkg)
))
print(runs, row.names = FALSE)
cat("\nmedian seconds\n")
print(aggregate(seconds ~ tool + scenario, runs, median), row.names = FALSE)
cat("\nproblems per run\n")
for (file in Sys.glob(file.path(out, "*.problems"))) {
  cat(basename(file), readLines(file), sep = "\n  ")
  cat("\n")
}
