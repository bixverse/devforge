# Shared by the workers. Several of them run side by side and claim tasks until
# none are left. A claim is a directory: creating one is atomic, so exactly one
# worker wins it. The result goes inside, which means a claim without a result
# is a task that took its worker down.

# longest first, so that nobody starts a slow one when the rest is done
order_tasks <- function(tasks, seconds) {
  if (!file.exists(seconds)) {
    return(tasks)
  }
  known <- readRDS(seconds)[tasks]
  known[is.na(known)] <- Inf
  tasks[order(-known)]
}

all_claimed <- function(tasks, claims) {
  length(list.files(claims)) >= length(tasks)
}

# `run` returns the problems of a task, an empty vector if there are none
claim_tasks <- function(tasks, claims, run) {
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
}
