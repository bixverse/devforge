# Re-builds one vignette against the installed package.
# Usage: Rscript vignette.R <vignette> <builder packages, comma separated>
args <- commandArgs(TRUE)
for (builder in strsplit(args[[2L]], ",", fixed = TRUE)[[1L]]) {
  loadNamespace(builder)
}
tools::buildVignette(basename(args[[1L]]), tangle = FALSE, quiet = FALSE)
