# Run from the repository root: Rscript --vanilla tools/benchmark/environment/restore.R
project <- "tools/benchmark/environment"
if (!file.exists(file.path(project, "renv.lock")))
  stop("run this script from the repository root")
if (!requireNamespace("renv", quietly = TRUE))
  stop("install renv first: install.packages('renv')")
renv::load(project)
renv::restore(project = project, prompt = FALSE)
cat("Shared dependency library:\n", renv::paths$library(project = project), "\n", sep = "")
