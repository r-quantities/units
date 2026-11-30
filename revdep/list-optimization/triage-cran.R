# Repeat a flagged package sequentially with revdepcheck's CRAN settings.
# /libraries holds the installed paired libraries and verified tarball from
# targeted.R; /output is a fresh writable directory, /input holds this script.
options(repos = c(CRAN = "https://cloud.r-project.org"), timeout = 1200)
Sys.setenv(R_PROFILE = "/dev/null", R_PROFILE_USER = "/dev/null",
           R_ENVIRON_USER = "/dev/null")
bspm::disable()
package <- commandArgs(TRUE)
stopifnot(length(package) == 1L)
tarball <- Sys.glob(paste0("/libraries/tarballs/", package, "_*.tar.gz"))
stopifnot(length(tarball) == 1L)
rows <- list()
for (version in c("main", "candidate")) {
  home <- file.path("/output/home", version)
  dir.create(home, recursive = TRUE, showWarnings = FALSE)
  env <- c(revdepcheck::revdep_env_vars(), NOT_CRAN = "false", HOME = home,
    XDG_DATA_HOME = file.path(home, "data"),
    XDG_CACHE_HOME = file.path(home, "cache"),
    XDG_CONFIG_HOME = file.path(home, "config"))
  result <- rcmdcheck::rcmdcheck(tarball,
    check_dir = file.path("/output/checks", version),
    libpath = c(paste0("/libraries/library/", version), .libPaths()),
    args = c("--no-manual", "--no-build-vignettes"), env = env,
    error_on = "never", timeout = 7200)
  saveRDS(result, file.path("/output", paste0(version, ".rds")))
  rows[[version]] <- data.frame(package = package, units = version,
    errors = length(result$errors), warnings = length(result$warnings),
    notes = length(result$notes))
  write.csv(do.call(rbind, rows), "/output/summary.csv", row.names = FALSE)
}
