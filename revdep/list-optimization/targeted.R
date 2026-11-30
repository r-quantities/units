# Run inside the pinned validation container: /input is read-only, /output writable.
options(repos = c(CRAN = "https://cloud.r-project.org"), timeout = 1200)
Sys.setenv(R_PROFILE = "/dev/null", R_PROFILE_USER = "/dev/null",
           R_ENVIRON_USER = "/dev/null")
if (requireNamespace("bspm", quietly = TRUE)) bspm::disable()
root <- "/output"
dir.create(root, recursive = TRUE, showWarnings = FALSE)
for (version in c("main", "candidate")) {
  source <- file.path(root, "source", version)
  lib <- file.path(root, "library", version)
  unlink(source, recursive = TRUE)
  dir.create(source, recursive = TRUE, showWarnings = FALSE)
  dir.create(lib, recursive = TRUE, showWarnings = FALSE)
  untar(file.path("/input", paste0(version, ".tar")), exdir = source)
  log <- file.path(root, paste0("install-units-", version, ".log"))
  status <- system2(file.path(R.home("bin"), "R"),
    c("CMD", "INSTALL", paste0("--library=", lib), source),
    stdout = log, stderr = log)
  if (status != 0L) stop("cannot install units ", version)
}
db <- readRDS("/input/PACKAGES.rds")
packages <- commandArgs(TRUE)
if (!length(packages))
  packages <- c("quantities", "constructive", "hydraulics", "ECOTOXr")
stopifnot(all(packages %in% rownames(db)))
tar_dir <- file.path(root, "tarballs")
dir.create(tar_dir, showWarnings = FALSE)
tarballs <- cbind(packages, file.path(tar_dir,
  paste0(packages, "_", db[packages, "Version"], ".tar.gz")))
for (i in seq_len(nrow(tarballs))) {
  download.file(paste0("https://cloud.r-project.org/src/contrib/", basename(tarballs[i, 2])),
                tarballs[i, 2], mode = "wb")
  stopifnot(unname(tools::md5sum(tarballs[i, 2])) == db[tarballs[i, 1], "MD5sum"])
}
stopifnot(setequal(tarballs[, 1], packages))
write.csv(data.frame(package = tarballs[, 1], file = basename(tarballs[, 2]),
  md5 = unname(tools::md5sum(tarballs[, 2]))), file.path(root, "tarballs.csv"), row.names = FALSE)
write.csv(as.data.frame(installed.packages()[, c("Package", "Version", "LibPath")]),
          file.path(root, "installed.csv"), row.names = FALSE)
writeLines(c(paste("UTC:", format(Sys.time(), tz = "UTC", usetz = TRUE)),
  paste("Main:", Sys.getenv("UNITS_MAIN_COMMIT")),
  paste("Candidate:", Sys.getenv("UNITS_CANDIDATE_COMMIT")),
  capture.output(sessionInfo())), file.path(root, "session.txt"))
results <- rows <- list()
for (package in packages) for (version in c("main", "candidate")) {
  message("Checking ", package, " with units ", version)
  key <- paste(package, version, sep = "/")
  directory <- file.path(root, "checks", package, version)
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  lib <- file.path(root, "library", version)
  probe <- callr::r(function() {
    library(units)
    list(path = find.package("units"), version = as.character(packageVersion("units")),
         native_reconstruction = exists("mixed_reconstruct", asNamespace("units"), inherits = FALSE))
  }, libpath = c(lib, .libPaths()), system_profile = FALSE, user_profile = FALSE)
  stopifnot(normalizePath(probe$path) == normalizePath(file.path(lib, "units")),
            identical(probe$native_reconstruction, version == "candidate"))
  writeLines(capture.output(str(probe)), file.path(directory, "units-library.txt"))
  # Packages may keep databases/caches under the user directory. Isolate both
  # versions even though these paired checks run sequentially.
  home <- file.path(root, "home", package, version)
  dir.create(home, recursive = TRUE, showWarnings = FALSE)
  result <- tryCatch(rcmdcheck::rcmdcheck(tarballs[tarballs[, 1] == package, 2],
    check_dir = directory, libpath = c(lib, .libPaths()),
    args = c("--no-manual", "--no-build-vignettes"), error_on = "never", timeout = 7200,
    env = c(NOT_CRAN = "true", `_R_CHECK_FORCE_SUGGESTS_` = "true", HOME = home,
      XDG_DATA_HOME = file.path(home, "data"),
      XDG_CACHE_HOME = file.path(home, "cache"),
      XDG_CONFIG_HOME = file.path(home, "config"))), error = identity)
  results[[key]] <- result
  saveRDS(result, file.path(directory, "result.rds"))
  infrastructure_error <- inherits(result, "error")
  rows[[key]] <- data.frame(package = package, units = version,
    errors = if (infrastructure_error) NA_integer_ else length(result$errors),
    warnings = if (infrastructure_error) NA_integer_ else length(result$warnings),
    notes = if (infrastructure_error) NA_integer_ else length(result$notes),
    infrastructure_error = if (infrastructure_error) conditionMessage(result) else "")
  write.csv(do.call(rbind, rows), file.path(root, "summary.csv"), row.names = FALSE)
}
saveRDS(results, file.path(root, "results.rds"))
print(do.call(rbind, rows), row.names = FALSE)
