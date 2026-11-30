options(repos = c(CRAN = "https://cloud.r-project.org"), timeout = 1200)
# Match the repo's existing r2u setup: install binaries noninteractively in the
# container. No host R library is mounted or modified.
ns <- asNamespace("bspm")
if (exists("ask_user", ns, inherits = FALSE)) {
  unlockBinding("ask_user", ns)
  assign("ask_user", function(later, ...) later, envir = ns)
  lockBinding("ask_user", ns)
}
options(bspm.version.check = TRUE)
db <- readRDS("/tmp/PACKAGES.rds")
targets <- c("quantities", "constructive", "hydraulics", "ECOTOXr")
if (Sys.getenv("REVDEP_SCOPE") == "broad")
  targets <- tools::package_dependencies("units", db = db, which = "all", reverse = TRUE)[[1]]
install.packages(c("pak", "remotes", "rcmdcheck"))
sysreqs <- pak::pkg_sysreqs(targets)
scripts <- unique(sysreqs$install_scripts)
for (script in scripts[nzchar(scripts)]) {
  status <- system(script)
  if (status != 0L) stop("system dependency installation failed")
}
install.packages(targets, dependencies = TRUE, Ncpus = 2)
missing <- targets[!vapply(targets, requireNamespace, TRUE, quietly = TRUE)]
if (length(missing) && Sys.getenv("REVDEP_SCOPE") != "broad")
  stop("missing check targets: ", paste(missing, collapse = ", "))
if (length(missing)) warning("targets with namespace-load failures: ",
                             paste(missing, collapse = ", "))
remotes::install_github("r-lib/revdepcheck@fe363843c340191f56aaf03514af4301f2ccf5c1",
                        dependencies = NA, upgrade = "never")
dir.create("/opt/revdep-metadata", showWarnings = FALSE)
write.csv(data.frame(package = targets, namespace_loads = !targets %in% missing),
          "/opt/revdep-metadata/target-loads.csv", row.names = FALSE)
write.csv(as.data.frame(installed.packages()[, c("Package", "Version", "LibPath")]),
          "/opt/revdep-metadata/installed.csv", row.names = FALSE)
writeLines(c(paste("Scope:", Sys.getenv("REVDEP_SCOPE")), capture.output(sessionInfo())),
           "/opt/revdep-metadata/session.txt")
