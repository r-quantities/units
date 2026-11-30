# Isolated scratch tree: never overwrites the repository's earlier revdep report.
options(repos = c(CRAN = "https://cloud.r-project.org"), timeout = 1200)
Sys.setenv(R_PROFILE = "/dev/null", R_PROFILE_USER = "/dev/null",
           R_ENVIRON_USER = "/dev/null")
bspm::disable()
pkg <- "/output/candidate"
dir.create(pkg, recursive = TRUE, showWarnings = FALSE)
if (!file.exists(file.path(pkg, "revdep", "data.sqlite"))) {
  untar("/input/candidate.tar", exdir = pkg)
  # Historical reports are part of the archive; initialize only the scratch run.
  unlink(file.path(pkg, "revdep"), recursive = TRUE)
}
  setHook(packageEvent("revdepcheck", "onLoad"), function(...) {
    deps_opts <- getFromNamespace("deps_opts", "revdepcheck")
    pkg_name <- getFromNamespace("pkg_name", "revdepcheck")
    dir_find <- getFromNamespace("dir_find", "revdepcheck")
    r_process_options <- getFromNamespace("r_process_options", "callr")

    assignInNamespace(
      "deps_install_opts", ns="revdepcheck",
      function(pkgdir, pkgname, quiet = FALSE, env = character()) {

        ## just link the system library
        func <- function(libdir, packages, quiet, repos) {
          unlink(libdir[1], force=TRUE, recursive=TRUE)
          system(paste("cd", dirname(libdir[1]), " && ln -s /usr/lib/R/site-library", basename(libdir[1])))
        }

        args <- c(
          ## We don't want to install the revdep checked package again,
          ## that's in a separate library, hence the `exclude` argument
          deps_opts(pkgname, exclude = pkg_name(pkgdir)),

          list(
            libdir = dir_find(pkgdir, "pkg", pkgname),
            quiet = quiet
          )
        )

        ## CRANCACHE_REPOS makes sure that we only use cached CRAN packages,
        ## but not packages that were installed from elsewhere
        r_process_options(
          func = func,
          args = args,
          system_profile = FALSE,
          user_profile = FALSE,
          env = c(CRANCACHE_REPOS = "cran,bioc",
                  CRANCACHE_QUIET = if (quiet) "yes" else "no",
                  env)
        )
      }
    )
  })

revdepcheck::revdep_check(pkg = pkg,
  dependencies = c("Depends", "Imports", "Suggests", "LinkingTo", "Enhances"),
  timeout = as.difftime(2, units = "hours"), num_workers = 4,
  bioc = FALSE, cran = TRUE)
