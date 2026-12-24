#' @import utils
#' @import stats
#' @import graphics
#' @importFrom Rcpp evalCpp
#' @useDynLib units
NULL

.onLoad = function(libname, pkgname) {
  .load_default_database()
  do.call(units_options, .default_options)

  register_all_s3_methods()
  if (exists("matrixOps"))
    registerS3method("matrixOps", "units", matrixOps.units)
}

.onAttach <- function(libname, pkgname) {
  packageStartupMessage(.startup_msg())
}

.onUnload = function(libpath) {
  library.dynam.unload("units", libpath)
}
