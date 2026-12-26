#' Get information about valid units
#'
#' These functions return data frames with complete information about the units
#' available, including those defined with \code{\link{install_unit}}. Inspect these
#' data frames to determine what inputs are accepted by \code{as_units} (and the
#' other functions it powers: \code{as_units}, \code{set_units}, \code{units<-}).
#'
#' Any entry listed under \code{symbol}, \code{symbol_aliases},
#' \code{name_singular}, \code{name_singular_aliases}, \code{name_plural} or
#' \code{name_plural_aliases} is valid, and may also contain a valid prefix, as
#' specified by \code{valid_prefixes()}. Regular plurals are valid too,
#' and they are not listed.
#'
#' Note, this is primarily intended for interactive use. The exact format of the
#' returned data frames may change in the future.
#'
#' \code{valid_udunits} and \code{valid_udunits_prefixes} are deprecated: use
#' \code{valid_units} and \code{valid_prefixes}, which return the same, except
#' that \code{valid_udunits} keeps the former name of the column \code{category},
#' \code{source_xml}.
#'
#' @param quiet logical; \code{FALSE} (default) prints a message about the
#'   database in use.
#'
#' @return A data frame with columns \code{symbol}, \code{symbol_aliases},
#'   \code{name_singular}, \code{name_singular_aliases}, \code{name_plural},
#'   \code{name_plural_aliases}, \code{def}, \code{definition},
#'   \code{dimensionless}, \code{category} and \code{file}. In the built-in
#'   database, the category is \code{"base"} or \code{"derived"} for SI units,
#'   \code{"accepted"} for those accepted for use with the SI, and
#'   \code{"common"} for the rest. The file is \code{"built-in"}, the path of the
#'   file with the definition, or \code{"user"} for \code{\link{install_unit}}.
#'
#' @export
#'
#' @name valid_units
#' @examples
#' valid_units()
#' valid_prefixes()
#' if (interactive())
#'   View(valid_units())
valid_units <- function(quiet = FALSE) {
  if (!quiet) message(.startup_msg())
  .as_tibble(ud_entries())
}

#' @name valid_units
#' @export
valid_prefixes <- function(quiet = FALSE) {
  if (!quiet) message(.startup_msg())
  .as_tibble(ud_prefixes())
}

#' @name valid_units
#' @export
valid_udunits <- function(quiet = FALSE) {
  .Deprecated("valid_units")
  out <- valid_units(quiet)
  names(out)[names(out) == "category"] <- "source_xml"
  out
}

#' @name valid_units
#' @export
valid_udunits_prefixes <- function(quiet = FALSE) {
  .Deprecated("valid_prefixes")
  valid_prefixes(quiet)
}

.as_tibble <- function(x) {
  df <- as.data.frame(x, stringsAsFactors = FALSE)
  class(df) <- c("tbl_df", "tbl", "data.frame")
  df
}
