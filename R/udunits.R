#' Unit conversion utilities
#'
#' Some utilities of the underlying library are exposed to the user. These functions are
#' useful for checking whether units are convertible or converting between units
#' without having to create \pkg{units} objects.
#' Arguments are recycled if necessary.
#'
#' @param from,to character vector or object of class \code{symbolic_units},
#' for the symbol(s) of the original unit(s) and the unit to convert to respectively.
#' @param ...  unused.
#'
#' @return \code{ud_are_convertible}
#' returns \code{TRUE} if both units exist and are convertible,
#' \code{FALSE} otherwise. Units whose product is a number, such as \code{s} and
#' \code{Hz}, are not convertible.
#'
#' @name ud_convert
#' @export
ud_are_convertible <- function(from, to, ...) {
  if (length(dots <- list(...))) {
    if (exists("x", dots)) from <- dots$x
    if (exists("y", dots)) to   <- dots$y
    .warning("variables `x` and `y` were unfortunate names, and are deprecated",
             "; please use `from` and `to` instead")
  }
  ud_convertible_text(.text(from), .text(to))
}

#' @param x numeric vector
#'
#' @return \code{ud_convert}
#' returns a numeric vector with \code{x} converted to new unit.
#'
#' @name ud_convert
#' @export
#'
#' @examples
#' ud_are_convertible(c("m", "mm"), "km")
#' ud_convert(c(100, 100000), c("m", "mm"), "km")
#'
#' a <- set_units(1:3, m/s)
#' ud_are_convertible(units(a), "km/h")
#' ud_convert(1:3, units(a), "km/h")
#'
#' ud_are_convertible("degF", "degC")
#' ud_convert(32, "degF", "degC")
ud_convert <- function(x, from, to) {
  if (!length(x)) return(x)
  if (is.list(x)) x <- unlist(x)
  from <- .text(from)
  to <- .text(to)
  n <- c(length(x), length(from), length(to))
  if (all(n > 0) && any(max(n) %% n != 0))
    .warning("longer argument not a multiple of length of shorter")
  out <- ud_convert_text(as.numeric(x), from, to)
  if (!is.null(names(x)) && length(x) == length(out))
    names(out) <- names(x)
  out
}
