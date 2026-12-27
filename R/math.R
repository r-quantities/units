# Inside the group generic functions we do have .Generic even if the diagnostics
# think we do not.
# !diagnostics suppress=.Generic

#' Mathematical operations for units objects
#'
#' @param x object of class units
#' @param ... parameters passed on to the Math functions
#'
#' @details The logarithm of a quantity is a level: its unit is \code{ln(re
#' unit)}, which means \emph{natural logarithm referenced to 1 unit}. For base 2
#' and base 10 logarithms, the unit is \code{lb(re unit)} and \code{lg(re unit)}
#' respectively. The units database contains names for some of them that are
#' typically expressed in a logarithmic scale: e.g., \code{BW} (bel-Watts) is
#' \code{lg(re 1 W)}, and \code{Bm} (bel-milliWatts) is \code{lg(re 1 mW)}. They
#' are more common with the \emph{deci-} prefix: \code{dBW}, \code{dBm}. See the
#' output of \code{valid_units()} for further reference. The difference between
#' two levels is a ratio, whose unit is \code{B} (\emph{bel}) or \code{dB}.
#'
#' \code{exp} and powers undo logarithms with the same base. The logarithm of a
#' level is an error, as well as its cumulative sum.
#' @export
#'
#' @examples
#' # roundings, cummulative functions
#' x <- set_units(sqrt(1:10), m/s)
#' signif(x, 2)
#' cumsum(x)
#'
#' # trigonometry
#' sin(x) # not meaningful
#' x <- set_units(sqrt(1:10), rad)
#' sin(x)
#' cos(x)
#' x <- set_units(seq(0, 1, 0.1), 1)
#' asin(x)
#' acos(x)
#'
#' # logarithms
#' x <- set_units(sqrt(1:10), W)
#' log(x) # base exp(1)
#' log(x, base = 3)
#' log2(x)
#' log10(x)
#' set_units(x, dBW) # decibel-watts
#' set_units(x, dBm) # decibel-milliwatts
Math.units = function(x, ...) {
  if (.Generic == "sqrt")
    return(x^0.5)

  if (.Generic == "exp")
    return(exp(1)^x)

  if (.Generic == "expm1") {
    if (.is_unitless(x)) {
      x <- drop_units(x)
      return(NextMethod())
    }
    op <- ud_exp(units(x), exp(1))
    out <- .as.units(NextMethod(), op$unit)
    return(if (op$factor == 1) out else out * op$factor)
  }

  if (.Generic == "sign")
    return(as.numeric(NextMethod()))

  u <- units(x)
  switch(
    .Generic,
    abs = , floor = , ceiling = , trunc = , round = , signif = ,
    cummax = , cummin = NULL,
    cumsum = .check_sum(u, "cumulative sum"),
    log = , log1p = {
      base <- if (missing(...)) exp(1) else c(...)[1]
      u <- ud_log(u, base)
    },
    sin = , cos = , tan = , sinpi = , cospi = , tanpi = {
      if (ud_are_convertible(u, "rad")) {
        units(x) <- "rad"
        u <- unitless
      } else u <- NULL
    },
    asin = , acos = , atan = {
      if (ud_are_convertible(u, unitless)) {
        units(x) <- unitless
        u <- ud_unit("rad")
      } else u <- NULL
    },
    u <- NULL
  )

  if (is.null(u)) {
    .warning(paste("Operation", .Generic, "not meaningful for units"),
             type = "units_dropped")
    x <- drop_units(x)
    return(NextMethod())
  }
  .as.units(NextMethod(), u)
}

# 20 degC + 20 degC has no meaning, and neither has 20 dBm + 20 dBm
.check_sum <- function(u, what) {
  if (ud_is_point(u))
    .stop("the ", what, " of values in ", as.character(u), ", which has its ",
          "own zero, has no meaning", type = "not_meaningful", call. = FALSE)
}

#' @export
#' @method log10 units
log10.units <- function(x) log(x, 10)

#' @export
#' @method log2 units
log2.units <- function(x) log(x, 2)
