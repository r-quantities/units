
# Inside the group generic functions we do have .Generic even if the diagnostics
# think we do not.
# !diagnostics suppress=.Generic

#' S3 Ops Group Generic Functions for units objects
#'
#' Ops functions for units objects, including comparison, product and divide,
#' add, subtract.
#'
#' Units with their own zero (temperatures in Celsius or Fahrenheit, levels such
#' as dBm, and dates) follow the rules for points and differences. The
#' subtraction of two of them gives a difference (\code{delta_degC}, \code{dB},
#' \code{d}), a difference can be added to them or subtracted from them, and
#' their sum is an error. A unit without its own zero, kelvin included, is
#' always a difference in sums and subtractions. Comparisons take the zero into
#' account.
#'
#' Products and divisions use the difference: \code{2 * x} with \code{x} in
#' Celsius is a difference of temperature. Use \code{set_units(2, degC)}, not
#' \code{2 * as_units("degC")}, to get a temperature. There is a warning if the
#' other operand is a number, with or without units (\code{1}, \code{\%}).
#' To scale the values of a temperature, convert it first to kelvin. Levels
#' cannot be multiplied: add a gain in decibels, or convert them to the quantity
#' that they measure.
#'
#' Any rational exponent is accepted, as long as it is a simple fraction.
#'
#' @param e1 object of class \code{units},
#'        or something that can be coerced to it by \code{as_units(e1)}
#' @param e2 object of class \code{units},
#'        or something that can be coerced to it by \code{as_units(e2)},
#'        or in case of power a number
#'
#' @return object of class \code{units}
#' @export
#'
#' @examples
#' a <- set_units(1:3, m/s)
#' b <- set_units(1:3, m/s)
#' a + b
#' a * b
#' a / b
#' a <- as_units("kg m-3")
#' b <- set_units(1, kg/m/m/m)
#' a + b
#' a = set_units(1:5, m)
#' a %/% a
#' a %/% set_units(2)
#' set_units(1:5, m^2) %/% set_units(2, m)
#' a %% a
#' a %% set_units(2)
#' # temperatures
#' x <- set_units(20, degC)
#' x + set_units(5, K)
#' x - set_units(50, degF)
Ops.units <- function(e1, e2) {
  if (missing(e2))
    return(NextMethod())

  if (inherits(e1, "mixed_units") || inherits(e2, "mixed_units"))
    return(.mixed_ops(e1, e2, .Generic))

  has_units <- c(inherits(e1, "units"), inherits(e2, "units"))
  simplify <- !isFALSE(.units.simplify()) # see #355

  switch(
    .Generic,
    "+" = , "-" = ,
    "==" = , "!=" = , "<" = , ">" = , "<=" = , ">=" = {
      if (!all(has_units))
        .stop("both operands of the expression should be \"units\" objects",
              type = "missing_units")
      op <- ud_ops(e1, e2, .Generic, simplify)
      e1 <- op[[1L]]
      e2 <- op[[2L]]
      if (is.null(op[[3L]])) NextMethod() else .as.units(NextMethod(), op[[3L]])
    },
    "*" = , "/" = {
      if (!has_units[1L]) .check_number(e1)
      if (!has_units[2L]) .check_number(e2)
      op <- ud_ops(e1, e2, .Generic, simplify)
      .warn_difference(attr(op, "point"), op[[3L]])
      e1 <- op[[1L]]
      e2 <- op[[2L]]
      .as.units(NextMethod(), op[[3L]])
    },
    "%/%" = floor(e1 / e2),
    "%%" = e1 - floor(e1 / e2) * e2,
    "^" = {
      if (has_units[2L] && !.is_unitless(e2)) {
        # exp(log(x)), 10^log10(x)
        base <- unique(as.numeric(e1))
        if (has_units[1L] && !.is_unitless(e1) || length(base) != 1L)
          .stop("power operation only allowed with a number as base",
                type = "not_meaningful")
        op <- ud_exp(units(e2), base)
        out <- .as.units(NextMethod(), op$unit)
        return(if (op$factor == 1) out else out * op$factor)
      }
      if (has_units[2L]) {
        e2 <- drop_units(e2)
        if (!has_units[1L])
          return(NextMethod())
      }
      exponents <- unique(as.numeric(e2))
      if (length(exponents) == 1L)
        return(.as.units(NextMethod(), ud_pow(units(e1), exponents)))
      u <- vapply(exponents, function(i) .text(ud_pow(units(e1), i)), "")
      ud_mixed_make(as.numeric(e1)^e2,
                    rep_len(match(e2, exponents), max(length(e1), length(e2))),
                    as.character(u))
    },
    .stop(paste("operation", .Generic, "not allowed"), type = "not_meaningful")
  )
}

# The same function, so that R does not complain when an operation has one
# operand of each class.
#' @export
Ops.mixed_units <- Ops.units

.is_unitless <- function(x) identical(units(x), unitless)

# `from` is NULL if there is nothing to say
.warn_difference <- function(from, to) {
  if (is.null(from))
    return(invisible())
  .warning("the result of multiplying or dividing '", as.character(from),
           "' is in '", as.character(to), "', a difference without the zero of ",
           "the scale; to give units to numbers, use set_units(x, \"",
           .text(from), "\")", type = "difference", call. = FALSE)
}

.check_number <- function(x) {
  if (is.logical(x) && !all(is.na(x)))
    .stop("x must be numeric, non-NA logical not supported")
}

#' S3 matrixOps Group Generic Functions for units objects
#'
#' matrixOps functions for units objects.
#'
#' @param x object of class \code{units},
#'        or something that can be coerced to it by \code{as_units(x)}
#' @param y object of class \code{units},
#'        or something that can be coerced to it by \code{as_units(y)}
#'
#' @return object of class \code{units}
#'
#' @examples
#' a = set_units(1:5, m)
#' a %*% a
#' a %*% t(a)
#' a %*% 1:5
#' 1:5 %*% a
# do not export, ignore roxygen2! registered .onLoad (see #458)
matrixOps.units <- function(x, y) {
  mul <- .Generic %in% c("%*%") # multiplication-only

  if (! any(mul))
    .stop(paste("operation", .Generic, "not allowed"), type = "not_meaningful")

  op <- ud_ops(x, y, "*", !isFALSE(.units.simplify()))
  .warn_difference(attr(op, "point"), op[[3L]])
  x <- op[[1L]]
  y <- op[[2L]]
  .as.units(NextMethod(), op[[3L]])
}
