# helper functions:
.as.units <- function(x, value) {
  # All at once: with attr() and class(), R copies the values if `x` is the
  # result of a call, such as NextMethod().
  a <- attributes(x)
  a$units <- value
  a$class <- "units"
  attributes(x) <- a
  x
}

# `in`/s as text; backticks are only needed by the syntax of R
.expression_text <- function(x)
  gsub("`", "", paste(deparse(x, 500L), collapse = " "), fixed = TRUE)

#' @name units
#' @export
#'
#' @param bare_expression a bare R expression describing units. Must be valid R
#'   syntax (reserved R syntax words like \code{in} must be backticked).
#'
#' @examples
#' # The easiest way to assign units to a numeric vector is like this:
#' x <- y <- 1:4
#' units(x) <- "m/s"  # meters / second
#'
#' # Alternatively, the easiest pipe-friendly way to set units:
#' if(requireNamespace("magrittr", quietly = TRUE)) {
#'   library(magrittr)
#'   y %>% set_units(m/s)
#' }
#'
#' # these are different ways of creating the same unit:
#' # meters per second squared, i.e, acceleration
#' x1 <- make_units(m/s^2)
#' x2 <- as_units(quote(m/s^2))
#' x2 <- as_units("m/s^2")
#' x3 <- as_units("m s-2") # in product power form, i.e., implicit exponents = T
#' x4 <- set_units(1,  m/s^2) # by default, mode = "symbols"
#' x5 <- set_units(1, "m/s^2",   mode = "standard")
#' x6 <- set_units(1, x1,        mode = "standard")
#' x7 <- set_units(1, units(x1), mode = "standard")
#' x8 <- as_units("m") / as_units("s")^2
#'
#' all_identical <- function(...) {
#'   l <- list(...)
#'   for(i in seq_along(l)[-1])
#'     if(!identical(l[[1]], l[[i]]))
#'       return(FALSE)
#'   TRUE
#' }
#' all_identical(x1, x2, x3, x4, x5, x6, x7, x8)
#'
#' # Note, direct usage of these unit creation functions is typically not
#' # necessary, since coercion is automatically done via as_units(). Again,
#' # these are all equivalent ways to generate the same result.
#'
#' x1 <- x2 <- x3 <- x4 <- x5 <- x6 <- x7 <- x8 <- 1:4
#' units(x1) <- "m/s^2"
#' units(x2) <- "m s-2"
#' units(x3) <- quote(m/s^2)
#' units(x4) <- make_units(m/s^2)
#' units(x5) <- as_units(quote(m/s^2))
#' x6 <- set_units(x6, m/s^2)
#' x7 <- set_units(x7, "m/s^2", mode = "standard")
#' x8 <- set_units(x8, units(x1), mode = "standard")
#'
#' all_identical(x1, x2, x3, x4, x5, x6, x7, x8)
#'
#'
#' # Both unit names or symbols can be used. By default, unit names are
#' # automatically converted to unit symbols.
#' make_units(degree_C)
#' make_units(kilogram)
#' make_units(ohm)
#'
#' ## Arithmetic operations and units
#' # conversion between unit objects that were defined as symbols and names will
#' # work correctly, although unit simplification in printing may not always occur.
#' x <- 500 * make_units(micrograms/liter)
#' y <- set_units(200, ug/l)
#' x + y
#' x * y # units that cancel out are simplified
#'
#' # note, plural form of unit name accepted too ('liters' vs 'liter'), and
#' # denominator simplification can be performed correctly
#' x * set_units(5, liters)
#'
#' # unit conversion works too
#' set_units(x, grams/gallon)
#'
#' ## Creating custom, user defined units
#' # For example, a microbiologist might work with counts of bacterial cells
#' # make_units(cells/ml) # by default, throws an ERROR
#' # First define the unit, then the newly defined unit is accepted.
#' install_unit("cells")
#' make_units(cells/ml)
#'
#' # Note that install_unit() adds support for defining relationships between
#' # the newly created symbols or names and existing units.
#'
#' ## set_units()
#' # set_units is a pipe friendly version of `units<-`.
#' if(requireNamespace("magrittr", quietly = TRUE)) {
#'   library(magrittr)
#'   1:5 %>% set_units(N/m^2)
#'   # first sets to m, then converts to km
#'   1:5 %>% set_units(m) %>% set_units(km)
#' }
#'
#' # set_units has two modes of operation. By default, it operates with
#' # bare symbols to define the units.
#' set_units(1:5, m/s)
#'
#' # use `mode = "standard"` to use the value of supplied argument, rather than
#' # the bare symbols of the expression. In this mode, set_units() can be
#' # thought of as a simple alias for `units<-` that is pipe friendly.
#' set_units(1:5, "m/s", mode = "standard")
#' set_units(1:5, make_units(m/s), mode = "standard")
#'
#' # the mode of set_units() can be controlled via a global option
#' # units_options(set_units_mode = "standard")
#'
#' # To remove units use
#' units(x) <- NULL
#' # or
#' set_units(x, NULL)
#' # or
#' drop_units(y)
make_units <- function(bare_expression, check_is_valid = TRUE) {
  as_units(.expression_text(substitute(bare_expression)), check_is_valid = check_is_valid)
}

#' @name units
#' @export
as_units <- function(x, ...) {
  UseMethod("as_units")
}

#' @name units
#' @export
as_units.default <- function(x, value = unitless, ...) {
  if (is.null(x)) return(x)
  units(x) <- value
  x
}

#' @name units
#' @export
as_units.units <- function(x, value, ...) {
  if(!missing(value) && !identical(units(value), units(x)))
    .warning("Use set_units() to perform unit conversion. Return unit unmodified")
  x
}

#' @name units
#' @export
as_units.symbolic_units <- function(x, value, ...) {
  if(!missing(value))
    .warning("supplied value ignored")
  .as.units(1, ud_unit(x))
}

#' @examples
#' 
#' # Use difftime object as units
#' s = Sys.time()
#' d = s - (s+1)
#' as_units(d)
#'
#' @name units
#' @export
as_units.difftime <- function(x, value, ...) {
  u <- attr(x, "units")
  x <- unclass(x)
  attr(x, "units") <- NULL

  if (u == "weeks") { # weeks -> 7 days
    x <- 7 * x
    u <- "days"
  }
  symbol <- switch(u, secs = "s", mins = "min", hours = "h", days = "d",
                   .stop(paste("unknown time units", u, "in difftime object")))
  units(x) <- symbol

  if (!missing(value)) # convert optionally:
    units(x) <- value

  x
}

#' @name units
#' @export
#'
#' @param check_is_valid if \code{FALSE}, a unit that cannot be read is not
#'   an error, so that it can be defined later with \code{install_unit()}. Until
#'   then, objects with this unit can be printed, but not operated or converted.
#'
#' @param force_single_symbol ignored: units are always read in the same way.
#'
#' @section Character strings:
#'
#'   A unit is an expression with names or symbols, prefixes, numbers, products,
#'   divisions and powers.
#'
#'   \itemize{
#'   \item Products are written with \code{*}, \code{.} or a space, and divisions
#'   with \code{/} or \code{per}. Both have the same precedence and are read from
#'   left to right: \code{"J/kg K"} is \code{"(J/kg)*K"}.
#'   \item A number that divides takes the next factor with it:
#'   \code{"ml/min/1.73m^2"} and \code{"ml/min/1.73*m^2"} are
#'   \code{"ml/min/(1.73*m^2)"}, and also \code{"1/2 m"} is \code{"1/(2 m)"}.
#'   With \code{units_options(strict_tokenizer = TRUE)}, numbers are like any
#'   other factor. Parentheses, as in \code{"(1/2) m"}, have a single reading.
#'   \item Powers are written as \code{"m^2"}, \code{"m2"} or \code{"m^(1/2)"}.
#'   \code{"m2 s-2"} is the same as \code{"m^2/s^2"}.
#'   \item Numbers are part of the unit: \code{"1000 m"} is equivalent to
#'   \code{"km"}.
#'   \item Units with a different zero are written as \code{"K @ 273.15"},
#'   logarithmic units as \code{"lg(re 1 mW)"}, and dates as \code{"hours since
#'   1970-01-01 00:00:00"}. Users are otherwise encouraged to use \code{R}'s date
#'   and time functionality provided by \code{Date} and \code{POSIXt} classes.
#'   }
#'
#'   The unit is stored in a canonical form: \code{"s-1 m"} becomes
#'   \code{"m/s"}.
#'
#' @note Unit names are substituted with unit symbols (e.g., kilogram --> kg).
#'   To see names instead, however the units were written, set
#'   \code{units_options(unit_style = "names")}
#'
#' @seealso \code{\link{install_unit}}, \code{\link{valid_units}}
as_units.character <- function(x, ...,
                               check_is_valid = TRUE,
                               force_single_symbol = FALSE) {

  stopifnot(is.character(x), length(x) == 1)

  if (is.na(x))
    .stop("a missing value for units is not allowed")
  # The text is kept as it is, and read when it is needed
  if (!isTRUE(check_is_valid) && !ud_is_parseable(x))
    return(.as.units(1, structure(enc2utf8(x), class = "symbolic_units")))

  u <- ud_unit(x, TRUE)
  if (!isTRUE(.units.simplify()))
    return(.as.units(1, u))
  simplified <- ud_simplify(u)
  .as.units(simplified$factor, simplified$unit)
}

#' @name units
#' @export
as_units.call <- function(x, ...) {
  as_units(.expression_text(x), ...)
}

#' @name units
#' @export
as_units.expression <- function(x, ...) {
  stopifnot(length(x) == 1)
  as_units(.expression_text(if (is.expression(x)) x[[1]] else x), ...)
}

#' @name units
#' @export
as_units.name       <- as_units.expression

#' @name units
#' @export
as_units.POSIXt <- function(x, value, ...) {
  u <- set_units(as.numeric(as.POSIXct(x)), "seconds since 1970-01-01",
                 mode = "standard")
  if (!missing(value))
    units(u) <- value
  u
}

#' @name units
#' @export
as_units.Date <- function(x, value, ...) {
  u <- set_units(as.numeric(x), "days since 1970-01-01", mode = "standard")
  if (!missing(value))
    units(u) <- value
  u
}
