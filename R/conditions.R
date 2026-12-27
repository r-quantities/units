#' Classes of errors and warnings
#'
#' All the errors raised by this package have class \code{units_error}, and all
#' the warnings, \code{units_warning}. Those that a program may want to handle
#' have another class too, so that there is no need to look at the message, which
#' may change between versions.
#'
#' The classes of errors are the following:
#' \describe{
#'   \item{\code{units_error_parse}}{The text cannot be read as a unit.}
#'   \item{\code{units_error_unknown_unit}}{The text can be read, but there is no
#'     such unit.}
#'   \item{\code{units_error_not_convertible}}{The units measure different
#'     quantities.}
#'   \item{\code{units_error_missing_units}}{An operand has no units, and the
#'     operation needs them.}
#'   \item{\code{units_error_not_meaningful}}{The operation has no meaning for
#'     these units, such as the sum of two temperatures in Celsius, or it is not
#'     available for objects with units.}
#'   \item{\code{units_error_definition}}{A unit cannot be defined or removed, or
#'     a database cannot be loaded, whatever the cause is.}
#' }
#'
#' And these are the classes of warnings:
#' \describe{
#'   \item{\code{units_warning_units_dropped}}{The result has no units, because
#'     the operation has no meaning for them.}
#'   \item{\code{units_warning_difference}}{The result of multiplying or dividing
#'     a unit with its own zero, such as \code{degC}, is a difference.}
#' }
#'
#' There are two exceptions. Arguments of a wrong type or length may raise errors
#' without these classes, and warnings about deprecated functions have class
#' \code{deprecatedWarning}, as usual in R.
#'
#' @name units-conditions
#' @seealso \code{\link{tryCatch}}, \code{\link{ud_are_convertible}}.
#' @examples
#' x <- set_units(1:3, m)
#'
#' # only this error is handled, and any other one stops the execution
#' tryCatch(
#'   set_units(x, s),
#'   units_error_not_convertible = function(e) NA
#' )
#'
#' # only this warning is silenced
#' withCallingHandlers(
#'   sin(x),
#'   units_warning_units_dropped = function(w) invokeRestart("muffleWarning")
#' )
NULL

# Like stop() and warning(), with the classes documented above. `type` is the
# last part of the most specific one, if any.
.stop <- function(..., type = NULL, call. = TRUE) {
  call <- if (call.) sys.call(-1)
  stop(errorCondition(.makeMessage(...), call = call,
                      class = .condition_class("units_error", type)))
}

.warning <- function(..., type = NULL, call. = TRUE) {
  call <- if (call.) sys.call(-1)
  warning(warningCondition(.makeMessage(...), call = call,
                           class = .condition_class("units_warning", type)))
}

.condition_class <- function(class, type) {
  c(if (!is.null(type)) paste0(class, "_", type), class)
}
