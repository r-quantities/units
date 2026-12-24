# A vector with one unit per element is stored like a factor: a numeric vector
# with two attributes, `id` (the position of the unit of each element, or NA)
# and `units` (the text of the distinct units). ud_mixed*() always return it in
# the same form, so that two vectors with the same contents are identical.

# constructor function:
#' Create or convert to a vector with mixed units
#'
#' Each element of the vector has its own unit.
#'
#' @param x numeric, or vector of class \code{units}
#' @param values character vector with units encodings; it is recycled if needed
#' @param ... ignored
#' @details if \code{x} is of class \code{units}, \code{values} should be missing; if \code{x} is numeric, \code{values} should be a character vector the length of \code{x}.
#'
#' Arithmetic and comparison operators work element by element, also with an
#' operand of class \code{units}. An element, \code{x[[i]]}, is an object of class
#' \code{units}. Summaries are not available: convert the vector first to a
#' single unit with \code{as_units}, which uses the unit of the first element.
#'
#' @examples
#' a <- 1:4
#' u <- c("m/s", "km/h", "mg/L", "g")
#' mixed_units(a, u)
#' units(a) = as_units("m/s")
#' mixed_units(a) # converts to mixed representation
#' @export
mixed_units <- function(x, values, ...) UseMethod("mixed_units")

#' @export
mixed_units.units <- function(x, values, ...) {
  stopifnot(missing(values))
  nm <- names(x)
  out <- ud_mixed_make(as.numeric(x), rep.int(1L, length(x)), .text(units(x)))
  names(out) <- nm
  out
}

#' @export
mixed_units.mixed_units <- function(x, values, ...) {
  stopifnot(missing(values))
  x
}

#' @export
mixed_units.numeric <- function(x, values, ...) {
  stopifnot(is.character(values), is.numeric(x))
  out <- ud_mixed(as.numeric(x), values)
  if (length(x) == length(out)) names(out) <- names(x)
  out
}

#' @name mixed_units
#' @param value character vector with the target units, or a single unit
#' @export
`units<-.mixed_units` <- function(x, value) {
  if (is.null(value)) drop_units(x) else set_units(x, value)
}

#' @export
set_units.mixed_units <- function(x, value, ..., mode = "standard") {
  if (inherits(value, "units"))
    value <- units(value)
  if (inherits(value, "symbolic_units") || inherits(value, "mixed_symbolic_units"))
    value <- .text(value)
  if (!is.character(value))
    stop("use character string to denote target unit")
  if (!length(value))
    stop("no target units")
  out <- ud_mixed_convert(x, value)
  names(out) <- names(x)
  out
}

#' @export
as_units.mixed_units <- function(x, ...) {
  if (!length(x))
    return(.as.units(numeric(0), unitless))
  u <- ud_unit(.mixed_text(x)[1L])
  out <- .as.units(as.numeric(set_units(x, .text(u))), u)
  names(out) <- names(x)
  out
}

#' @export
units.mixed_units <- function(x) {
  structure(.mixed_text(x), class = "mixed_symbolic_units")
}

.mixed_text <- function(x) attr(x, "units")[attr(x, "id")]

#' @export
as.character.mixed_symbolic_units <- function(x, ...) {
  as.character.symbolic_units(unclass(x), ...)
}

#' @export
format.mixed_symbolic_units <- function(x, ...) {
  format.symbolic_units(unclass(x), ...)
}

#' @export
print.mixed_symbolic_units <- function(x, ...) {
  print(format(x), quote = FALSE)
  invisible(x)
}

#' @name drop_units
#' @export
drop_units.mixed_units <- function(x) {
  attributes(x) <- list(names = names(x))
  x
}

# ---- Vectors ----

# Missing values need no unit: c(x, NA), x[i] <- NA
.as_mixed <- function(x) {
  if (is.object(x) || !is.atomic(x) || !all(is.na(x)))
    return(mixed_units(x))
  out <- ud_mixed_make(as.numeric(x), rep(NA_integer_, length(x)), character(0))
  names(out) <- names(x)
  out
}

.mixed_select <- function(x, i) {
  values <- drop_units(x)[i]
  id <- setNames(attr(x, "id"), names(x))[i]
  out <- ud_mixed_make(as.numeric(values), unname(id), attr(x, "units"))
  names(out) <- names(values)
  out
}

#' @export
`[.mixed_units` <- function(x, i, ...) {
  if (missing(i)) x else .mixed_select(x, i)
}

#' @export
`[[.mixed_units` <- function(x, i, ...) {
  position <- setNames(seq_along(x), names(x))[[i]]
  text <- .mixed_text(x)[[position]]
  value <- as.numeric(x)[[position]]
  if (is.na(text)) value else .as.units(value, ud_unit(text))
}

#' @export
`[<-.mixed_units` <- function(x, i, ..., value) {
  value <- .as_mixed(value)
  values <- drop_units(x)
  text <- setNames(.mixed_text(x), names(x))
  if (missing(i)) i <- seq_along(x)
  values[i] <- as.numeric(value)
  text[i] <- .mixed_text(value)
  .mixed_from_text(values, text)
}

#' @export
`[[<-.mixed_units` <- function(x, i, ..., value) {
  stopifnot(length(i) == 1L, length(value) == 1L)
  x[i] <- value
  x
}

.mixed_from_text <- function(values, text) {
  u <- unique(text[!is.na(text)])
  out <- ud_mixed_make(as.numeric(values), match(text, u), u)
  names(out) <- names(values)
  out
}

#' @export
c.mixed_units <- function(...) {
  args <- lapply(list(...), function(x) if (is.null(x)) x else .as_mixed(x))
  args <- args[lengths(args) > 0]
  .mixed_from_text(do.call(c, c(list(numeric(0)), lapply(args, drop_units))),
                   as.character(unlist(lapply(unname(args), .mixed_text))))
}

#' @export
rep.mixed_units <- function(x, ...) {
  .mixed_select(x, rep(seq_along(x), ...))
}

#' @export
as.list.mixed_units <- function(x, ...) {
  out <- lapply(seq_along(x), function(i) x[[i]])
  names(out) <- names(x)
  out
}

#' @export
duplicated.mixed_units <- function(x, incomparables = FALSE, ...) {
  duplicated(data.frame(as.numeric(x), attr(x, "id")), ...)
}

#' @export
unique.mixed_units <- function(x, incomparables = FALSE, ...) {
  unname(x[!duplicated(x, ...)])
}

#' @export
as.data.frame.mixed_units <- function(x, row.names = NULL, optional = FALSE, ...,
                                      nm = deparse1(substitute(x))) {
  force(nm)
  as.data.frame.vector(x, row.names, optional, ..., nm = nm)
}

# ---- Operations ----

.mixed_ops <- function(e1, e2, op) {
  classed <- function(x) inherits(x, "units") || inherits(x, "mixed_units")
  if (op %in% c("*", "/")) {
    if (!classed(e1)) .check_number(e1)
    if (!classed(e2)) .check_number(e2)
  } else if (op %in% c("+", "-", "==", "!=", "<", ">", "<=", ">=")) {
    if (!classed(e1) || !classed(e2))
      stop("both operands of the expression should be \"units\" objects")
  } else {
    stop(paste("operation", op, "not supported"))
  }
  out <- ud_mixed_ops(e1, e2, op, !isFALSE(.units.simplify()))
  nm <- if (length(e1) == length(out)) names(e1)
  if (is.null(nm) && length(e2) == length(out)) nm <- names(e2)
  names(out) <- nm
  out
}

# The numbers alone have no meaning, because their units differ.
.mixed_error <- function(what)
  stop("'", what, "' is not available for mixed units: convert them first to a ",
       "single unit with as_units()", call. = FALSE)

#' @export
Math.mixed_units <- function(x, ...) .mixed_error(.Generic)

#' @export
Summary.mixed_units <- function(..., na.rm = FALSE) .mixed_error(.Generic)

#' @export
mean.mixed_units <- function(x, ...) .mixed_error("mean")

#' @export
median.mixed_units <- function(x, na.rm = FALSE, ...) .mixed_error("median")

#' @export
quantile.mixed_units <- function(x, ...) .mixed_error("quantile")

#' @export
xtfrm.mixed_units <- function(x) .mixed_error("order")

#' @export
is.numeric.mixed_units <- function(x) FALSE

# ---- Text ----

#' @export
format.mixed_units <- function(x, ...) {
  gr <- units_options("group")
  u <- format(units(x))
  values <- vapply(as.numeric(x), format, "", ...)
  setNames(paste(values, ifelse(is.na(u), "", paste0(gr[1], u, gr[2]))),
           names(x))
}

.cat_units_table <- function(x) {
  cat("Mixed units: ")
  if (!length(x)) return()
  n <- tabulate(attr(x, "id"), length(attr(x, "units")))
  u <- format.symbolic_units(attr(x, "units"))
  cat(paste(u, " (", n, ")", sep = "", collapse = ", "), "\n")
}

#' @export
print.mixed_units <- function(x, ...) {
  .cat_units_table(x)
  values <- format(x, ...)
  if (!is.null(names(x)))
    print(setNames(values, names(x)), quote = FALSE)
  else
    cat(paste(values, collapse = ", "), "\n")
  invisible(x)
}

#' @export
str.mixed_units <- function(object, ...) {
  .cat_units_table(object)
  str(drop_units(object), ...)
}
