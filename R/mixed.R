# A vector with one unit per element is stored like a factor: a numeric vector
# with two attributes, `index` (the position of the unit of each element, or
# NA) and `units` (the text of the distinct units). ud_mixed*() always return it
# in the same form, so that two vectors with the same contents are identical.
# The name `id` is not used because package 'errors' has an attribute with it.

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
  if (is.null(value))
    return(drop_units(x))
  if (inherits(value, "units"))
    value <- units(value)
  if (inherits(value, "symbolic_units") || inherits(value, "mixed_symbolic_units"))
    value <- .text(value)
  if (!is.character(value))
    .stop("use character string to denote target unit")
  if (!length(value))
    .stop("no target units")
  out <- ud_mixed_convert(x, value)
  names(out) <- names(x)
  out
}

# As with a single unit, so that other classes need to define only `units<-`
#' @export
set_units.mixed_units <- function(x, value, ..., mode = "standard") {
  units(x) <- value
  x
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
  structure(setNames(.mixed_text(x), names(x)), class = "mixed_symbolic_units")
}

#' @export
`[.mixed_symbolic_units` <- function(x, i) {
  structure(unclass(x)[i], class = "mixed_symbolic_units")
}

# The unit of one element, or NULL if it is a missing value without a unit
#' @export
`[[.mixed_symbolic_units` <- function(x, i, ...) {
  text <- .subset2(x, i)
  if (!is.na(text)) ud_unit(text)
}

#' @export
`$.mixed_symbolic_units` <- function(x, name) {
  if (name %in% names(x)) x[[name]]
}

#' @export
as.list.mixed_symbolic_units <- function(x, ...) {
  lapply(unclass(x), function(text) if (!is.na(text)) ud_unit(text))
}

.mixed_text <- function(x) attr(x, "units")[attr(x, "index")]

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

# From values, maybe with names, and the position of the unit of each one
.mixed_from_id <- function(values, id, units) {
  out <- ud_mixed_make(as.numeric(values), as.integer(id), units)
  names(out) <- names(values)
  out
}

# The position of the unit of each element, with names only if `i` needs them
.mixed_id <- function(x, i) {
  id <- attr(x, "index")
  if (is.character(i)) setNames(id, names(x)) else id
}

#' @export
`[.mixed_units` <- function(x, i, ...) {
  if (missing(i)) return(x)
  .mixed_from_id(drop_units(x)[i], .mixed_id(x, i)[i], attr(x, "units"))
}

#' @export
`[[.mixed_units` <- function(x, i, ...) {
  # Without a copy of the vector, because this is called in loops
  value <- .subset2(x, i)
  id <- .subset2(.mixed_id(x, i), i)
  if (is.na(id)) value else .as.units(value, ud_unit(attr(x, "units")[[id]]))
}

# Classes that extend this one, such as quantities, have more than units. They
# would lose it if another argument selects the method, so theirs is called.
.is_extended <- function(x) {
  inherits(x, "mixed_units") && class(x)[1L] != "mixed_units"
}

#' @export
`[<-.mixed_units` <- function(x, i, ..., value) {
  value <- .as_mixed(value)
  if (missing(i)) i <- seq_along(x)
  if (.is_extended(value[0]) && !.is_extended(x)) {
    x <- c(value[0], x)
    x[i] <- value
    return(x)
  }
  values <- drop_units(x)
  id <- .mixed_id(x, i)
  values[i] <- as.numeric(value)
  id[i] <- attr(value, "index") + length(attr(x, "units"))
  .mixed_from_id(values, id, c(attr(x, "units"), attr(value, "units")))
}

#' @export
`[[<-.mixed_units` <- function(x, i, ..., value) {
  stopifnot(length(i) == 1L, length(value) == 1L)
  x[i] <- value
  x
}

# As in a list, but without partial matching
#' @export
`$.mixed_units` <- function(x, name) {
  if (name %in% names(x)) x[[name]]
}

#' @export
`$<-.mixed_units` <- function(x, name, value) {
  x[[name]] <- value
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
  if (!.is_extended(args[[1L]])) {
    empty <- lapply(unname(Filter(.is_extended, args)), `[`, 0)
    if (length(empty) && .is_extended(empty[[1L]]))
      return(do.call(c, c(empty[1L], args)))
  }
  args <- args[lengths(args) > 0]
  units <- lapply(unname(args), attr, "units")
  before <- cumsum(c(0L, lengths(units)))[seq_along(args)]
  id <- Map(function(x, k) attr(x, "index") + k, unname(args), before)
  .mixed_from_id(do.call(c, c(list(numeric(0)), lapply(args, drop_units))),
                 unlist(id), as.character(unlist(units)))
}

#' @export
rep.mixed_units <- function(x, ...) {
  .mixed_from_id(rep(drop_units(x), ...), rep(attr(x, "index"), ...),
                 attr(x, "units"))
}

#' @export
as.list.mixed_units <- function(x, ...) {
  values <- as.numeric(x)
  id <- attr(x, "index")
  units <- lapply(attr(x, "units"), ud_unit)
  out <- lapply(seq_along(x), function(i)
    if (is.na(id[i])) values[i] else .as.units(values[i], units[[id[i]]]))
  names(out) <- names(x)
  out
}

#' @export
duplicated.mixed_units <- function(x, incomparables = FALSE, ...) {
  values <- as.numeric(x)
  out <- logical(length(x))
  # Among those with the same unit, or without it
  for (i in split(seq_along(x), factor(attr(x, "index"), exclude = NULL)))
    out[i] <- duplicated(values[i], ...)
  out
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
      .stop("both operands of the expression should be \"units\" objects",
            type = "missing_units")
  } else {
    .stop(paste("operation", op, "not supported"), type = "not_meaningful")
  }
  out <- ud_mixed_ops(e1, e2, op, !isFALSE(.units.simplify()))
  if (!is.null(attr(out, "point"))) {
    .warn_difference(attr(out, "point"), attr(out, "result"))
    attr(out, "point") <- attr(out, "result") <- NULL
  }
  nm <- if (length(e1) == length(out)) names(e1)
  if (is.null(nm) && length(e2) == length(out)) nm <- names(e2)
  names(out) <- nm
  out
}

# The numbers alone have no meaning, because their units differ.
.mixed_error <- function(what)
  .stop("'", what, "' is not available for mixed units: convert them first to a ",
        "single unit with as_units()", type = "not_meaningful", call. = FALSE)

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
  if (!length(attr(x, "units"))) return(cat("\n"))
  n <- tabulate(attr(x, "index"), length(attr(x, "units")))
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
