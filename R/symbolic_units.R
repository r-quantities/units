# The unit of an object is the text of the unit in the canonical form of udu++,
# with class "symbolic_units". Everything else is asked to the library, which
# remembers the texts that it has read.

# Text of one or more units, without class.
.text <- function(x) {
  if (is.list(x)) x <- ud_unit(x)
  as.character(unclass(x))
}

#' @export
Ops.symbolic_units <- function(e1, e2) {
  if (nargs() == 1)
    .stop(paste("unary", .Generic, "not defined for \"units\" objects"),
          type = "not_meaningful")
  switch(
    .Generic,
    "==" = .text(e1) == .text(e2),
    "!=" = .text(e1) != .text(e2),
    .stop(paste("operation", .Generic, "not allowed for symbolic operators"),
          type = "not_meaningful")
  )
}

#' The "unit" type for vectors that are actually dimension-less.
#' @export
unitless <- structure("1", class = "symbolic_units")

#' @export
as.character.symbolic_units <- function(x, ...,
                                        neg_power = units_options("negative_power"),
                                        escape_units = FALSE, prod_sep = "*",
                                        plot_sep = "", style = "") {
  ud_label(x, neg_power, escape_units, prod_sep, plot_sep,
           units_options("unitless_symbol"), style)
}

# For people. The text of as.character() may be stored, so it does not depend on
# the style.
#' @export
format.symbolic_units <- function(x, ...) {
  as.character.symbolic_units(x, ..., style = units_options("unit_style"))
}

#' @export
print.symbolic_units <- function(x, ...) {
  print(format(x), quote = FALSE)
  invisible(x)
}

# For packages that read or change the two fields that this class used to have,
# by name or by position.
.parts <- function(x) ud_parts(if (is.list(x)) ud_unit(x) else x)

# An empty text is the same as nothing.
.from_parts <- function(parts) {
  ud_unit(lapply(parts, function(x) x[!x %in% ""]), TRUE)
}

#' @export
`$.symbolic_units` <- function(x, name) {
  .parts(x)[[name]]
}

#' @export
`[.symbolic_units` <- function(x, i) {
  .parts(x)[i]
}

#' @export
`[[.symbolic_units` <- function(x, i, ...) {
  .parts(x)[[i]]
}

#' @export
`[[<-.symbolic_units` <- function(x, i, value) {
  parts <- .parts(x)
  if (!i %in% c(names(parts), seq_along(parts)))
    .stop("only the numerator and the denominator of a unit can be changed")
  parts[[i]] <- as.character(value)
  .from_parts(parts)
}

#' @export
`[<-.symbolic_units` <- function(x, i, value) {
  parts <- .parts(x)
  fields <- names(parts)
  parts[i] <- if (is.null(value)) list(NULL) else value
  if (!identical(names(parts), fields))
    .stop("only the numerator and the denominator of a unit can be changed")
  .from_parts(lapply(parts, as.character))
}

#' @export
`$<-.symbolic_units` <- function(x, name, value) {
  x[[name]] <- value
  x
}

#' Convert units to their base units
#'
#' Convert the units of a \code{units} object to their base units, as defined by
#' the units database (SI units).
#'
#' @param x object of class \code{units}.
#' @param simplify logical; if \code{TRUE} (default), the resulting units are
#' replaced by the derived unit with the same meaning, if any (e.g., \code{J}).
#' @param keep_fraction logical; if \code{TRUE} (default), the numerator and
#' the denominator are converted separately.
#'
#' @return An object of class \code{units} with units converted to base units.
#' @export
#'
#' @examples
#' x <- set_units(32, mJ/g)
#' convert_to_base(x)
#' convert_to_base(x, keep_fraction=FALSE)
#' convert_to_base(x, simplify=FALSE)
#' convert_to_base(x, simplify=FALSE, keep_fraction=FALSE)
convert_to_base <- function(x, simplify = TRUE, keep_fraction = TRUE) {
  stopifnot(inherits(x, "units"))
  units(x) <- ud_base(units(x), simplify, keep_fraction)
  x
}
