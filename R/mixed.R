.as.mixed_units = function(x) {
	stopifnot(is.list(unclass(x)))
	structure(x, class = c("mixed_units", "list"))
}

# constructor function:
#' Create or convert to a mixed units list-column
#' @param x numeric, or vector of class \code{units}
#' @param values character vector with units encodings, or list with symbolic units of class \code{mixed_symbolic_units}
#' @param value see values
#' @param ... ignored
#' @details if \code{x} is of class \code{units}, \code{values} should be missing or of class \code{mixed_symbolic_units}; if \code{x} is numeric, \code{values} should be a character vector the length of \code{x}.
#' @examples
#' a <- 1:4
#' u <- c("m/s", "km/h", "mg/L", "g")
#' mixed_units(a, u)
#' units(a) = as_units("m/s")
#' mixed_units(a) # converts to mixed representation
#' @export
mixed_units <- function(x, values, ...) UseMethod("mixed_units")


#' @export
mixed_units.units = function(x, values, ...) {
	stopifnot(missing(values))
	u = as.character(units(x))
	mixed_units(unclass(x), rep(u, length(x)))
}


#' @export
mixed_units.numeric = function(x, values, ...) {
	#stopifnot(length(x) == length(values), is.character(values), is.numeric(x))
	stopifnot(is.character(values), is.numeric(x))
	if (!ud_recycles(x, values))
		return(.as.mixed_units(mapply(set_units, x, values, mode = "standard", SIMPLIFY = FALSE)))

	# one set_units() per distinct unit, split back into one units object per value
	n <- max(length(x), length(values))
	nm <- names(x)
	attributes(x) <- NULL
	x <- rep_len(x, n)
	values <- rep_len(values, n)
	out <- vector("list", n)
	for (i in split(seq_len(n), match(values, unique(values)))) {
		u <- set_units(x[i], values[[i[1L]]], mode = "standard")
		out[i] <- lapply(as.numeric(u), .as.units, value = units(u))
	}
	names(out) <- nm # as mapply() names its result
	.as.mixed_units(out)
}

#' @export
#' @name mixed_units
`units<-.mixed_units` = function(x, value) {
	set_units(x, value)
}


#' @export
format.mixed_units = function(x, ...) {
	sapply(x, format, ...)
}

#' @export
`[.mixed_units` = function(x, i, ...) {
  x <- unclass(x)
  .as.mixed_units(NextMethod())
}

#' @export
`[<-.mixed_units` <- function(x, i, ..., value) {
  if (inherits(value, "units"))
    value <- mixed_units(value)
  x <- unclass(x)
  .as.mixed_units(NextMethod())
}

#' @export
c.mixed_units = function(...) {
	args = list(...)
	.as.mixed_units(do.call(c, lapply(args, unclass)))
}

#' @export
set_units.mixed_units = function(x, value, ..., mode = "standard") {
	if (! is.character(value))
		stop("use character string to denote target unit") # FIXME: rlang::quo stuff needed here?

  # conversion data frame and split
  cv <- data.frame(
    val = as.numeric(x), from = I(units(x)), to = value, idx = seq_along(x),
    stringsAsFactors = FALSE)
  sp <- paste(vapply(cv$from, .mixed_units_key, ""), cv$to, sep=".")
  sp <- factor(sp, levels=unique(sp))

  # grouped conversion
  cv <- do.call(rbind, unname(by(cv, sp, function(x) {
    x$val <- set_units(x$val, x$from[[1]], mode="standard")
    x$val <- mixed_units(set_units(x$val, x$to[1], mode="standard"))
    x
  }, simplify=FALSE)))

  # reordering
  cv[order(cv$idx), ]$val
}

# Grouping key for the units of one mixed_units element: ud_char() is much
# cheaper than as.character(), which pretty-prints.
.mixed_units_key <- function(u) if (is.null(u)) "NULL" else ud_char(u)

#' @export
as_units.mixed_units = function(x, ...) {
	set_units(do.call(c, x), value = units(x[[1]]), mode = "standard")
}


#' @export
units.mixed_units = function(x) {
  u = lapply(x, function(i) if (inherits(i, "units")) units(i) else NULL)
	structure(u, class = "mixed_symbolic_units")
}

#' @export
as.character.mixed_symbolic_units = function(x, ...) {
	sapply(x, function(i) if (!is.null(i)) as.character(i) else "NULL")
}

.cat_units_table <- function(x) {
  cat("Mixed units: ")
  if (!length(x)) return()
  x <- as.character(units(x))
  u <- unique(x)
  n <- tabulate(factor(x, u))
  cat(paste(u, " (", n, ")", sep = "", collapse = ", "), "\n")
}

#' @export
print.mixed_units = function(x, ...) {
  .cat_units_table(x)
	cat(paste(format(x, ...), collapse = ", "), "\n")
	invisible(x)
}

#' @export
str.mixed_units = function(object, ...) {
  .cat_units_table(object)
  cat(capture.output(str(unclass(object), ...))[-1], sep="\n")
}

#' @name drop_units
#' @export
drop_units.mixed_units = function(x) {
	sapply(x, drop_units)
}

#' @export
Ops.mixed_units = function(e1, e2) {
	if (inherits(e2, "units"))
		e2 = mixed_units(e2)
  if (!missing(e2) && .Generic %in% c("==", "!=", "*", "/", "+", "-")) {
    grouped <- .mixed_ops_grouped(e1, e2, .Generic)
    if (!is.null(grouped)) return(grouped)
  }
    ret = switch(.Generic,
			"==" = mapply(function(x, y) { x == y }, e1, e2, SIMPLIFY = TRUE),
			"!=" = mapply(function(x, y) { x != y }, e1, e2, SIMPLIFY = TRUE),
			"*"  = mapply(function(x, y) { x * y  }, e1, e2, SIMPLIFY = FALSE),
			"/"  = mapply(function(x, y) { x / y  }, e1, e2, SIMPLIFY = FALSE),
			"+"  = mapply(function(x, y) { x + y  }, e1, e2, SIMPLIFY = FALSE),
			"-"  = mapply(function(x, y) { x - y  }, e1, e2, SIMPLIFY = FALSE),
			stop(paste("operation", .Generic, "not supported"))
		)
	if (is.list(ret))
		ret = .as.mixed_units(ret)
	ret
}

# Group only ordinary operands. All unit policy remains in the ordinary methods;
# diagnostics or unsupported data cause a replay through the original method.
.mixed_ops_grouped <- function(e1, e2, op) {
  n1 <- length(e1)
  n2 <- length(e2)
  if (!n1 || !n2 || max(n1, n2) < 2L || max(n1, n2) %% min(n1, n2)) return(NULL)
  operand <- function(x) {
    if (identical(class(x), c("mixed_units", "list")))
      return(mixed_prepare(unclass(x)))
    if (!is.object(x) && (is.numeric(x) || is.logical(x)) && !is.complex(x) &&
        all(names(attributes(x)) %in% "names")) {
      attributes(x) <- NULL
      return(list(values = x, id = rep.int(0L, length(x)), units = list()))
    }
    NULL
  }
  tryCatch(withCallingHandlers({
    a <- operand(e1)
    if (is.null(a)) return(NULL)
    b <- operand(e2)
    if (is.null(b)) return(NULL)
    n <- max(n1, n2)
    a$values <- rep_len(a$values, n)
    a$id <- rep_len(a$id, n)
    b$values <- rep_len(b$values, n)
    b$id <- rep_len(b$id, n)
    groups <- ud_pairs(a$id, b$id)
    # Scalar reconstruction and per-group dispatch outweigh batching when unit
    # pairs are scarcely reused. Keep at least two elements per group on average.
    if (2 * length(groups) > n) return(NULL)
    comparison <- op %in% c("==", "!=")
    out <- if (comparison) logical(n) else vector("list", n)
    for (i in groups) {
      left <- a$values[i]
      right <- b$values[i]
      ua <- a$id[i[1L]]
      ub <- b$id[i[1L]]
      if (ua) left <- .as.units(left, a$units[[ua]])
      if (ub) right <- .as.units(right, b$units[[ub]])
      result <- do.call(op, list(left, right))
      if (length(result) != length(i)) return(NULL)
      if (comparison) {
        if (!is.logical(result) || length(attributes(result))) return(NULL)
        out[i] <- result
      }
      else {
        # Reject unexpected method results rather than discard their attributes.
        if (!identical(class(result), "units") ||
            !all(names(attributes(result)) %in% c("class", "units"))) return(NULL)
        out[i] <- lapply(drop_units(result), .as.units, value = units(result))
      }
    }
    # mapply() uses names from the first operand, padding with NA on recycling.
    names(out) <- names(e1)
    if (comparison) out else .as.mixed_units(out)
  }, warning = function(w) stop("use element-wise arithmetic"),
     message = function(m) stop("use element-wise arithmetic")),
  error = function(e) NULL)
}

#' @export
unique.mixed_units <- function(x, incomparables = FALSE, ...) {
  .as.mixed_units(NextMethod())
}

#' @export
as.data.frame.mixed_units <- as.data.frame.AsIs
