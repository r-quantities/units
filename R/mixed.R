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
    vals <- as.numeric(u)
    # Share the existing normalization/assignment path. Native code only replaces
    # scalar assembly after ordinary methods have computed values and metadata.
    if (!is.object(vals) && typeof(vals) %in% c("double", "integer", "logical", "complex") &&
        all(names(attributes(vals)) %in% "names"))
      out[i] <- mixed_reconstruct(vals, units(u))
    else
      out[i] <- lapply(vals, .as.units, value = units(u))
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
  if (!is.character(value))
    stop("use character string to denote target unit") # FIXME: rlang::quo stuff needed here?
  grouped <- .mixed_set_units_grouped(x, value)
  if (!is.null(grouped)) return(grouped)
  .mixed_set_units_legacy(x, value)
}

# Conservative fast path. Conversion policy stays in ordinary set_units methods.
.mixed_set_units_grouped <- function(x, value) {
  if (!identical(class(x), c("mixed_units", "list")) ||
      !all(names(attributes(x)) %in% c("class", "names")) ||
      is.object(value) || !all(names(attributes(value)) %in% "names") ||
      !ud_recycles(x, value) || length(value) > length(x)) return(NULL)
  # data.frame() can reject invalid row names even though the result is unnamed.
  for (nm in list(names(x), names(value)))
    if (!is.null(nm) && anyNA(nm))
      return(NULL)
  prepared <- mixed_prepare(unclass(x))
  if (is.null(prepared)) return(NULL)
  tryCatch(withCallingHandlers({
    values <- prepared$values
    from <- prepared$units
    to <- rep_len(value, length(x))
    # Preserve the legacy key's equivalence, including structurally different
    # symbolic units with the same ud_char(), but encode each dictionary entry once.
    keys <- vapply(from, .mixed_units_key, "")
    from_id <- match(keys, unique(keys))[prepared$id]
    groups <- ud_pairs(from_id, to)
    first <- vapply(groups, function(i) i[1L], 1L)
    # Legacy pasted keys can collide across different pairs. Preserve that old
    # behavior by replaying the original implementation for those unusual inputs.
    if (anyDuplicated(paste(keys[prepared$id[first]], to[first], sep = ".")))
      return(NULL)
    out <- vector("list", length(x))
    for (i in groups) {
      u <- set_units(values[i], from[[prepared$id[i[1L]]]], mode = "standard")
      converted <- set_units(u, to[i[1L]], mode = "standard")
      plain <- function(z) identical(class(z), "units") &&
        typeof(z) == "double" && length(z) == length(i) &&
        all(names(attributes(z)) %in% c("class", "units"))
      if (!plain(converted)) return(NULL)
      # mixed_units.units() reparses the printable unit through its numeric
      # constructor. Keep that ordinary assignment/normalization step, including
      # registered set_units.numeric policy, before native scalar allocation.
      rebuilt <- set_units(as.numeric(converted), as.character(units(converted)),
                           mode = "standard")
      if (!plain(rebuilt)) return(NULL)
      out[i] <- mixed_reconstruct(as.numeric(rebuilt), units(rebuilt))
    }
    .as.mixed_units(out)
  }, warning = function(w) stop("use original conversion"),
     message = function(m) stop("use original conversion")),
  error = function(e) NULL)
}

# Unusual shapes, enriched elements and diagnostic replay retain the original path.
.mixed_set_units_legacy <- function(x, value) {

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
  # Dispatch/preparation costs outweigh batching for very small lists.
  if (length(x) < 16L) return(sapply(x, drop_units))
  grouped <- .mixed_drop_units_grouped(x)
  if (!is.null(grouped)) return(grouped)
  sapply(x, drop_units)
}

# Delegate stripping to the ordinary method, without representing mixed units
# as one homogeneous vector. Only plain scalar inputs/results can be batched.
.mixed_drop_units_grouped <- function(x) {
  if (length(x) < 2L || !identical(class(x), c("mixed_units", "list")) ||
      !all(names(attributes(x)) %in% c("class", "names"))) return(NULL)
  # Avoid hashing a whole mostly-distinct vector only to replay sapply(). A
  # bounded probe may conservatively miss a speedup, never change the result.
  probe_n <- min(length(x), 256L)
  probe <- mixed_prepare(unclass(x)[seq_len(probe_n)])
  if (is.null(probe)) return(NULL)
  if (length(x) > probe_n && length(probe$units) > .98 * probe_n) return(NULL)
  prepared <- if (length(x) == probe_n) probe else mixed_prepare(unclass(x))
  if (is.null(prepared) || 2 * length(prepared$units) > length(x)) return(NULL)
  tryCatch(withCallingHandlers({
    groups <- split(seq_along(x), prepared$id)
    out <- numeric(length(x))
    for (i in groups) {
      u <- .as.units(prepared$values[i], prepared$units[[prepared$id[i[1L]]]])
      result <- drop_units(u)
      if (typeof(result) != "double" || length(result) != length(i) ||
          length(attributes(result))) return(NULL)
      out[i] <- result
    }
    names(out) <- names(x)
    out
  }, warning = function(w) stop("use element-wise drop_units"),
     message = function(m) stop("use element-wise drop_units")),
  error = function(e) NULL)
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
        out[i] <- mixed_reconstruct(drop_units(result), units(result))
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
