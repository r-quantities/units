set_units.mixed_units = function(x, value, ..., mode = "standard") {
  if (!is.character(value))
    stop("use character string to denote target unit")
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
    values <- as.numeric(x)
    from <- units(x)
    to <- rep_len(value, length(x))
    key <- paste(vapply(from, .mixed_units_key, ""), to, sep = ".")
    groups <- split(seq_along(x), match(key, unique(key)))
    out <- vector("list", length(x))
    for (i in groups) {
      u <- set_units(values[i], from[[i[1L]]], mode = "standard")
      converted <- set_units(u, to[i[1L]], mode = "standard")
      out[i] <- mixed_units(converted)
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

