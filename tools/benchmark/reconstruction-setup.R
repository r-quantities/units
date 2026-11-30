# Use the installed helper (or compile the historical prototype) and replace only the packing call
# inside this R session. Installed files and package sources remain unchanged.
setup_reconstruction <- function(mode = c("r", "native")) {
  mode <- match.arg(mode)
  ns <- asNamespace("units")
  helper_env <- new.env(parent = ns)
  integrated <- exists("mixed_reconstruct", ns, inherits = FALSE)
  if (integrated) helper_env$reconstruct_native <- get("mixed_reconstruct", ns)
  else Rcpp::sourceCpp("tools/benchmark/reconstruction.cpp", env = helper_env)
  grouped <- get(".mixed_ops_grouped", ns)
  original <- quote(lapply(drop_units(result), .as.units, value = units(result)))
  installed <- quote(mixed_reconstruct(drop_units(result), units(result)))
  replacement <- if (integrated) installed else quote(reconstruct_native(drop_units(result), units(result)))
  found <- 0L
  replace <- function(expr) {
    if (identical(expr, original) || identical(expr, installed)) {
      found <<- found + 1L
      return(if (mode == "native") replacement else original)
    }
    if (is.call(expr)) for (i in seq_along(expr)) expr[i] <- list(replace(expr[[i]]))
    expr
  }
  body(grouped) <- replace(body(grouped))
  stopifnot(found == 1L)
  environment(grouped) <- helper_env
  grouped <- compiler::cmpfun(grouped)
  unlockBinding(".mixed_ops_grouped", ns)
  assign(".mixed_ops_grouped", grouped, envir = ns)
  lockBinding(".mixed_ops_grouped", ns)
  list(native = helper_env$reconstruct_native, grouped = grouped,
       implementation = if (integrated) "installed mixed_reconstruct" else "sourceCpp prototype")
}
