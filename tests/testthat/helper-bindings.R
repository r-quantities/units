# Scoped namespace replacement without newer testthat mocking APIs. S3 method
# registration, where needed, is managed separately by the calling test.
with_units_bindings <- function(..., .expr) {
  ns <- asNamespace("units")
  replacements <- list(...)
  nms <- names(replacements)
  stopifnot(length(nms) == length(replacements), all(nzchar(nms)),
            !anyDuplicated(nms))
  originals <- mget(nms, ns, inherits = FALSE)
  locked <- vapply(nms, bindingIsLocked, TRUE, env = ns)
  replace <- function(name, value, lock) {
    if (bindingIsLocked(name, ns)) unlockBinding(name, ns)
    assign(name, value, envir = ns)
    if (lock) lockBinding(name, ns)
  }
  on.exit(for (name in nms) replace(name, originals[[name]], locked[[name]]))
  for (name in nms) replace(name, replacements[[name]], locked[[name]])
  force(.expr)
}
