# Separate sessions: Rscript --vanilla tools/benchmark/mixed-compatibility.R LIBRARY OUTPUT [BASELINE] [--deps=LIBRARY] [--require-optional]
# OUTPUT and BASELINE are RDS files. A comparison exits nonzero on differences.
args <- commandArgs(TRUE)
require_optional <- "--require-optional" %in% args
dep_arg <- grep("^--deps=", args, value = TRUE)
if (length(dep_arg) > 1L) stop("supply --deps only once")
deps <- if (length(dep_arg)) normalizePath(sub("^--deps=", "", dep_arg), mustWork = TRUE) else character()
args <- args[!grepl("^--deps=", args) & args != "--require-optional"]
if (length(args) < 2L || length(args) > 3L)
  stop("usage: mixed-compatibility.R LIBRARY OUTPUT [BASELINE]")
if (length(args) == 3L && identical(normalizePath(args[2], mustWork = FALSE),
                                   normalizePath(args[3], mustWork = TRUE)))
  stop("OUTPUT must differ from BASELINE")
.libPaths(c(normalizePath(args[1], mustWork = TRUE), deps, .libPaths()))
library(units)
if (!identical(normalizePath(dirname(find.package("units"))),
               normalizePath(args[1]))) stop("units was not loaded from LIBRARY")

cases <- list()
add <- function(name, expr, packages = character()) {
  stopifnot(!name %in% names(cases))
  cases[[name]] <<- list(expr = substitute(expr), packages = packages)
}
fixtures <- function() {
  e <- new.env(parent = globalenv())
  evalq({
    x <- mixed_units(c(a = 1, b = NA, c = 3, d = 4), c("m", "s", "m", "s"))
    y <- mixed_units(c(100, 2), c("cm", "s"))
    h <- mixed_units(c(a = 1, b = 100), c("m", "cm"))
    unknown <- x[c(1, NA, 3)]
    a <- mixed_units(c(a = 1), "m")
    b <- mixed_units(c(b = 2, c = 3), "m")
  }, e)
  e
}
add("storage", list(typeof = typeof(x), class = class(x), attributes = attributes(x),
                    numeric = is.numeric(x), list = is.list(x)))
access <- alist(x, x[c(4, 1, NA, 9)], x[FALSE], x["absent"], x[[2]],
  x[["absent"]], x[[NA_integer_]], x[[1.5]], x$a, x$absent,
  x[c(TRUE, FALSE, TRUE)], unname(x), as.list(x), as.vector(x),
  lapply(x, identity), {out <- list(); for (v in x) out <- c(out, list(v)); out},
  units(x), units(unknown), lengths(x), is.na(x), is.na(unknown),
  drop_units(x), drop_units(unknown), format(x), as.numeric(x), as.numeric(unknown),
  as.character(x), rep(x, 2), rep(x, 0),
  c(x, y), c(a = x, b = y), c(x, NULL), c(x, 1), c(1, x),
  unique(x), duplicated(x), anyDuplicated(x), duplicated(c(x, x), fromLast = TRUE),
  duplicated(x, incomparables = x[1]),
  as_units(h), as_units(x), as_units(x[FALSE]), as.data.frame(x),
  t(as.data.frame(x)), mean(h), var(h), scale(h),
  lm(response ~ predictor, data = data.frame(response = 1:2, predictor = I(h))))
for (i in seq_along(access)) {
  name <- paste0("access/", paste(deparse(access[[i]]), collapse = " "))
  cases[[name]] <- list(expr = access[[i]], packages = character())
}
construction <- alist(
  mixed_units(numeric(), character()), mixed_units(numeric(), "m"),
  mixed_units(1, character()), mixed_units(1, "m"),
  mixed_units(c(a = 5), c("m", "s", "m")), mixed_units(1:3, c("m", "s")),
  mixed_units(1:4, c("100 m", "meter", "m", "degC")),
  mixed_units(set_units(c(a = 1, b = NA), m)),
  set_units(x, c("cm", "min")), set_units(x, "m"),
  set_units(x[FALSE], character()), set_units(x[1:2], c("cm", "s", "cm")),
  set_units(x[1], NA_character_), set_units(h, "km"))
for (expr in construction)
  cases[[paste0("construct/", paste(deparse(expr), collapse = " "))]] <-
    list(expr = expr, packages = character())
replacement <- alist(
  {z <- x; z[1:2] <- y; z}, {z <- x; z[1] <- 5; z},
  {z <- x; z[1] <- NA; z}, {z <- x; z[[1]] <- 5; z},
  {z <- x; z[[1]] <- NA; z}, {z <- x; z[1] <- NULL; z},
  {z <- x; z[[1]] <- NULL; z}, {z <- x; z[[1]] <- set_units(5, kg); z},
  {z <- x; z[1:2] <- set_units(5, kg); z},
  {z <- x; z[7] <- y[1]; z}, {z <- x; z[NA] <- a; z},
  {z <- x; z[] <- a; z}, {z <- x; z$new <- set_units(5, kg); z},
  {z <- x; length(z) <- 2; z}, {z <- x; length(z) <- 6; z},
  {z <- x; z[[1]] <- "text"; z})
for (expr in replacement)
  cases[[paste0("replace/", paste(deparse(expr), collapse = " "))]] <-
    list(expr = expr, packages = character())

for (op in c("+", "-", "*", "/", "==", "!=")) {
  for (pair in list(alist(x, y), alist(x, 2), alist(2, x), alist(a, b),
                   alist(x[1:3], y), alist(x[FALSE], y), alist(unknown, 2),
                   alist(x, matrix(1:4)), alist(x, set_units(1, m)),
                   alist(set_units(1, m), x))) {
    expr <- as.call(c(list(as.name(op)), pair))
    cases[[paste0("arithmetic/", paste(deparse(expr), collapse = " "))]] <-
      list(expr = expr, packages = character())
  }
}
add("arithmetic/unary-minus", -x)
add("arithmetic/power", x^2)
add("arithmetic/unsupported-comparison", x < y)
add("equality/identical", identical(h, mixed_units(c(a = 1, b = 100), c("m", "cm"))))
add("equality/reordered-occurrences", identical(h, h[2:1][2:1]))
add("equality/all.equal-convertible", all.equal(h, mixed_units(c(a = 100, b = 1), c("cm", "m"))))
add("integration/arrange", dplyr::arrange(data.frame(x = mixed_units(c(5, 100, 1),
    c("m", "cm", "km")))), "dplyr")
add("quantities/set-errors", errors::set_errors(h, 0.1), c("quantities", "errors"))
add("quantities/parse", quantities::parse_quantities(c("1(1) m", "2(1) s")), "quantities")
for (expr in alist(q * 2, 2 * q, q + q, q * q, set_units(q, "cm"),
                  q[[1]], errors::errors(q), drop_units(q), as_units(q))) {
  cases[[paste0("quantities/", paste(deparse(expr), collapse = " "))]] <- list(
    expr = substitute({q <- errors::set_errors(h, 0.1); EXPR}, list(EXPR = expr)),
    packages = c("quantities", "errors"))
}

# Conversion-specific cases: compare raw structure and diagnostics, not just values.
for (expr in alist(
  set_units(h, "cm"), set_units(h, c("cm", "m")),
  set_units(h, rep(c("cm", "m"), 2)), set_units(h, c("cm", "m", "km")),
  set_units(h[FALSE], character()), set_units(h[FALSE], "m"),
  set_units(h, character()), set_units(h, NA_character_),
  set_units(h, "not_a_real_unit"), set_units(h, "s"), set_units(h, 1),
  {z <- h; names(z) <- c("a", "a"); set_units(z, "cm")},
  {z <- h; names(z) <- c("", "b"); set_units(z, "cm")},
  set_units(unname(h), setNames(c("cm", "m"), c("a", NA_character_))),
  set_units(h, c(a = "cm", b = "m")), set_units(h, matrix(c("cm", "m"))),
  set_units(h, structure("cm", class = "AsIs")),
  set_units(h, "cm", mode = "symbols"),
  {z <- h; names(z) <- c("", NA_character_); set_units(z, "cm")},
  {z <- h; attr(z, "note") <- "outer"; set_units(z, "cm")},
  {z <- h; attr(z[[1]], "note") <- "inner"; set_units(z, "cm")},
  set_units(h[c(1, NA)], "cm"),
  set_units(mixed_units(c(NA_real_, NaN, Inf, -Inf), "m"), "cm"),
  set_units(mixed_units(c(0, 100), c("degC", "degC")), "K"),
  set_units(mixed_units(1:4, "m/s"), "km/h"),
  set_units(mixed_units(1:4, "m^2"), "cm*cm"),
  set_units(mixed_units(1:4, "1"), ""),
  set_units(mixed_units(1:4, "m"), "100 m"),
  set_units(mixed_units(1:4, "m"), "meter"))) {
  cases[[paste0("conversion/", paste(deparse(expr), collapse = " "))]] <-
    list(expr = expr, packages = character())
}
for (expr in alist(set_units(q, "cm"), set_units(q, c("cm", "m")),
                  set_units(q, rep("cm", 4)), set_units(q[FALSE], "cm"))) {
  cases[[paste0("conversion/quantities/", paste(deparse(expr), collapse = " "))]] <- list(
    expr = substitute({q <- errors::set_errors(h, 0.1); EXPR}, list(EXPR = expr)),
    packages = c("quantities", "errors"))
}

# Drop-units simplification, names and element-level metadata.
for (expr in alist(
  drop_units(x[FALSE]), drop_units(x[1]),
  drop_units(mixed_units(rep(1, 100), rep(c("m", "s"), 50))),
  drop_units(mixed_units(c(NA_real_, NaN, Inf, -Inf), "m")),
  {z <- x; names(z) <- c("", NA_character_, "a", "a"); drop_units(z)},
  {z <- x; attr(z, "note") <- "outer"; drop_units(z)},
  {z <- x; attr(z[[1]], "note") <- "inner"; drop_units(z)},
  {z <- x; names(z[[1]]) <- "inner"; drop_units(z)},
  {z <- x; z[[1]] <- NULL; drop_units(z)},
  {z <- x; z[[1]] <- 1; drop_units(z)},
  {z <- x; z[[1]] <- set_units(1:2, m); drop_units(z)},
  {z <- x; z[[1]] <- set_units(numeric(), m); drop_units(z)},
  {z <- x; z[[1]] <- set_units(matrix(1:4, 2), m); drop_units(z)},
  drop_units(structure(list(structure(1L, class="units", units=units(x[[1]]))),
                       class=c("mixed_units", "list"))),
  drop_units(structure(list(structure(1+2i, class="units", units=units(x[[1]]))),
                       class=c("mixed_units", "list"))))) {
  cases[[paste0("drop/", paste(deparse(expr), collapse = " "))]] <-
    list(expr = expr, packages = character())
}
for (expr in alist(drop_units(q), drop_units(q[1]), drop_units(q[FALSE]),
  {z <- q; names(z) <- c("", NA_character_); drop_units(z)})) {
  cases[[paste0("drop/quantities/", paste(deparse(expr), collapse = " "))]] <- list(
    expr = substitute({q <- errors::set_errors(h, .1); EXPR}, list(EXPR = expr)),
    packages = c("quantities", "errors"))
}

for (expr in alist(
  mixed_units(set_units(c(a=1,b=NA_real_),m)),
  mixed_units(set_units(numeric(),m)), mixed_units(set_units(1,m)),
  mixed_units(set_units(c(NA_real_,NaN,Inf,-Inf),m)),
  mixed_units(set_units(1:10,m/s)), mixed_units(set_units(1:10,"100 m",mode="standard")),
  mixed_units(set_units(matrix(1:4,2),m)),
  {z<-set_units(1:10,m); attr(z,"note")<-"extra"; mixed_units(z)},
  {z<-set_units(1:10,m); names(z)<-rep(c("",NA_character_),5); mixed_units(z)},
  {z<-set_units(1:10,m); attr(z,"units")<-structure(list(numerator=c("s","m"),denominator=character()),class="symbolic_units"); mixed_units(z)},
  mixed_units(set_units(1:10,1)), mixed_units(set_units(1:10,degC)),
  mixed_units(structure(1:5,class="units",units=units(x[[1]]))),
  mixed_units(structure(c(TRUE,FALSE),class="units",units=units(x[[1]]))),
  mixed_units(structure(1+2i,class="units",units=units(x[[1]]))))) {
  cases[[paste0("from-units/",paste(deparse(expr),collapse=" "))]] <-
    list(expr=expr,packages=character())
}
add("from-units/quantities", mixed_units(errors::set_errors(set_units(c(a=1,b=2),m),.1)),
    c("quantities","errors"))

condition_record <- function(c) list(class = class(c), message = conditionMessage(c))
# errors uses environments as identity tokens (sometimes with a finalizer flag). Preserve which elements
# share an ID, but compare traversal-order IDs across independent R sessions.
# Raw objects, including the original environments, remain in the RDS report.
comparison_record <- function(record) {
  ids <- list()
  walk <- function(x) {
    at <- attributes(x)
    if (inherits(x, "errors") && is.environment(at$id) &&
        identical(parent.env(at$id), emptyenv()) &&
        all(ls(at$id, all.names = TRUE) %in% "finalizer")) {
      found <- which(vapply(ids, identical, TRUE, y = at$id))
      if (!length(found)) {
        ids[[length(ids) + 1L]] <<- at$id
        found <- length(ids)
      }
      at$id <- structure(list(token = as.integer(found), bindings = as.list(at$id)),
                         class = "benchmark_errors_id")
    }
    attributes(x) <- NULL
    if (is.list(x)) x <- lapply(x, walk)
    attributes(x) <- lapply(at, walk)
    x
  }
  walk(record)
}
capture_case <- function(case, env) {
  missing <- case$packages[!vapply(case$packages, requireNamespace, TRUE, quietly = TRUE)]
  if (length(missing)) return(list(status = "skip", missing = missing))
  # Loading quantities registers methods that can affect the case being checked.
  warnings <- messages <- list()
  error <- NULL
  value <- tryCatch(withCallingHandlers(eval(case$expr, env),
    warning = function(w) {warnings[[length(warnings) + 1L]] <<- condition_record(w); invokeRestart("muffleWarning")},
    message = function(m) {messages[[length(messages) + 1L]] <<- condition_record(m); invokeRestart("muffleMessage")}),
    error = function(e) {error <<- condition_record(e); NULL})
  list(status = if (is.null(error)) "value" else "error", value = value,
       warnings = warnings, messages = messages, error = error)
}
results <- lapply(cases, function(case) capture_case(case, fixtures()))
# Baseline persistence is checked in the candidate process, not just by round-trip.
saved_fixture <- list(x = fixtures()$x, h = fixtures()$h)
if (length(args) == 3L) saved_fixture <- readRDS(args[3])$saved_fixture
persist <- list2env(saved_fixture, parent = globalenv())
for (expr in alist(x[1], x[[1]], x * 2, as.numeric(x), units(x), as_units(h))) {
  name <- paste0("persistence/", paste(deparse(expr), collapse = " "))
  results[[name]] <- capture_case(list(expr = expr, packages = character()), persist)
}
dependency_names <- c("units", "quantities", "errors", "dplyr", "bench", "lobstr")
dependencies <- lapply(setNames(dependency_names, dependency_names), function(p) {
  path <- find.package(p, quiet = TRUE)
  if (!length(path)) return(NULL)
  list(version = as.character(packageVersion(p)), path = path)
})
report <- list(schema = 1L, cases = cases, results = results, saved_fixture = saved_fixture,
               library = find.package("units"), dependencies = dependencies, session = sessionInfo())
saveRDS(report, args[2])
statuses <- vapply(results, `[[`, "", "status")
print(table(statuses))
if (any(statuses == "skip"))
  cat("Incomplete optional coverage:", paste(names(results)[statuses == "skip"], collapse = ", "), "\n")
if (length(args) == 3L) {
  baseline <- readRDS(args[3])
  if (!identical(baseline$schema, report$schema) || !identical(baseline$cases, cases) ||
      !identical(names(baseline$results), names(results)))
    stop("runner cases differ; regenerate baseline with this runner")
  failed <- FALSE
  for (name in names(results)) {
    before <- baseline$results[[name]]
    after <- results[[name]]
    if (!identical(comparison_record(before), comparison_record(after))) {
      failed <- TRUE
      cat("\nDIFFERENCE:", name, "\n")
      cat(paste(capture.output(str(before)), collapse = "\n"), "\n ->\n")
      cat(paste(capture.output(str(after)), collapse = "\n"), "\n")
    }
  }
  if (failed) quit(status = 1L)
  cat("All captured results match (including diagnostics and attributes; errors IDs compared by sharing).\n")
}
if (require_optional && any(statuses == "skip")) quit(status = 2L)
