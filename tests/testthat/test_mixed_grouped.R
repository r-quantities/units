elementwise_mixed <- function(a, b, op) {
  out <- mapply(function(x, y) do.call(op, list(x, y)), a, b,
                SIMPLIFY = op %in% c("==", "!="))
  if (is.list(out)) units:::.as.mixed_units(out) else out
}

test_that("native preparation preserves structural distinctions without pointer identity", {
  su <- units:::.symbolic_units
  units <- list(su(character()), su("1"), su(c("m", "s")), su("m*s"),
                su("m", c("s", "kg")), su("m", c("kg", "s")))
  scalars <- lapply(units, function(u) units:::.as.units(1, u))
  copy <- unserialize(serialize(scalars[[3]], NULL))
  prepared <- units:::mixed_prepare(c(scalars, list(copy)))
  expect_identical(prepared$id, c(1:6, 3L))
  expect_identical(prepared$first, 1:6)
  expect_identical(prepared$units, units)
  expect_identical(prepared$values, rep(1, 7))
  expect_identical(typeof(mixed_units(1, "m")), "list")
})

test_that("native preparation rejects data requiring element-wise dispatch", {
  ordinary <- set_units(1, m)
  decorated <- ordinary
  attr(decorated, "note") <- "keep me"
  subclass <- ordinary
  class(subclass) <- c("special_units", "units")
  unit_metadata <- ordinary
  attr(attr(unit_metadata, "units"), "note") <- "extra unit metadata"
  class_metadata <- ordinary
  attr(attr(class_metadata, "class"), "note") <- "extra class metadata"
  field_metadata <- ordinary
  attr(attr(attr(field_metadata, "units"), "names"), "note") <- "extra field metadata"
  for (x in list(NULL, 1, units:::.as.units(1L, units(ordinary)), set_units(c(a = 1), m),
                 set_units(1:2, m), decorated, subclass, unit_metadata, class_metadata, field_metadata))
    expect_null(units:::mixed_prepare(list(x)))
})

test_that("batched arithmetic matches scalar dispatch and recycling", {
  set.seed(42)
  labels <- rep(c("m", "s", "kg", "L"), 25)
  x <- mixed_units(runif(100), labels)
  y <- mixed_units(runif(100), rep(c("cm", "min", "g", "mL"), 25))
  z <- mixed_units(runif(100), sample(labels))
  for (op in c("+", "-", "*", "/", "==", "!="))
    expect_identical(do.call(op, list(x, y)), elementwise_mixed(x, y, op))
  for (op in c("*", "/")) {
    for (b in list(z, 2, 2L, c(2, 3), NA)) {
      expect_identical(do.call(op, list(x, b)), elementwise_mixed(x, b, op))
      expect_identical(do.call(op, list(b, x)), elementwise_mixed(b, x, op))
    }
  }
  names(x) <- paste0("x", seq_along(x))
  expect_identical(x * c(a = 2, b = 3), elementwise_mixed(x, c(a = 2, b = 3), "*"))
  expect_identical(x[1] * 1:3, elementwise_mixed(x[1], 1:3, "*"))
  missing <- mixed_units(c(NA_real_, NaN, Inf, 1, -Inf), "m")
  for (op in c("+", "-", "*", "/", "==", "!="))
    expect_identical(do.call(op, list(missing, missing)), elementwise_mixed(missing, missing, op))
})

test_that("fallback retains mixed contents and diagnostics", {
  x <- mixed_units(1:4, c("m", "s", "m", "s"))
  unknown <- x[c(1, NA, 3)]
  expect_identical(unknown * 2, elementwise_mixed(unknown, 2, "*"))
  expect_identical(x * matrix(1:4), elementwise_mixed(x, matrix(1:4), "*"))
  integer <- units:::.as.mixed_units(list(units:::.as.units(.Machine$integer.max, units(x[[1]]))))
  expect_identical(integer * 2L, elementwise_mixed(integer, 2L, "*"))
  expect_warning(x[1:3] * c(2, 3), "longer argument")
  expect_error(x + 1, 'both operands')
  expect_error(x * TRUE, "non-NA logical not supported")
  expect_error(x + rev(x), "non-convertible|cannot convert")
  expect_identical(x[FALSE] * 2, elementwise_mixed(x[FALSE], 2, "*"))
  expect_null(units:::.mixed_ops_grouped(x[1], 2, "*"))
  distinct <- mixed_units(1:4, c("m", "s", "kg", "L"))
  expect_null(units:::.mixed_ops_grouped(distinct, 2, "*"))
})

test_that("grouped arithmetic delegates to the registered units method", {
  calls <- integer()
  override <- function(expr, warn = FALSE) {
    ns <- asNamespace("units")
    original <- getS3method("Ops", "units")
    on.exit(registerS3method("Ops", "units", original, envir = ns))
    method <- function(e1, e2) {
      calls <<- c(calls, length(e1))
      if (warn) warning("unit warning")
      units:::.as.units(rep(42, length(e1)), units(e1))
    }
    testthat::local_mocked_bindings(Ops.units = method, .package = "units")
    registerS3method("Ops", "units", method, envir = ns)
    force(expr)
  }
  x <- mixed_units(1:100, rep(c("m", "s"), 50))
  # The override deliberately accepts a bare operand for +. No copied guard
  # in the mixed method should prevent the ordinary method's policy from applying.
  out <- override(x + 1)
  expect_identical(calls, c(50L, 50L))
  expect_identical(as.numeric(out), rep(42, 100))
  diagnostics <- character()
  withCallingHandlers(override(x[1:4] * 2, warn = TRUE), warning = function(w) {
    diagnostics <<- c(diagnostics, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  expect_identical(diagnostics, rep("unit warning", 4))
})

test_that("arithmetic reconstruction does not apply extra drop policy", {
  x <- mixed_units(rep(1, 20), "m")
  ns <- asNamespace("units")
  original <- getS3method("drop_units", "units")
  on.exit(registerS3method("drop_units", "units", original, envir = ns))
  calls <- 0L
  method <- function(x) {
    calls <<- calls + 1L
    original(x) + 100
  }
  testthat::local_mocked_bindings(drop_units.units = method, .package = "units")
  registerS3method("drop_units", "units", method, envir = ns)
  expected <- elementwise_mixed(x, x, "+")
  expect_identical(units:::.mixed_ops_grouped(x, x, "+"), expected)
  expect_identical(x + x, expected)
  expect_identical(as.numeric(expected), rep(2, 20))
  expect_identical(calls, 0L)
})

test_that("quantities arithmetic remains element-wise with its errors intact", {
  skip_if_not_installed("quantities")
  requireNamespace("quantities")
  x <- errors::set_errors(mixed_units(c(1, 100), c("m", "cm")), 0.1)
  expect_null(units:::mixed_prepare(unclass(x)))
  for (op in c("+", "-", "*", "/")) {
    actual <- do.call(op, list(x, x))
    expected <- elementwise_mixed(x, x, op)
    expect_identical(errors::errors(actual), errors::errors(expected))
    expect_identical(as.numeric(actual), as.numeric(expected))
    expect_identical(units(actual), units(expected))
  }
})
