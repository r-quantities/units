test_that("grouped conversion preserves the original constructor and ordering", {
  x <- mixed_units(rep(c(1, 100), 50), rep(c("m", "cm"), 50))
  names(x) <- paste0("row", seq_along(x))
  for (target in list("cm", rep(c("cm", "m"), 50), "meter", "100 m")) {
    expect_identical(set_units(x, target), units:::.mixed_set_units_legacy(x, target))
    expect_false(is.null(units:::.mixed_set_units_grouped(x, target)))
  }
  expect_null(names(set_units(x, "cm"))) # Existing data-frame method drops names.
  for (pair in list(c("degC", "K"), c("m/s", "km/h"), c("m^2", "cm*cm"), c("1", ""))) {
    a <- mixed_units(c(0, NA_real_, NaN, Inf, -Inf), pair[1])
    expect_identical(set_units(a, pair[2]), units:::.mixed_set_units_legacy(a, pair[2]))
  }
})

test_that("conversion falls back for unsupported shapes and metadata", {
  x <- mixed_units(1:4, "m")
  decorated <- x
  attr(decorated[[1]], "note") <- "preserve legacy handling"
  named <- x
  names(named) <- c("a", NA, "c", "d")
  for (a in list(x[FALSE], x[c(1, NA)], decorated, named))
    expect_null(units:::.mixed_set_units_grouped(a, "cm"))
  for (v in list(character(), rep("cm", 8), rep("cm", 3), matrix("cm"),
                 structure("cm", class = "AsIs")))
    expect_null(units:::.mixed_set_units_grouped(x, v))
  expect_error(set_units(named, "cm"), "row names contain missing values")
  expect_error(set_units(x, rep("cm", 3)), "differing number of rows")
  expect_error(set_units(x, "s"), "cannot convert")
})

test_that("conversion retains ordinary numeric and units method policy", {
  ns <- asNamespace("units")
  original <- getS3method("set_units", "numeric")
  on.exit(registerS3method("set_units", "numeric", original, envir = ns))
  calls <- integer()
  method <- function(x, value, ..., mode) {
    calls <<- c(calls, length(x))
    out <- original(x, value, ..., mode = mode)
    units:::.as.units(as.numeric(out) * 2, units(out))
  }
  testthat::local_mocked_bindings(set_units.numeric = method, .package = "units")
  registerS3method("set_units", "numeric", method, envir = ns)
  # Build outside the overridden constructor so this test isolates conversion.
  x <- units:::.as.mixed_units(rep(list(units:::.as.units(1, units(as_units("m")))), 20))
  expected <- units:::.mixed_set_units_legacy(x, "cm")
  expected_calls <- calls
  calls <- integer()
  expect_identical(set_units(x, "cm"), expected)
  expect_identical(calls, expected_calls)
  expect_identical(as.numeric(expected), rep(400, 20))
})

test_that("conversion delegates to the public mixed numeric constructor", {
  x <- mixed_units(rep(1, 20), "m")
  ns <- asNamespace("units")
  original <- getS3method("mixed_units", "numeric")
  on.exit(registerS3method("mixed_units", "numeric", original, envir = ns))
  method <- function(x, values, ...) original(x * 2, values, ...)
  testthat::local_mocked_bindings(mixed_units.numeric = method, .package = "units")
  registerS3method("mixed_units", "numeric", method, envir = ns)
  expected <- units:::.mixed_set_units_legacy(x, "cm")
  expect_identical(units:::.mixed_set_units_grouped(x, "cm"), expected)
  expect_identical(set_units(x, "cm"), expected)
  expect_identical(as.numeric(expected), rep(200, 20))
})

test_that("conversion diagnostics replay through the original method", {
  ns <- asNamespace("units")
  original <- getS3method("set_units", "units")
  on.exit(registerS3method("set_units", "units", original, envir = ns))
  method <- function(x, value, ..., mode) {
    warning("conversion warning")
    original(x, value, ..., mode = mode)
  }
  testthat::local_mocked_bindings(set_units.units = method, .package = "units")
  registerS3method("set_units", "units", method, envir = ns)
  x <- mixed_units(rep(1, 20), "m")
  expect_warning(set_units(x, "cm"), "conversion warning")
})

test_that("quantities conversion retains legacy errors behavior", {
  skip_if_not_installed("quantities")
  requireNamespace("quantities")
  q <- errors::set_errors(mixed_units(c(1, 100), c("m", "cm")), .1)
  expect_null(units:::.mixed_set_units_grouped(q, "cm"))
  expect_identical(set_units(q, "cm"), units:::.mixed_set_units_legacy(q, "cm"))
})

test_that("conversion retains legacy source-key equivalence and collision fallback", {
  su <- units:::.symbolic_units
  x <- units:::.as.mixed_units(list(
    units:::.as.units(1, su(c("m", "s"))),
    units:::.as.units(2, su("m*s"))))
  expect_identical(set_units(x, "cm*s"), units:::.mixed_set_units_legacy(x, "cm*s"))
  expect_false(is.null(units:::.mixed_set_units_grouped(x, "cm*s")))
  collision <- units:::.as.mixed_units(list(
    units:::.as.units(1, su("a.b")), units:::.as.units(2, su("a"))))
  expect_null(units:::.mixed_set_units_grouped(collision, c("c", "b.c")))
})

test_that("ordinary conversion policy can accept a different target dimension", {
  ns <- asNamespace("units")
  original <- getS3method("set_units", "units")
  on.exit(registerS3method("set_units", "units", original, envir = ns))
  method <- function(x, value, ..., mode)
    units:::.as.units(rep(42, length(x)), units(x))
  testthat::local_mocked_bindings(set_units.units = method, .package = "units")
  registerS3method("set_units", "units", method, envir = ns)
  x <- mixed_units(rep(1, 20), "m")
  expect_identical(set_units(x, "s"), units:::.mixed_set_units_legacy(x, "s"))
  expect_identical(as.numeric(set_units(x, "s")), rep(42, 20))
})
