converted_elements <- function(x, target) {
  target <- rep_len(target, length(x))
  out <- lapply(seq_along(x), function(i)
    mixed_units(set_units(x[[i]], target[i], mode = "standard"))[[1]])
  units:::.as.mixed_units(out)
}

test_that("mixed conversion preserves values, normalization and ordering", {
  x <- mixed_units(rep(c(1, 100), 50), rep(c("m", "cm"), 50))
  names(x) <- paste0("row", seq_along(x))
  for (target in list("cm", rep(c("cm", "m"), 50), "meter", "100 m"))
    expect_identical(set_units(x, target), converted_elements(x, target))
  expect_null(names(set_units(x, "cm")))
  for (pair in list(c("degC", "K"), c("m/s", "km/h"), c("m^2", "cm*cm"), c("1", ""))) {
    x <- mixed_units(c(0, NA_real_, NaN, Inf, -Inf), pair[1])
    expect_identical(set_units(x, pair[2]), converted_elements(x, pair[2]))
  }
})

test_that("mixed conversion preserves irregular input behavior and diagnostics", {
  x <- mixed_units(1:4, "m")
  decorated <- x
  attr(decorated[[1]], "note") <- "ordinary conversion handling"
  expect_identical(set_units(decorated, "cm"), converted_elements(decorated, "cm"))
  expect_identical(set_units(x, matrix("cm")), converted_elements(x, "cm"))
  expect_error(set_units(x, structure("cm", class = "AsIs")), "no applicable method")
  expect_error(set_units(x, rep("cm", 8)), "differing number of rows")
  named <- x
  names(named) <- c("a", NA, "c", "d")
  expect_error(set_units(named, "cm"), "row names contain missing values")
  expect_error(set_units(x, character()))
  expect_error(set_units(x, rep("cm", 3)), "differing number of rows")
  expect_error(set_units(x, "s"), "cannot convert")
})

test_that("mixed conversion respects ordinary numeric assignment", {
  x <- mixed_units(rep(1, 20), "m")
  expected <- mixed_units(rep(400, 20), "cm")
  ns <- asNamespace("units")
  original <- getS3method("set_units", "numeric")
  on.exit(registerS3method("set_units", "numeric", original, envir = ns))
  method <- function(x, value, ..., mode) {
    out <- original(x, value, ..., mode = mode)
    units:::.as.units(as.numeric(out) * 2, units(out))
  }
  with_units_bindings(set_units.numeric = method, .expr = {
    registerS3method("set_units", "numeric", method, envir = ns)
    expect_identical(set_units(x, "cm"), expected)
  })
})

test_that("mixed conversion respects the public mixed numeric constructor", {
  x <- mixed_units(rep(1, 20), "m")
  expected <- mixed_units(rep(200, 20), "cm")
  ns <- asNamespace("units")
  original <- getS3method("mixed_units", "numeric")
  on.exit(registerS3method("mixed_units", "numeric", original, envir = ns))
  method <- function(x, values, ...) original(x * 2, values, ...)
  with_units_bindings(mixed_units.numeric = method, .expr = {
    registerS3method("mixed_units", "numeric", method, envir = ns)
    expect_identical(set_units(x, "cm"), expected)
  })
})

test_that("mixed conversion preserves ordinary method warnings", {
  x <- mixed_units(rep(1, 20), "m")
  ns <- asNamespace("units")
  original <- getS3method("set_units", "units")
  on.exit(registerS3method("set_units", "units", original, envir = ns))
  method <- function(x, value, ..., mode) {
    warning("conversion warning")
    original(x, value, ..., mode = mode)
  }
  with_units_bindings(set_units.units = method, .expr = {
    registerS3method("set_units", "units", method, envir = ns)
    expect_warning(set_units(x, "cm"), "conversion warning")
  })
})

test_that("mixed conversion handles equivalent symbolic source expressions", {
  su <- units:::.symbolic_units
  x <- units:::.as.mixed_units(list(
    units:::.as.units(1, su(c("m", "s"))), units:::.as.units(2, su("m*s"))))
  expect_identical(set_units(x, "cm*s"), mixed_units(c(100, 200), "cm*s"))
})

test_that("mixed conversion respects ordinary acceptance of a different dimension", {
  x <- mixed_units(rep(1, 20), "m")
  expected <- mixed_units(rep(42, 20), "m")
  ns <- asNamespace("units")
  original <- getS3method("set_units", "units")
  on.exit(registerS3method("set_units", "units", original, envir = ns))
  method <- function(x, value, ..., mode)
    units:::.as.units(rep(42, length(x)), units(x))
  with_units_bindings(set_units.units = method, .expr = {
    registerS3method("set_units", "units", method, envir = ns)
    expect_identical(set_units(x, "s"), expected)
  })
})
