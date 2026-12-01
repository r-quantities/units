test_that("native scalar reconstruction matches the R constructor", {
  u <- units(set_units(1, m/s))
  values <- list(c(1, NA_real_, NaN, Inf, -Inf), c(1L, NA_integer_),
    c(TRUE, FALSE, NA), c(1+2i, NA_complex_), c(a = 1, b = NA_real_),
    numeric(), integer(), logical(), complex(), setNames(numeric(), character()))
  decorated <- u
  attr(decorated, "note") <- "preserve metadata"
  for (unit in list(u, decorated, NULL)) for (v in values) {
    saved <- serialize(list(v, unit), NULL)
    expect_identical(units:::mixed_reconstruct(v, unit),
                     lapply(v, units:::.as.units, value = unit))
    expect_identical(serialize(list(v, unit), NULL), saved)
  }
})

test_that("reconstructed scalars remain independent under mutation", {
  u <- units(set_units(1, m/s))
  out <- units:::mixed_reconstruct(c(1, 2), u)
  saved <- serialize(list(out[[2]], u), NULL)
  units(out[[1]]) <- "cm/s"
  expect_identical(serialize(list(out[[2]], u), NULL), saved)
  expect_identical(out[[1]], set_units(100, cm/s))
})

test_that("reconstruction rejects attributes that must not be discarded", {
  u <- units(set_units(1, m))
  for (v in list(structure(1, errors = .1, class = "errors"),
                 matrix(1:4, 2), set_units(1, m), "text"))
    expect_error(units:::mixed_reconstruct(v, u), "expected plain|unsupported value")
})

test_that("scalar allocation remains protected during garbage collection", {
  check <- function() {
    u <- units(set_units(1, m/s))
    previous <- gctorture(TRUE)
    on.exit(gctorture(previous))
    identical(units:::mixed_reconstruct(c(1, NA, NaN), u),
              lapply(c(1, NA, NaN), units:::.as.units, value = u))
  }
  expect_true(check())
})

test_that("grouped arithmetic uses native reconstruction once per unit pair", {
  original <- units:::mixed_reconstruct
  calls <- 0L
  testthat::local_mocked_bindings(mixed_reconstruct = function(values, unit) {
    calls <<- calls + 1L
    original(values, unit)
  }, .package = "units")
  x <- mixed_units(1:100, rep(c("m", "s"), 50))
  calls <- 0L # Construction now shares the native allocator; isolate arithmetic.
  expect_identical(x * 2, units:::.as.mixed_units(
    mapply(function(a, b) a * b, x, 2, SIMPLIFY = FALSE)))
  expect_identical(calls, 2L)
})
