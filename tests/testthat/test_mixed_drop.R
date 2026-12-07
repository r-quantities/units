test_that("dropping mixed units preserves values, names and inputs", {
  x <- mixed_units(rep(c(NA_real_, NaN, Inf, -Inf, 1), 20), rep(c("m", "s"), 50))
  names(x) <- rep(c("", NA_character_, "a", "a"), 25)
  saved <- serialize(x, NULL)
  expect_identical(drop_units(x), sapply(x, drop_units))
  expect_identical(serialize(x, NULL), saved)
  expect_identical(names(drop_units(x)), names(x))
  expect_identical(drop_units(x[FALSE]), sapply(x[FALSE], drop_units))
  expect_identical(drop_units(unname(x[FALSE])), list())
})

test_that("dropping mixed units preserves simplification of irregular elements", {
  x <- mixed_units(rep(1, 100), "m")
  for (v in list(set_units(c(inner = 1), m), set_units(1:2, m), set_units(numeric(), m),
                 structure(x[[1]], note = "extra"))) {
    z <- x; z[100] <- list(v)
    expect_identical(drop_units(z), sapply(z, drop_units))
  }
  x[100] <- list(NULL)
  expect_error(drop_units(x), "no applicable method")
})

test_that("dropping mixed units is independent of unit frequency and ordering", {
  su <- units:::.symbolic_units
  # 20 distinct units: above the 16-element cutoff, so all three cases reach the
  # grouping decision (all distinct: rejected; 2 per group and skewed: grouped)
  elements <- lapply(seq_len(20), function(i) units:::.as.units(as.double(i), su(paste0("u", i))))
  for (values in list(elements, rep(elements, 2), c(elements, rep(elements[1], 30)))) {
    x <- units:::.as.mixed_units(values)
    expect_identical(drop_units(x), sapply(x, drop_units))
    expect_identical(drop_units(rev(x)), sapply(rev(x), drop_units))
  }
})

test_that("dropping mixed units works across vector lengths", {
  for (n in c(0L, 1L, 10L, 15L, 16L, 32L)) {
    x <- mixed_units(seq_len(n), rep_len(c("m", "s"), n))
    expect_identical(drop_units(x), sapply(x, drop_units))
  }
})
