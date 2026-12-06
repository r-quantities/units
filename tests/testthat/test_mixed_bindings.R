test_that("scoped namespace replacements restore bindings on return and error", {
  ns <- asNamespace("units")
  original <- get("format.units", ns)
  locked <- bindingIsLocked("format.units", ns)
  with_units_bindings(format.units = function(x) 42, .expr = {
    expect_identical(get("format.units", ns)(NULL), 42)
    with_units_bindings(format.units = function(x) 43, .expr = {
      expect_identical(get("format.units", ns)(NULL), 43)
    })
    expect_identical(get("format.units", ns)(NULL), 42)
  })
  expect_identical(get("format.units", ns), original)
  expect_identical(bindingIsLocked("format.units", ns), locked)
  expect_error(with_units_bindings(format.units = function(x) 42,
    .expr = stop("replacement test error")), "replacement test error")
  expect_identical(get("format.units", ns), original)
  expect_identical(bindingIsLocked("format.units", ns), locked)
})
