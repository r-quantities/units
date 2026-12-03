test_that("scoped namespace replacements restore bindings on return and error", {
  ns <- asNamespace("units")
  original <- get(".mixed_drop_units_grouped", ns)
  locked <- bindingIsLocked(".mixed_drop_units_grouped", ns)
  with_units_bindings(.mixed_drop_units_grouped = function(x) 42, .expr = {
    expect_identical(units:::.mixed_drop_units_grouped(NULL), 42)
    with_units_bindings(.mixed_drop_units_grouped = function(x) 43, .expr = {
      expect_identical(units:::.mixed_drop_units_grouped(NULL), 43)
    })
    expect_identical(units:::.mixed_drop_units_grouped(NULL), 42)
  })
  expect_identical(get(".mixed_drop_units_grouped", ns), original)
  expect_identical(bindingIsLocked(".mixed_drop_units_grouped", ns), locked)
  expect_error(with_units_bindings(.mixed_drop_units_grouped = function(x) 42,
    .expr = stop("replacement test error")), "replacement test error")
  expect_identical(get(".mixed_drop_units_grouped", ns), original)
  expect_identical(bindingIsLocked(".mixed_drop_units_grouped", ns), locked)
})
