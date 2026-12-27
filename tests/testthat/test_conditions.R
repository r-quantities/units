# The class of the condition, and that there is a more general one
expect_unit_error <- function(object, type = NULL) {
  class <- c(if (!is.null(type)) paste0("units_error_", type), "units_error")
  e <- expect_error(object, class = "units_error")
  expect_identical(class(e), c(class, "error", "condition"))
}

expect_unit_warning <- function(object, type = NULL) {
  class <- c(if (!is.null(type)) paste0("units_warning_", type),
             "units_warning")
  w <- expect_warning(object, class = "units_warning")
  expect_identical(class(w), c(class, "warning", "condition"))
}

m <- set_units(1:2, m)
s <- set_units(1:2, s)
celsius <- set_units(1:2, degC)
mixed <- mixed_units(1:2, c("m", "s"))

test_that("errors reading units have a class", {
  expect_unit_error(as_units("m//s"), "parse")
  expect_unit_error(as_units("m^99999999999"), "parse")
  expect_unit_error(as_units("dBm m"), "parse")
  expect_unit_error(as_units("days since 2020-02-31"), "parse")
  expect_unit_error(as_units("foo"), "unknown_unit")
  expect_unit_error(as_units("m foo"), "unknown_unit")
  expect_unit_error(as_units(NA_character_))
})

test_that("errors of conversion have a class", {
  expect_unit_error(set_units(m, s), "not_convertible")
  expect_unit_error(m + s, "not_convertible")
  expect_unit_error(m == s, "not_convertible")
  expect_unit_error(c(m, s), "not_convertible")
  expect_unit_error(ud_convert(1, "m", "s"), "not_convertible")
  expect_unit_error(ud_convert(1, "s", "Hz"), "not_convertible")
  expect_unit_error(as_difftime(m), "not_convertible")
  expect_unit_error(set_units(mixed, c("s", "m")), "not_convertible")
})

test_that("errors of vctrs have our classes too", {
  skip_if_not_installed("vctrs", "0.3.1")

  for (class in c("units_error_not_convertible", "units_error",
                  "vctrs_error_incompatible_type")) {
    expect_error(vctrs::vec_c(m, s), class = class)
    expect_error(vctrs::vec_cast(m, s), class = class)
  }
})

test_that("errors of operations have a class", {
  expect_unit_error(m + 1, "missing_units")
  expect_unit_error(1 < m, "missing_units")
  expect_unit_error(mixed + 1, "missing_units")

  expect_unit_error(celsius + celsius, "not_meaningful")
  expect_unit_error(sum(celsius), "not_meaningful")
  expect_unit_error(prod(m), "not_meaningful")
  expect_unit_error(exp(m), "not_meaningful")
  expect_unit_error(m^s, "not_meaningful")
  expect_unit_error(m & m, "not_meaningful")
  expect_unit_error(units(m) < units(s), "not_meaningful")
  expect_unit_error(-units(m), "not_meaningful")
  expect_unit_error(sum(mixed), "not_meaningful")
  expect_unit_error(mixed & mixed, "not_meaningful")
})

test_that("errors of definitions have the same class for any cause", {
  expect_unit_error(install_unit("m", "3 s"), "definition")
  expect_unit_error(install_unit("cond_a", "3 foo"), "definition")
  expect_unit_error(install_unit("cond_a", "m//s"), "definition")
  expect_unit_error(install_unit("cond_a", "2 cond_a"), "definition")
  expect_unit_error(install_unit(), "definition")
  expect_unit_error(install_unit(NA_character_), "definition")
  expect_unit_error(install_unit(""), "definition")
  expect_unit_error(load_units_db("does_not_exist"), "definition")
  expect_unit_error(load_units_db("does_not_exist", add = TRUE), "definition")
  expect_unit_error(load_units_db(add = TRUE), "definition")
})

test_that("the rest of the errors have the general class", {
  expect_unit_error(set_units(TRUE, m))
  expect_unit_error(m * TRUE)
  expect_unit_error(set_units(1, 2))
  expect_unit_error(set_units(mixed, character(0)))
  expect_unit_error(set_units(c(mixed, mixed[1]), c("m", "s")))
})

test_that("warnings have a class", {
  expect_unit_warning(sin(m), "units_dropped")
  expect_unit_warning(keep_units(sum, m, unit = foo), "units_dropped")
  expect_unit_warning(20 * as_units("degC"), "difference")
  expect_unit_warning(ud_convert(1:3, c("m", "km"), "m"))
  expect_unit_warning(c(mixed, mixed[1]) == mixed)
  expect_unit_warning(remove_unit("m"))
  expect_unit_warning(units_options(define_bel = TRUE))
})

test_that("conditions keep the message and the call", {
  e <- tryCatch(m + 1, error = identity)
  expect_match(conditionMessage(e), "both operands")
  expect_identical(conditionCall(e)[[1]], quote(Ops.units))
  w <- tryCatch(sin(m), warning = identity)
  expect_match(conditionMessage(w), "sin not meaningful")
  expect_identical(conditionCall(w)[[1]], quote(Math.units))
  # with call. = FALSE, and from C++
  expect_null(conditionCall(tryCatch(sum(celsius), error = identity)))
  e <- tryCatch(as_units("\u00b5foo"), error = identity)
  expect_null(conditionCall(e))
  expect_match(conditionMessage(e), "\u00b5foo", fixed = TRUE)
})
