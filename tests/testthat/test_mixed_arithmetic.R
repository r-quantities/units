elementwise_mixed <- function(a, b, op) {
  out <- mapply(function(x, y) do.call(op, list(x, y)), a, b,
                SIMPLIFY = op %in% c("==", "!="))
  if (is.list(out)) units:::.as.mixed_units(out) else out
}

test_that("mixed arithmetic handles structurally varied and serialized units", {
  su <- units:::.symbolic_units
  metadata <- list(su(character()), su("1"), su(c("m", "s")), su("m*s"),
                   su("m", c("s", "kg")), su("m", c("kg", "s")))
  elements <- lapply(metadata, function(u) units:::.as.units(1, u))
  x <- units:::.as.mixed_units(rep(c(elements, unserialize(serialize(elements, NULL))), 2))
  expect_identical(x * 2, elementwise_mixed(x, 2, "*"))
  expect_identical(typeof(x), "list")
  expect_false(is.numeric(x))
})

test_that("arithmetic retains ordinary behavior for rich and irregular elements", {
  ordinary <- set_units(1, m)
  decorated <- structure(ordinary, note = "keep me")
  subclass <- structure(ordinary, class = c("special_units", "units"))
  unit_metadata <- ordinary
  attr(attr(unit_metadata, "units"), "note") <- "extra unit metadata"
  class_metadata <- ordinary
  attr(attr(class_metadata, "class"), "note") <- "extra class metadata"
  field_metadata <- ordinary
  attr(attr(attr(field_metadata, "units"), "names"), "note") <- "extra field metadata"
  observe <- function(expr) {
    diagnostics <- character()
    value <- tryCatch(withCallingHandlers(force(expr),
      warning = function(w) {diagnostics <<- c(diagnostics, conditionMessage(w)); invokeRestart("muffleWarning")},
      message = function(m) {diagnostics <<- c(diagnostics, conditionMessage(m)); invokeRestart("muffleMessage")}),
      error = function(e) list(error_class = class(e), message = conditionMessage(e)))
    list(value = value, diagnostics = diagnostics)
  }
  for (element in list(NULL, 1, units:::.as.units(1L, units(ordinary)),
       set_units(c(a = 1), m), set_units(1:2, m), decorated, subclass,
       unit_metadata, class_metadata, field_metadata)) {
    x <- mixed_units(rep(1, 20), "m")
    x[20] <- list(element)
    saved <- serialize(x, NULL)
    expect_identical(observe(x * 2), observe(elementwise_mixed(x, 2, "*")))
    expect_identical(serialize(x, NULL), saved)
  }
})

test_that("mixed arithmetic matches scalar dispatch and recycling", {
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

test_that("arithmetic preserves mixed contents and diagnostics", {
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
  expect_identical(x[1] * 2, elementwise_mixed(x[1], 2, "*"))
  distinct <- mixed_units(1:4, c("m", "s", "kg", "L"))
  expect_identical(distinct * 2, elementwise_mixed(distinct, 2, "*"))
})

test_that("mixed arithmetic respects the ordinary units method", {
  override <- function(expr, warn = FALSE) {
    ns <- asNamespace("units")
    original <- getS3method("Ops", "units")
    on.exit(registerS3method("Ops", "units", original, envir = ns))
    method <- function(e1, e2) {
      if (warn) warning("unit warning")
      units:::.as.units(rep(42, length(e1)), units(e1))
    }
    with_units_bindings(Ops.units = method, .expr = {
      registerS3method("Ops", "units", method, envir = ns)
      force(expr)
    })
  }
  x <- mixed_units(1:100, rep(c("m", "s"), 50))
  # The override deliberately accepts a bare operand for +. No copied guard
  # in the mixed method should prevent the ordinary method's policy from applying.
  out <- override(x + 1)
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
  method <- function(x) {
    original(x) + 100
  }
  with_units_bindings(drop_units.units = method, .expr = {
    registerS3method("drop_units", "units", method, envir = ns)
    expected <- elementwise_mixed(x, x, "+")
    expect_identical(x + x, expected)
    expect_identical(as.numeric(expected), rep(2, 20))
  })
})
