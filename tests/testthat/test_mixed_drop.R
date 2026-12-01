test_that("grouped drop_units preserves scalar values, names and inputs", {
  x <- mixed_units(rep(c(NA_real_, NaN, Inf, -Inf, 1), 20), rep(c("m", "s"), 50))
  names(x) <- rep(c("", NA_character_, "a", "a"), 25)
  saved <- serialize(x, NULL)
  expect_identical(drop_units(x), sapply(x, drop_units))
  expect_false(is.null(units:::.mixed_drop_units_grouped(x)))
  expect_identical(serialize(x, NULL), saved)
  expect_identical(names(drop_units(x)), names(x))
  expect_identical(drop_units(x[FALSE]), sapply(x[FALSE], drop_units))
  expect_identical(drop_units(unname(x[FALSE])), list())
})

test_that("drop_units delegates to the ordinary registered method", {
  ns <- asNamespace("units")
  original <- getS3method("drop_units", "units")
  on.exit(registerS3method("drop_units", "units", original, envir=ns))
  calls <- integer()
  method <- function(x) {
    calls <<- c(calls, length(x))
    original(x) * if (identical(units(x), units(as_units("m")))) 2 else 3
  }
  testthat::local_mocked_bindings(drop_units.units=method, .package="units")
  registerS3method("drop_units", "units", method, envir=ns)
  x <- mixed_units(rep(1,100),rep(c("m","s"),50))
  expect_identical(drop_units(x), rep(c(2,3),50))
  expect_identical(calls,c(50L,50L))
})

test_that("unsupported drop_units results retain scalar simplification", {
  ns <- asNamespace("units")
  original <- getS3method("drop_units", "units")
  on.exit(registerS3method("drop_units", "units", original, envir=ns))
  x <- mixed_units(rep(1,100),"m")
  method <- function(x) rep(42L,length(x))
  testthat::local_mocked_bindings(drop_units.units=method, .package="units")
  registerS3method("drop_units", "units", method, envir=ns)
  expect_null(units:::.mixed_drop_units_grouped(x))
  expect_identical(drop_units(x),sapply(x,drop_units))
  expect_type(drop_units(x),"integer")
})

test_that("drop_units diagnostics replay in element order", {
  ns <- asNamespace("units")
  original <- getS3method("drop_units", "units")
  on.exit(registerS3method("drop_units", "units", original, envir=ns))
  x <- mixed_units(rep(1,100),rep(c("m","s"),50))
  method <- function(x) {warning("drop warning"); message("drop message"); original(x)}
  testthat::local_mocked_bindings(drop_units.units=method,.package="units")
  registerS3method("drop_units","units",method,envir=ns)
  capture <- function(f) {
    diagnostics <- character()
    result <- withCallingHandlers(f(),
      warning=function(w) {diagnostics <<- c(diagnostics,conditionMessage(w)); invokeRestart("muffleWarning")},
      message=function(m) {diagnostics <<- c(diagnostics,conditionMessage(m)); invokeRestart("muffleMessage")})
    list(result=result,diagnostics=diagnostics)
  }
  expect_identical(capture(function() drop_units(x)),capture(function() sapply(x,drop_units)))
})

test_that("drop_units fallback retains rich or nonscalar elements", {
  x <- mixed_units(rep(1,100),"m")
  for (v in list(set_units(c(inner=1),m),set_units(1:2,m),set_units(numeric(),m),
                 structure(x[[1]],note="extra"),NULL)) {
    z <- x; z[1] <- list(v)
    expect_null(units:::.mixed_drop_units_grouped(z))
  }
  skip_if_not_installed("quantities")
  requireNamespace("quantities")
  q <- errors::set_errors(x,.1)
  expect_null(units:::.mixed_drop_units_grouped(q))
  expect_identical(drop_units(q),sapply(q,drop_units))
})

test_that("a bounded diversity probe changes eligibility without changing results", {
  su <- units:::.symbolic_units
  elements <- lapply(seq_len(300),function(i) units:::.as.units(i,su(paste0("u",i))))
  x <- units:::.as.mixed_units(c(elements,rep(elements[1],700)))
  expect_null(units:::.mixed_drop_units_grouped(x))
  expect_identical(drop_units(x),sapply(x,drop_units))
  for(n in c(1L,10L,16L,32L)) {
    z <- mixed_units(seq_len(n),rep_len(c("m","s"),n))
    expect_identical(drop_units(z),sapply(z,drop_units))
  }
})
