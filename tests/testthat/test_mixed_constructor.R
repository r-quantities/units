legacy_from_units <- function(x)
  mixed_units(unclass(x),rep(as.character(units(x)),length(x)))

test_that("homogeneous construction retains normalization, names and inputs", {
  for(label in c("m","m/s","m*m","1","100 m","degC")) {
    x <- set_units(c(1,NA_real_,NaN,Inf,-Inf),label,mode="standard")
    names(x) <- c("",NA,"a","a","b")
    saved <- serialize(x,NULL)
    expect_identical(mixed_units(x),legacy_from_units(x))
    expect_identical(serialize(x,NULL),saved)

  }
  x <- set_units(1:10,m)
  attr(x,"units") <- units:::.symbolic_units(c("s","m","m"))
  expect_identical(mixed_units(x),legacy_from_units(x))
})

test_that("constructor retains scalar mutation independence", {
  x <- set_units(c(a=1,b=2),m)
  out <- mixed_units(x)
  saved <- serialize(list(x,out[[2]]),NULL)
  units(out[[1]]) <- "cm"
  expect_identical(serialize(list(x,out[[2]]),NULL),saved)
})

test_that("constructor fallback preserves irregular shapes and rich elements", {
  x <- set_units(1:10,m)
  for(z in list(set_units(numeric(),m),set_units(matrix(1:4,2),m),
                structure(x,note="extra"),structure(1L,class="units",units=units(x)))) {

    expect_identical(mixed_units(z),legacy_from_units(z))
  }
  expect_error(mixed_units(x,"cm"),"missing\\(values\\)")
  skip_if_not_installed("quantities")
  requireNamespace("quantities")
  q <- errors::set_errors(x,.1)

  # The public quantities constructor may have its own registered method.
  expect_identical(names(mixed_units(q)),names(x))
})

test_that("construction delegates ordinary numeric policy and replays diagnostics", {
  x <- set_units(rep(1,100),m)
  ns <- asNamespace("units")
  original <- getS3method("set_units","numeric")
  on.exit(registerS3method("set_units","numeric",original,envir=ns))
  calls <- integer()
  warn <- FALSE
  method <- function(x,value,...,mode) {
    calls <<- c(calls,length(x))
    if(warn) warning("constructor warning")
    out <- original(x,value,...,mode=mode)
    units:::.as.units(as.numeric(out)*2,units(out))
  }
  testthat::local_mocked_bindings(set_units.numeric=method,.package="units")
  registerS3method("set_units","numeric",method,envir=ns)
  expect_identical(mixed_units(x),legacy_from_units(x))
  expect_identical(calls,c(100L,100L))
  warn <- TRUE
  expect_warning(mixed_units(x),"constructor warning")
})

test_that("ordinary-units construction retains public numeric constructor delegation", {
  ns <- asNamespace("units")
  original <- getS3method("mixed_units","numeric")
  on.exit(registerS3method("mixed_units","numeric",original,envir=ns))
  calls <- 0L
  method <- function(x,values,...) {calls <<- calls+1L; original(x,values,...)}
  testthat::local_mocked_bindings(mixed_units.numeric=method,.package="units")
  registerS3method("mixed_units","numeric",method,envir=ns)
  mixed_units(set_units(1:10,m))
  expect_identical(calls,1L)
})
