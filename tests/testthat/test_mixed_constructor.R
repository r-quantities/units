from_numeric <- function(x)
  mixed_units(unclass(x),rep(as.character(units(x)),length(x)))

test_that("homogeneous construction retains normalization, names and inputs", {
  for(label in c("m","m/s","m*m","1","100 m","degC")) {
    x <- set_units(c(1,NA_real_,NaN,Inf,-Inf),label,mode="standard")
    names(x) <- c("",NA,"a","a","b")
    saved <- serialize(x,NULL)
    expect_identical(mixed_units(x),from_numeric(x))
    expect_identical(serialize(x,NULL),saved)

  }
  x <- set_units(1:10,m)
  attr(x,"units") <- units:::.symbolic_units(c("s","m","m"))
  expect_identical(mixed_units(x),from_numeric(x))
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

    expect_identical(mixed_units(z),from_numeric(z))
  }
  expect_error(mixed_units(x,"cm"),"missing\\(values\\)")

})

test_that("construction delegates ordinary numeric policy and replays diagnostics", {
  x <- set_units(rep(1,100),m)
  ns <- asNamespace("units")
  original <- getS3method("set_units","numeric")
  on.exit(registerS3method("set_units","numeric",original,envir=ns))
  warn <- FALSE
  method <- function(x,value,...,mode) {
    if(warn) warning("constructor warning")
    out <- original(x,value,...,mode=mode)
    units:::.as.units(as.numeric(out)*2,units(out))
  }
  with_units_bindings(set_units.numeric=method, .expr = {
    registerS3method("set_units","numeric",method,envir=ns)
    expect_identical(mixed_units(x),from_numeric(x))
    warn <- TRUE
    expect_warning(mixed_units(x),"constructor warning")
  })
})

test_that("ordinary-units construction retains public numeric constructor delegation", {
  ns <- asNamespace("units")
  original <- getS3method("mixed_units","numeric")
  on.exit(registerS3method("mixed_units","numeric",original,envir=ns))
  x <- set_units(1:10, m)
  expected <- mixed_units(2 * (1:10), "m")
  method <- function(x,values,...) original(x * 2, values, ...)
  with_units_bindings(mixed_units.numeric=method, .expr = {
    registerS3method("mixed_units","numeric",method,envir=ns)
    expect_identical(mixed_units(x), expected)
  })
})


test_that("mixed construction preserves values during garbage collection", {
  values <- c(1, NA_real_, NaN)
  expected <- units:::.as.mixed_units(lapply(values, set_units, value="m/s", mode="standard"))
  check <- function() {
    previous <- gctorture(TRUE)
    on.exit(gctorture(previous))
    identical(mixed_units(values, "m/s"), expected)
  }
  expect_true(check())
})
