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

test_that("construction preserves irregular shapes and rich elements", {
  x <- set_units(1:10,m)
  for(z in list(set_units(numeric(),m),set_units(matrix(1:4,2),m),
                structure(x,note="extra"),structure(1L,class="units",units=units(x)))) {

    expect_identical(mixed_units(z),from_numeric(z))
  }
  expect_error(mixed_units(x,"cm"),"missing\\(values\\)")

})
