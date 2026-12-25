test_that("the unit is its canonical text", {
  u <- units(as_units("kg m/s2"))
  expect_s3_class(u, "symbolic_units")
  expect_identical(as.character(unclass(u)), "kg m/s^2")
  expect_identical(units(as_units("s-2 m kg")), u)
  expect_identical(u$numerator, c("kg", "m"))
  expect_identical(u$denominator, c("s", "s"))
  expect_identical(u[["numerator"]], c("kg", "m"))
  expect_output(print(u), "kg*m/s^2", fixed = TRUE)
  expect_identical(unserialize(serialize(u, NULL)), u)
})

test_that("units shared by several objects are not modified in place", {
  x <- set_units(1, m)
  u <- units(x)
  u[1] <- "s"
  class(u) <- NULL
  v <- units(x)
  attr(v, "note") <- "mine"
  expect_identical(units(set_units(2, m)), structure("m", class = "symbolic_units"))
})

test_that("we can multiply and divide units", {
  m <- as_units("m")
  s <- as_units("s")
  text <- function(x) as.character(units(x))
  expect_equal(text(m * m), "m^2")
  expect_equal(text(m / s), "m/s")
  expect_equal(text(m / s / s), "m/s^2")

  expect_equal(text(as_units("1/m2/kg/L")), "1/(L*kg*m^2)")
  expect_equal(deparse_unit(as_units("1/m2/kg/L")), "L-1 kg-1 m-2")
})

test_that("we can simplify units", {
  m <- as_units("m")
  s <- as_units("s")
  km <- as_units("km")
  text <- function(x) as.character(units(x))
  opt <- units_options(unitless_symbol = "-")
  expect_equal(text(m / m), "-")
  units_options(unitless_symbol = opt$unitless_symbol)
  expect_equal(text(m / m), units_options("unitless_symbol"))
  expect_equal(text(m / s / m), "1/s")
  expect_equal(text(m * m / m), "m")
  expect_equal(text(s / m / s), "1/m")

  expect_equal(m / km, set_units(0.001, 1))
  expect_equal(m / s / km, set_units(0.001, 1/s))
  expect_equal(m * m / km, set_units(0.001, m))
})

test_that("we can compare units", {
  g <- as_units("g")
  m <- as_units("m")
  s <- as_units("s")
  d <- as_units("day")
  e1 <- 1:10 * g * m / s / d
  e2 <- 1:10 * m / s
  expect_equal(units(e1) == units(e1), TRUE)
  expect_equal(units(e1) != units(e1), FALSE)
  expect_equal(units(e1) == units(e2), FALSE)
  expect_equal(units(e1) != units(e2), TRUE)
  expect_error(units(e1) < units(e2), "not allowed")
})

test_that("convert_to_base works", {
  u <- set_units(1:5, "kJ/kg", mode = "standard")
  expect_equal(convert_to_base(u), set_units(u, "J/kg"))
  expect_equal(convert_to_base(u, keep_fraction=FALSE), set_units(u, "Gy"))
  expect_equal(convert_to_base(u, keep_fraction=TRUE, simplify=FALSE), set_units(u, "m^2*kg/s^2/kg"))
  expect_equal(convert_to_base(u, keep_fraction=FALSE, simplify=FALSE), set_units(u, "m^2/s^2"))

  u <- set_units(1:5, "celsius", mode = "standard")
  expect_equal(convert_to_base(u), set_units(u, "K"))
  expect_equal(convert_to_base(u, keep_fraction=FALSE), set_units(u, "K"))
  expect_equal(convert_to_base(u, keep_fraction=TRUE, simplify=FALSE), set_units(u, "K"))
  expect_equal(convert_to_base(u, keep_fraction=FALSE, simplify=FALSE), set_units(u, "K"))

  u <- set_units(1:5, "kJ/(kg*fahrenheit)", mode = "standard")
  expect_equal(convert_to_base(u), set_units(u, "J/kg/K"))
  expect_equal(convert_to_base(u, keep_fraction=FALSE), set_units(u, "m^2/s^2/K"))
  expect_equal(convert_to_base(u, keep_fraction=TRUE, simplify=FALSE), set_units(u, "m^2*kg/s^2/kg/K"))
  expect_equal(convert_to_base(u, keep_fraction=FALSE, simplify=FALSE), set_units(u, "m^2/s^2/K"))

  u <- set_units(1:5, "J/s", mode = "standard")
  expect_equal(convert_to_base(u), set_units(u, "J/s"))
  expect_equal(convert_to_base(u, keep_fraction=FALSE), set_units(u, "W"))
  expect_equal(convert_to_base(u, keep_fraction=TRUE, simplify=FALSE), set_units(u, "m^2*kg/s^3"))
  expect_equal(convert_to_base(u, keep_fraction=FALSE, simplify=FALSE), set_units(u, "m^2*kg/s^3"))
})

test_that("a number with an offset is a unit too", {
  expect_equal(as.character(units(as_units("99 @ 10"))), "99 @ 10")
})

test_that("the numerator and the denominator are read by name and by position", {
  u <- units(as_units("kg*m^2/s"))
  expect_identical(u$numerator, c("kg", "m", "m"))
  expect_identical(u[["numerator"]], u$numerator)
  expect_identical(u[[1]], u$numerator)
  expect_identical(u[[2]], u$denominator)
  expect_identical(u[[2]], "s")
  expect_identical(units(as_units("m"))[[2]], character(0))
  expect_error(u[[3]], "subscript out of bounds")
  expect_identical(u[1:2],
                   list(numerator = c("kg", "m", "m"), denominator = "s"))
  expect_identical(u["denominator"], list(denominator = "s"))
  expect_identical(u[-1], u[2])
  expect_identical(u[], u[1:2])
})

test_that("the numerator and the denominator can be changed", {
  u <- units(as_units("kg*m/s"))
  u$numerator[u$numerator == "kg"] <- "mg"
  expect_identical(u, units(as_units("mg*m/s")))
  u$denominator <- c("h", "liter")
  expect_identical(u, units(as_units("mg*m/(h*L)")))
  u[["numerator"]] <- "(g/mol)"
  expect_identical(u, units(as_units("g/(mol*h*L)")))
  u[[2]] <- character(0)
  expect_identical(u, units(as_units("g")))
  u[[1]] <- NULL
  expect_identical(u, unitless)

  u <- units(as_units("kg*m/s^2"))
  u[1] <- "g"
  expect_identical(u, units(as_units("g/s^2")))
  u["denominator"] <- list(c("h", "L"))
  expect_identical(u, units(as_units("g/(h*L)")))
  u[1:2] <- u[2:1]
  expect_identical(u, units(as_units("h*L/g")))
  u[2] <- NULL
  expect_identical(u, units(as_units("h*L")))
  u[] <- list("m", "s")
  expect_identical(u, units(as_units("m/s")))
  u$denominator <- ""
  expect_identical(u, units(as_units("m")))
  u[1] <- ""
  expect_identical(u, unitless)

  x <- set_units(1, "km")
  u <- units(x)
  u$numerator <- "m"
  units(x) <- u
  expect_equal(x, set_units(1000, "m"))

  expect_error(u$numerator <- "zzfoo", "Unknown unit")
  expect_error(u$foo <- "m", "only the numerator and the denominator")
  expect_error(u[[3]] <- "m", "only the numerator and the denominator")
  expect_error(u["foo"] <- "m", "only the numerator and the denominator")
  expect_error(u[3] <- "m", "only the numerator and the denominator")
  expect_error(u[1] <- "zzfoo", "Unknown unit")
  expect_identical(u, units(as_units("m")))
})
