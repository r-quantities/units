test_that("global options are respected", {
  # rt: round trip
  rt <- function(x) as.character(units(as_units(x)))

  expect_equal("g", rt("grams"))

  expect_warning(units_options(auto_convert_names_to_symbols = FALSE), "unit_style")
  expect_equal("g", rt("grams"))

  o = units_options("set_units_mode")
  g = set_units(1, g)
  units_options(set_units_mode = "standard")
  expect_equal(set_units(1, "g"), g)
  units_options(set_units_mode = o)

})


test_that("various forms of unit creation and destruction work", {

  #ox <- x <- 1L:4L # why should ints be preserved?
  ox <- x <- as.numeric(1:4)

  units(x) <- "m/s"
  expect_s3_class(x,"units")

  units(x) <- NULL
  expect_identical(x, ox)

  units(x) <- character(0)
  expect_identical(x, ox)

  ox <- x <- matrix(ox, ncol = 2)

  units(x) <- "m/s"
  expect_s3_class(x,"units")

  units(x) <- NULL
  expect_identical(x, ox)

  units(x) <- character(0)
  expect_identical(x, ox)

  ox <- y <- x <- as.numeric(1:4)
  units(x) <- "m/s"

  expect_identical(x, set_units(y, m/s))
  expect_identical(x, set_units(y, "m/s", mode = "standard"))

  expect_identical(ox, set_units(x, NULL))
  expect_identical(ox, set_units(x, NULL, mode = "standard"))


  ox <- x <- as.numeric(1:4)

  units(x) <- "m/s"
  expect_s3_class(x, "units")

  x <- drop_units(x)
  expect_identical(x, ox)
  expect_error(drop_units(x))


  ox <- x <- data.frame(x=ox, y=ox)

  units(x[[1]]) <- "m/s"
  expect_s3_class(x[[1]], "units")

  x <- drop_units(x)
  expect_identical(x, ox)


  meter <- as_units("m")

  expect_identical(meter, make_units(m))
  expect_identical(meter, as_units("m"))
  expect_identical(meter, as_units(quote(m)))
  expect_identical(meter, as_units(expression(m)))

  meter_per_sec <- meter/as_units("s")

  expect_identical(meter_per_sec, make_units(m/s))
  expect_identical(meter_per_sec, as_units("m/s"))
  expect_identical(meter_per_sec, as_units(" m / s "))
  expect_identical(meter_per_sec, as_units(quote(m/s)))
  expect_identical(meter_per_sec, as_units(expression(m/s)))
  expect_identical(meter_per_sec, as_units("m s-1"))

})

test_that("unitless objects can be created", {
  unit <- 1.0
  units(unit) <-  units:::unitless

  xul <- x <- as.numeric(2:5)
  units(xul) <-  units:::unitless


  expect_identical(unit, make_units())
  expect_identical(unit, make_units(1))

  expect_identical(unit, as_units(1))
  expect_identical(unit, as_units("1"))

  expect_identical(xul, set_units(x, 1))
  expect_identical(xul, set_units(x))
  expect_identical(xul, set_units(x, "1"))
  expect_identical(xul, set_units(x, "1", mode = "standard"))
  expect_identical(xul, set_units(x, mode = "standard"))
})

test_that("set_units default enforces NSE", {
  expect_error(set_units(1:3, as_units("m")))
  expect_error(set_units(1:3, as_units("m/s")))
  expect_error(set_units(1:3, make_units(m)))
  expect_error(set_units(1:3, make_units(m/s)))

  # is it bad if this works?
  # expect_error(set_units(1:3, "m/s"))
})

test_that("strings are read with the rules of the documentation", {
  same <- function(x, y) expect_identical(units(as_units(x)), units(as_units(y)))
  text <- function(x, y) expect_identical(as.character(unclass(units(as_units(x)))), y)

  text("2.2 m s", "2.2 m s")
  same("2.2*m*s", "2.2 m s")
  same("2.2 m.s", "2.2 m s")

  text("m2/s", "m^2/s")
  text("m20/s", "m^20/s")
  same("m^2/s", "m2/s")
  same("m 2/s", "2 m/s")
  same("m-2/s", "1/(m^2 s)")
  same("m^-2/s", "1/(m^2 s)")
  same("m/s2", "m/s^2")
  same("m/s 2", "2 m/s")
  same("m/s-2", "m s^2")
  same("m/s^-2", "m s^2")
  same("m^0.5", "m^(1/2)")

  same("J/kg K", "(J/kg)*K")

  # a number that divides takes the next factor with it
  text("ml/min/(1.73m^2)", "ml/(1.73 m^2 min)")
  same("ml/min/1.73/m^2", "ml/min/(1.73m^2)")
  same("ml/min/1.73m^2", "ml/min/(1.73m^2)")
  same("ml/min/1.73 m^2", "ml/min/(1.73m^2)")
  same("ml/min/1.73*m^2", "ml/min/(1.73m^2)")
  same("ml/min/1.73m-2", "(ml/min/1.73)*m^2")
  expect_identical(units(set_units(1, ml/min/1.73*m^2)),
                   units(as_units("ml/min/(1.73m^2)")))
  install_unit("clearance", "ml/min/1.73m^2")
  expect_equal(set_units(set_units(1, clearance), "ml/min/(1.73m^2)",
                         mode = "standard"),
               set_units(1, "ml/min/(1.73m^2)", mode = "standard"))
  remove_unit("clearance")

  # unless it is strict
  old <- units_options(strict_tokenizer = TRUE)
  expect_false(old$strict_tokenizer)
  same("ml/min/1.73m^2", "(ml/min/1.73)*m^2")
  same("ml/min/1.73m-2", "ml/min/(1.73m^2)")
  x <- set_units(1, "(1/3) lg(re W)", mode = "standard")
  units_options(old)
  expect_false(units_options("strict_tokenizer"))
  same("ml/min/1.73m^2", "ml/min/(1.73m^2)")
  # objects mean the same in both cases
  expect_identical(units(x), units(as_units(as.character(units(x)))))
  expect_error(units_options(strict_tokenizer = NA))

  same("m/(g/(s/L))", "m*s/(g*L)")
  expect_error(as_units("m/(g/s"))
  expect_error(as_units("m^m"))
  expect_error(as_units(NA_character_), "missing value")

  # digits at the end of an identifier
  install_unit("inH2O2", "249 Pa")
  text("inH2O2", "inH2O2")
  text("inH2O2^2", "inH2O2^2")
  expect_identical(deparse_unit(as_units("inH2O2^2")), "inH2O2^2")
  remove_unit("inH2O2")
})

test_that("names are converted to symbols, with their prefixes", {
  for (x in list(c("kilometers", "km"), c("microgram/liter", "\u00b5g/L"),
                 c("meters/second^2", "m/s^2"), c("degree_Celsius", "\u00b0C"),
                 c("ml", "ml"), c("mL", "mL"), c("percent", "%")))
    expect_identical(as.character(units(as_units(x[1]))), x[2])
})

test_that("units are shown with symbols or with names", {
  old <- units_options("unit_style")
  on.exit(units_options(unit_style = old))
  symbol <- set_units(1, "km/h", mode = "standard")
  name <- set_units(1, "kilometres/hour", mode = "standard")
  mixed <- mixed_units(1:3, c("kg", "fortnight", "dBm"))
  expect_identical(name, symbol)

  units_options(unit_style = "symbols")
  expect_identical(format(name), "1 [km/h]")
  expect_output(print(units(name)), "km/h", fixed = TRUE)
  expect_identical(format(mixed), c("1 [kg]", "2 [fortnight]", "3 [dBm]"))
  # as an object from another version
  attr(name, "units") <- structure("kilometer/hour", class = "symbolic_units")
  expect_identical(format(name), "1 [km/h]")

  units_options(unit_style = "names")
  for (x in list(symbol, name)) {
    expect_identical(format(x), "1 [kilometer/hour]")
    expect_output(print(x), "1 [kilometer/hour]", fixed = TRUE)
    expect_output(print(c(x, x)), "Units: [kilometer/hour]", fixed = TRUE)
    expect_output(str(x), "Units: [kilometer/hour]", fixed = TRUE)
    expect_output(print(units(x)), "kilometer/hour", fixed = TRUE)
  }
  expect_identical(format(mixed), c("1 [kilogram]", "2 [fortnight]", "3 [dBm]"))
  expect_output(print(mixed), "kilogram (1)", fixed = TRUE)
  expect_identical(format(c(mixed, NA))[4], "NA ")
  expect_identical(make_unit_label("v", symbol, parse = FALSE),
                   "v [kilometer/hour]")
  expect_identical(make_unit_label("v", symbol),
                   expression(v * ~group("[", `kilometer`/`hour`, "]")))
  units_options(negative_power = TRUE)
  expect_identical(format(symbol), "1 [kilometer*hour^-1]")
  units_options(negative_power = FALSE)

  # what is stored or compared does not change
  expect_identical(as.character(units(symbol)), "km/h")
  expect_identical(deparse_unit(symbol), "km h-1")
  expect_identical(symbol * set_units(2, h), set_units(2, km))
  expect_s3_class(as_difftime(set_units(1, "hour")), "difftime")

  expect_error(units_options(unit_style = "other"))
})

test_that("units of versions before 2.0 are read", {
  old <- structure(1:2, class = "units", units = structure(
    list(numerator = c("m", "kg"), denominator = c("s", "s")),
    class = "symbolic_units"))
  new <- set_units(1:2, kg*m/s^2)
  expect_identical(units(old), units(new))
  expect_equal(set_units(old, N), set_units(new, N))
  expect_equal(old + new, 2 * new)
  expect_output(print(old), "kg*m/s^2", fixed = TRUE)
  expect_identical(units(old)$denominator, c("s", "s"))
  level <- structure(1, class = "units", units = structure(
    list(numerator = "ln(re 1 m)", denominator = character(0)),
    class = "symbolic_units"))
  expect_equal(exp(level), set_units(exp(1), m))
})

test_that("the usual abbreviations of time are replaced by symbols", {
  expect_identical(deparse_unit(as_units("hr")), "h")
  expect_identical(deparse_unit(as_units("sec")), "s")
  expect_identical(as_units("km/hr"), as_units("km/h"))
})

# Some packages use this internal function
test_that("ud_is_parseable() tells whether a text is a unit", {
  expect_true(ud_is_parseable("kg m-2"))
  expect_true(ud_is_parseable("1"))
  expect_false(ud_is_parseable("zzlink"))
  expect_false(ud_is_parseable("m/(g/s"))
  expect_false(ud_is_parseable(NA_character_))
})

test_that("a unit can be used before it is defined", {
  expect_error(as_units("zzlink"), "Unknown unit")
  expect_silent(x <- as_units("zzlink", check_is_valid = FALSE))
  expect_identical(make_units(zzlink, check_is_valid = FALSE), x)
  expect_identical(format(x), "1 [zzlink]")
  expect_identical(set_units(1, zzlink, check_is_valid = FALSE), x)
  expect_identical(set_units(1, "zzlink", mode = "standard",
                             check_is_valid = FALSE), x)
  expect_error(set_units(x, "m"), "Unknown unit")
  expect_error(x * set_units(1, "m"), "Unknown unit")

  install_unit("zzlink", "0.201168 m")
  on.exit(remove_unit("zzlink"))
  expect_identical(x, as_units("zzlink"))
  expect_equal(set_units(x, "m"), set_units(0.201168, "m"))

  # known units are read as always
  expect_identical(as_units("meter", check_is_valid = FALSE), as_units("m"))
})
