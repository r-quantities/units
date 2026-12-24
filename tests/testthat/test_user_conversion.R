test_that("we can convert between units with a user-defined function", {
  expect_error(as_units("apple"))
  expect_error(as_units("orange"))
  install_unit("orange")
  oranges <- 3 * as_units("orange")
  expect_error(apples + oranges) # obviously

  install_unit("apple", "orange / 2") # one orange is worth two apples
  apples <- 2 * as_units("apple")
  expect_equal(apples + oranges, (2 + 2*3) * as_units("apple"))
  expect_equal(oranges + apples, (3 + 2/2) * as_units("orange"))
  expect_equal(oranges + apples, set_units(apples + oranges, units(oranges), mode = "standard"))
  expect_equal(apples + oranges, set_units(apples + oranges, units(apples), mode = "standard"))

  # now just checking that we get different results with a different fruit
  expect_error(as_units("banana"))
  expect_error(apples + bananas) # obviously
  expect_error(bananas + apples) # obviously

  install_unit("banana", "3 apple") # one apple is worth three bananas
  bananas <- 6 * as_units("banana")
  expect_equal(bananas + 3 * apples, (6 + 3 * 2 / 3) * as_units("banana"))

  # check dimensionless
  install_unit("person", "1")
  persons <- set_units(3, person)
  expect_true(persons == set_units(3, 1))

  # restore
  remove_unit(c("orange", "apple", "banana", "person"))
})

test_that("we can simplify via user-defined units", {
  install_unit("orange")
  install_unit("apple", "orange / 2") # one orange is worth two apples
  apples <- 4 * as_units("apple")
  oranges <- 2 * as_units("orange")
  expect_equal(apples / oranges, set_units(1))
  expect_equal(oranges / apples, set_units(1))

  # restore
  remove_unit(c("orange", "apple"))
})

test_that("removing units works", {
  expect_silent(remove_unit("foo"))
  expect_silent(install_unit("foo"))
  expect_error(install_unit("foo"))
  expect_silent(remove_unit("foo"))
})

# the symbol that replaces a name, or the same text
ut_symbol <- function(x) as.character(units(as_units(x)))

test_that("a refused install_unit() maps nothing", {
  # a symbol or name that belongs to another unit
  expect_silent(install_unit("zzm", "m", "zzmeter"))
  expect_error(install_unit(c("zza", "s"), "3 m"), "already read as")
  expect_error(as_units("zza"))
  expect_error(install_unit("zzb", "3 m", "second"), "already read as")
  expect_error(as_units("zzb"))
  expect_equal(ut_symbol("s"), "s")
  expect_equal(ut_symbol("m"), "m")
  expect_silent(remove_unit("zzm", "zzmeter"))

  # installed twice, with a different unit the second time
  install_unit("zzc")
  expect_error(install_unit(c("zzd", "zzc")), "already read as")
  expect_error(as_units("zzd"))
  remove_unit("zzc")
})

test_that("ids that are read as another unit are refused", {
  in_m <- function(x) as.numeric(set_units(set_units(1, x, mode = "standard"), m))

  # each of these would redefine a database unit
  expect_error(install_unit(name = "m", def = "1 mile"), "already read as")
  expect_error(install_unit("km", "1 mile"), "already read as")
  expect_error(install_unit(name = "kilometer", def = "1 mile"), "already read as")
  install_unit(name = "KG", def = "2 kg") # it does not hide "kg"
  expect_equal(ud_convert(1, "KG", "kg"), 2)
  expect_equal(ud_convert(1, "kg", "g"), 1000)
  remove_unit("KG")
  expect_equal(in_m("m"), 1)
  expect_equal(in_m("km"), 1000)
  expect_equal(as.numeric(set_units(set_units(1, kg), g)), 1000)

  # ... or would be unreachable, shadowed by a database name
  expect_error(install_unit("gal", "1 gallon"), "already read as")

  # same unit, whatever the route: accepted as aliases
  expect_silent(install_unit("zzkm", "1000 m", "KILOGRAMME_ZZ"))
  expect_equal(in_m("zzkm"), 1000)
  remove_unit("zzkm", "KILOGRAMME_ZZ")

  # digits at the end are part of the identifier, unless there is a unit before
  install_unit("zz1", "2 m")
  expect_equal(in_m("zz1"), 2)
  remove_unit("zz1")
  expect_error(install_unit("m2", "2 m"), "already read as")
})

test_that("symbols and names of existing units are installed as aliases", {
  install_unit("zzdeg", "1 degree", "zzdegree")
  expect_equal(set_units(set_units(180, zzdeg), rad), set_units(pi, rad))
  expect_equal(set_units(set_units(1, zzdegree), degree), set_units(1, degree))
  expect_equal(ut_symbol("degree"), "°")
  expect_equal(ut_symbol("m"), "m")

  remove_unit("zzdeg", "zzdegree")
  expect_error(as_units("zzdeg"))
  expect_error(as_units("zzdegree"))
  expect_equal(ut_symbol("degree"), "°")

  # installing an existing symbol again changes nothing
  install_unit("fn", "2 week", "zzfortnight")
  expect_silent(install_unit("fn", "2 week", "zzfortnight"))
  remove_unit("fn", "zzfortnight")
  expect_error(as_units("fn"))
})

test_that("removing an alias keeps the unit's own symbol and name", {
  install_unit("zzu", name = "zzunit")
  install_unit(c("zzu", "zzalias"), "zzu", c("zzunit", "zzalias_name"))
  remove_unit("zzalias", "zzalias_name")
  expect_equal(ut_symbol("zzu"), "zzu")
  expect_error(as_units("zzalias"))

  # removing the unit's own symbol hands it to a remaining alias
  install_unit("zzalias", "zzu")
  remove_unit("zzu")
  expect_equal(ut_symbol("zzunit"), "zzalias")
  expect_equal(ut_symbol("zzalias"), "zzalias")
  remove_unit("zzalias", "zzunit")
  expect_error(as_units("zzalias"))
  expect_error(as_units("zzunit"))
})

test_that("remove_unit() leaves units it did not install", {
  expect_warning(remove_unit("m", "second"), "left unchanged")
  expect_warning(remove_unit("km"), "left unchanged: 'km'")
  expect_warning(remove_unit(name = "kilometer"), "left unchanged")
  expect_warning(remove_unit(name = "m"), "left unchanged")
  expect_warning(remove_unit("gal"), "left unchanged")
  expect_equal(set_units(set_units(1, km), m), set_units(1000, m))
  expect_equal(ut_symbol("m"), "m")
})

test_that("install_unit() and remove_unit() check their arguments", {
  expect_error(install_unit(), "at least one")
  expect_error(remove_unit(), "at least one")
  expect_error(install_unit("zz%"), "cannot name a unit")

  install_unit("zzdimless", "unitless")
  expect_equal(units(set_units(set_units(1, zzdimless), 1)), units(set_units(1, 1)))
  remove_unit("zzdimless")
})

test_that("NA and empty symbols and names are refused", {
  expect_error(install_unit(NA_character_), "symbol cannot be NA")
  expect_error(install_unit(name = NA_character_), "name cannot be NA")
  expect_error(install_unit("  "), "symbol cannot be empty")
  expect_error(remove_unit(name = ""), "name cannot be empty")
})

test_that("removing a unit's own symbol hands it to its oldest alias", {
  install_unit("zzp", name = "zzname")
  install_unit("zzzq", "zzp") # older, but sorts last
  install_unit("zzaq", "zzp")
  remove_unit("zzp")
  expect_equal(ut_symbol("zzname"), "zzzq")
  expect_true(set_units(1, zzaq) == set_units(1, zzzq))
  remove_unit(c("zzzq", "zzaq"), "zzname")
  expect_error(as_units("zzaq"))
})

test_that("a unit cannot be removed while others depend on it", {
  install_unit("zzp")
  install_unit("zzq", "2 zzp")
  expect_error(remove_unit("zzp"))
  expect_equal(ud_convert(1, "zzq", "zzp"), 2) # nothing has changed
  remove_unit(c("zzp", "zzq"))
  expect_error(as_units("zzp"))
})

test_that("non-ASCII symbols work, and invalid strings are refused", {
  skip_if_not(l10n_info()[["UTF-8"]])

  install_unit("zzµx")
  expect_equal(ut_symbol("zzµx"), "zzµx")
  remove_unit("zzµx")
  expect_error(as_units("zzµx"))

  for (bad in c("zz\xff", "zz\xc3a")) {
    expect_error(install_unit(c("zzok", bad), name = "zzokname"), "valid strings")
    expect_error(as_units("zzok"))
    expect_error(remove_unit(name = bad), "valid strings")
  }
})

test_that("override = TRUE redefines database ids, and remove_unit() restores them", {
  conv <- function(from, to) ud_convert(1, from, to)
  expect_error(install_unit("zzx", override = NA))

  # symbols and names share the same identifiers
  install <- list(
    function() install_unit("gal", "1 gallon", override = TRUE),
    function() install_unit(name = "gal", def = "1 gallon", override = TRUE),
    function() install_unit("gal", "1 gallon", "gal", override = TRUE))
  remove <- list(
    function() remove_unit("gal"),
    function() remove_unit(name = "gal"),
    function() remove_unit("gal", "gal"))
  for (f in install) for (g in remove) {
    expect_message(f(), "redefined 'gal' (was 0.01 m/s^2)", fixed = TRUE)
    expect_equal(conv("gal", "L"), 3.785412, tolerance = 1e-6)
    expect_equal(conv("kgal", "L"), 3785.412, tolerance = 1e-6)
    expect_silent(f()) # already there
    expect_silent(g())
    expect_equal(conv("gal", "cm/s^2"), 1)
    expect_equal(conv("Gal", "cm/s^2"), 1)
    expect_equal(conv("gallon", "L"), 3.785412, tolerance = 1e-6)
  }

  # a prefixed meaning
  expect_message(install_unit("km", "1 mile", override = TRUE), "was 1000 m")
  expect_equal(conv("km", "m"), 1609.344)
  remove_unit("km")
  expect_equal(conv("km", "m"), 1000)

  # the definition would depend on the redefined unit
  expect_error(install_unit("m", "1 mile", override = TRUE), "itself")
  expect_equal(conv("m", "ft"), 3.28084, tolerance = 1e-6)

  # no conflict: a normal install
  expect_silent(install_unit("zznew", "2 m", override = TRUE))
  remove_unit("zznew")
})

test_that("override = TRUE redefines the units of the user as well", {
  install_unit("zzfoo")
  expect_error(install_unit("zzfoo", "2 m"), "already read as zzfoo")
  expect_message(install_unit("zzfoo", "2 m", override = TRUE), "was zzfoo")
  expect_equal(ud_convert(1, "zzfoo", "m"), 2)
  remove_unit("zzfoo")
  expect_error(as_units("zzfoo"))

  # it goes back to the database, not to the previous definition
  suppressMessages({
    install_unit("gal", "2 m", override = TRUE)
    install_unit("gal", "3 m", override = TRUE)
  })
  remove_unit("gal")
  expect_equal(ud_convert(1, "gal", "cm/s^2"), 1)

  # a failure changes nothing
  expect_error(install_unit(c("gal", "1zz"), "1 gallon", override = TRUE),
               "cannot name a unit")
  expect_equal(ud_convert(1, "gal", "cm/s^2"), 1)

  # and remove_unit() points to it
  expect_warning(remove_unit("km"), "override = TRUE")
})

test_that("objects whose unit is no longer defined can be printed", {
  install_unit("zzgone")
  x <- set_units(1:2, zzgone)
  m <- mixed_units(1:2, c("zzgone", "m"))
  remove_unit("zzgone")
  expect_output(print(x), "[zzgone]", fixed = TRUE)
  expect_output(print(m), "1 [zzgone], 2 [m]", fixed = TRUE)
  expect_identical(units(x)$numerator, "zzgone")
  expect_equal(drop_units(x[2]), 2)
  expect_error(x + x, "Unknown unit 'zzgone'")
})
