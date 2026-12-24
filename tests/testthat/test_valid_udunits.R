test_that("the database can be read", {
  suppressMessages(x <- valid_units())
  expect_s3_class(x, "data.frame")
  expect_true(all(c("m", "s", "kg") %in% x$symbol))
  suppressMessages(p <- valid_prefixes())
  expect_s3_class(p, "data.frame")
  expect_equal(p$value[p$name == "kilo"], 1000)

  install_unit("zzu", "3 m", "zzname")
  x <- valid_units(quiet = TRUE)
  expect_equal(x$def[x$symbol == "zzu"], "3 m")
  expect_equal(x$file[x$symbol == "zzu"], "user")
  expect_equal(x$category[x$symbol == "zzu"], "")
  expect_setequal(x$category[x$file == "built-in"],
                  c("base", "derived", "accepted", "common"))
  expect_equal(x$category[match(c("m", "N", "h", "ft"), x$symbol)],
               c("base", "derived", "accepted", "common"))
  remove_unit("zzu", "zzname")
})

test_that("other databases can be loaded", {
  yaml <- tempfile(fileext = ".yaml")
  on.exit(load_units_db())
  writeLines(c("format: 1", "units:", "  - names: meter", "    symbols: m",
               "    base: length", "  - names: foot|feet", "    def: 0.3 m"), yaml)
  load_units_db(yaml)
  expect_equal(set_units(set_units(10, feet), m), set_units(3, m))
  x <- valid_units(quiet = TRUE)
  expect_equal(x$file, rep(normalizePath(yaml), 2))
  expect_equal(x$category, c("", ""))
  expect_error(as_units("s"), "Unknown unit")
  expect_error(load_units_db(file.path(tempdir(), "missing.xml")))
  expect_silent(as_units("m")) # a failure changes nothing

  load_units_db()
  expect_equal(set_units(set_units(1, foot), m), set_units(0.3048, m))
})

test_that("the former names are deprecated", {
  expect_warning(x <- valid_udunits(quiet = TRUE), "valid_units",
                 class = "deprecatedWarning")
  units <- valid_units(quiet = TRUE)
  expect_identical(x$source_xml, units$category)
  names(x)[names(x) == "source_xml"] <- "category"
  expect_identical(x, units)
  expect_warning(x <- valid_udunits_prefixes(quiet = TRUE), "valid_prefixes",
                 class = "deprecatedWarning")
  expect_identical(x, valid_prefixes(quiet = TRUE))
})

# As the package shows it: the path of tempfile() can have links or, in Windows,
# short names
temporary_database <- function() {
  path <- tempfile(fileext = ".yaml")
  file.create(path)
  normalizePath(path)
}

test_that("databases can be added to the one in use", {
  path <- temporary_database()
  on.exit(load_units_db(""))
  load_units_db("")
  add <- function(...) {
    writeLines(c("format: 1", "units:", ...), path)
    load_units_db(path, add = TRUE)
  }
  value <- function(from, to) ud_convert(1, from, to)
  smoot <- c("  - names: smoot", "    def: 1.702 m")

  install_unit("mine", "3 m")
  add(smoot)
  expect_equal(value("smoot", "m"), 1.702)
  expect_equal(value("mine", "m"), 3)
  expect_message(valid_units(), paste("built-in +", path), fixed = TRUE)
  x <- valid_units(quiet = TRUE)
  expect_equal(x$file[x$name_singular == "smoot"], path)

  # the same meaning
  add(smoot, "  - names: foot|feet", "    def: 12 inch")
  expect_equal(valid_units(quiet = TRUE), x)

  # another meaning
  expect_error(add("  - symbols: new", "    def: m",
                   "  - symbols: km", "    def: 3 m"), "'km' is already")
  expect_error(add("  - symbols: mine", "    def: 4 m"), "'mine' is already")
  expect_error(as_units("new"), "Unknown unit")
  expect_equal(value("mine", "m"), 3)
  add("  - symbols: gal", "    def: gallon", "    override: yes")
  expect_equal(value("gal", "gallon"), 1)

  # the units of the file are not those of the user
  expect_warning(remove_unit("smoot"), "not installed")
  remove_unit("mine")
  expect_error(as_units("mine"), "Unknown unit")
  expect_equal(value("smoot", "m"), 1.702)

  # if both define it, it is still there without the one of the user
  install_unit("both", "3 m")
  add("  - symbols: both", "    def: 300 cm")
  remove_unit("both")
  expect_equal(value("both", "m"), 3)

  expect_error(load_units_db(add = TRUE), "path")
  load_units_db("")
  expect_error(as_units("smoot"), "Unknown unit")
})

test_that("the copy of the built-in database is the same one", {
  on.exit(load_units_db())
  tables <- function() {
    entries <- units:::ud_entries()
    list(entries[names(entries) != "file"], units:::ud_prefixes())
  }
  load_units_db("")
  builtin <- tables()
  load_units_db(system.file("share/units.yaml", package = "units",
                            mustWork = TRUE))
  expect_identical(tables(), builtin)
})

test_that("the database can be chosen with environment variables", {
  old <- Sys.getenv(c("UNITS_DB_PATH", "UDUNITS2_XML_PATH"), names = TRUE)
  on.exit({
    do.call(Sys.setenv, as.list(old))
    load_units_db("")
  })
  base <- function(symbol) {
    path <- temporary_database()
    writeLines(c("format: 1", "units:", paste("  - symbols:", symbol),
                 "    base: length"), path)
    path
  }
  Sys.setenv(UNITS_DB_PATH = "", UDUNITS2_XML_PATH = base("old"))
  expect_warning(load_units_db(), "UNITS_DB_PATH", class = "deprecatedWarning")
  expect_silent(as_units("old"))
  expect_message(valid_units(), Sys.getenv("UDUNITS2_XML_PATH"), fixed = TRUE)

  Sys.setenv(UNITS_DB_PATH = base("new"))
  expect_silent(load_units_db()) # the former variable is not used
  expect_warning(load_units_xml(), "load_units_db", class = "deprecatedWarning")
  expect_silent(as_units("new"))
  expect_error(as_units("old"), "Unknown unit")

  # the file is read only once
  writeLines("this is not a database", Sys.getenv("UNITS_DB_PATH"))
  install_unit("twice", "2 new")
  unlink(Sys.getenv("UNITS_DB_PATH"))
  expect_error(install_unit("new", "3 twice", override = TRUE), "itself")
  install_unit("thrice", "3 new")
  remove_unit("thrice")
  expect_equal(ud_convert(1, "twice", "new"), 2)

  # a wrong path is an error, but not when the package is loaded
  Sys.setenv(UNITS_DB_PATH = file.path(tempdir(), "missing.yaml"))
  expect_error(load_units_db(), "missing.yaml")
  expect_silent(as_units("twice"))
  expect_warning(units:::.load_default_database(), "UNITS_DB_PATH")
  expect_silent(as_units("kg"))
  expect_message(valid_units(), "built-in")
})
