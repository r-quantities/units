# version 1.99-0

The package no longer depends on the udunits2 system library. It includes
udu++ 0.1.0, a new C++20 library, with a database derived from the one of
udunits2. Creating, converting and operating with units is several times faster,
and more than 15 times for large vectors with mixed units, which take around 100
times less memory. Summaries and selections of vectors take about the same time
as before, and a few operations with mixed units, such as `as.list()`, are
slower.

## Breaking changes

* The product of a number and a unit with its own zero is a difference:
  `20 * as_units("degC")` gives `delta_degC`, with a warning, also if the number
  has units (`1`, `%`). Use `set_units(20, degC)`. Likewise, the subtraction of
  two temperatures in Celsius, and `diff()`, give `delta_degC`; their sum,
  `sum()` and `cumsum()` are errors. Dates and levels (`dBm`) follow the same
  rules.

* Levels cannot be multiplied or divided, and the logarithm of a level is an
  error: add a gain in decibels, or convert to the quantity.

* `convert_to_base()` gives `ln(re 1)` for gains, such as `dB`, instead of a
  ratio. Use `set_units(x, 1)` for the ratio.

* The built-in database is always the default one. Previously, the one of the
  system was used if there was any. Set `UNITS_DB_PATH` to use another.

* Some units of the built-in database have another value. The constants are
  those of the current SI (`eV`, `u`, `e`), and other units have an exact
  definition instead of a rounded value (`gallon`, `parsec`, `light_year`).
  `acre` and other units of land use the international foot. `nmi` is a nautical
  mile and not a nano-mile, and levels such as `dBV` are those of the square:
  100 V^2 are 20 dBV, and V cannot be converted to them. All the differences are
  in <https://r-quantities.github.io/udupp/>.

* Units whose product is a number, such as `s` and `Hz`, are not convertible.

* `log(x, base)` had a wrong unit for bases other than 2, 10 and e.

* Units are printed in a canonical order (alphabetical), and all names with a
  symbol are replaced by it: `inch` is `in`, `kilometer` is `km`. Symbols are
  kept as they are written: `l` is not changed to `L`. Different
  units with the same dimension are not mixed up: `becquerel` is `Bq`, not `Hz`.

* `units(x)` is the text of the unit, with class `symbolic_units`, instead of a
  list. `$numerator` and `$denominator` still work, also as `[[1]]` and `[[2]]`,
  and can be changed. `units(x)[1:2]` is a list with both. However, it is not a
  list anymore for functions such as `names()`, `length()` or `lapply()`.
  Objects saved by previous versions are read.

* `mixed_units` objects are numeric vectors with attributes instead of lists of
  `units` objects. `x[[i]]` and `x$name` still give a `units` object. Summaries
  are errors.

* With `check_is_valid = FALSE`, units that are not known can be printed, but
  they cannot be operated until they are defined.

* `B` is always available, so the option `define_bel` is defunct.

* The option `auto_convert_names_to_symbols` is defunct: units are always kept
  with symbols. See the new option `unit_style` to show names.

* A symbol installed with `install_unit()` cannot be redefined in terms of
  itself, and symbols and names are the same thing, so that removing one removes
  the other.

## New features

* Any rational power: `sqrt(set_units(4, m))` is `2 [m^(1/2)]`.

* Operators accept any combination of `units` and `mixed_units` objects.

* `units_options(unit_style = "names")` prints and plots units with names
  (`kilometer/hour`) instead of symbols (`km/h`), however they were written;
  #215.

* `load_units_db()` loads databases in a subset of YAML or in the XML of
  udunits2, and the environment variable `UNITS_DB_PATH` sets the one loaded at
  startup. If that file cannot be read, there is a warning and the built-in
  database is used. `load_units_xml()` is deprecated in favour of
  `load_units_db()`, and `UDUNITS2_XML_PATH` in favour of `UNITS_DB_PATH`.
  With `add = TRUE`, the units of the file are added to the ones in use.
  A copy of the built-in database, to be modified, is in
  `system.file("share/units.yaml", package = "units")`.

* `valid_units()` and `valid_prefixes()` replace `valid_udunits()` and
  `valid_udunits_prefixes()`, which are deprecated. They include the units
  defined by the user and do not need `xml2`. The column `source_xml` is now
  `category`, and there is a new column `file`.

* New units and symbols: `Wh` and `Ah` (`kWh`, `mAh`), `Da`, `Np`, `M`, `pc`,
  `ly`, `P`, `dyn`, `G` and `Mx`, and the prefixes `quetta`, `ronna`, `ronto`
  and `quecto`.

* `as_difftime()` accepts any unit of time: weeks are kept, and those that
  `difftime` objects do not have, such as `ms`, are converted to seconds.

* Unknown units are reported with a suggestion.

* Errors and warnings have classes, such as `units_error_not_convertible`, so
  that they can be handled without looking at the message. All of them are in
  ``?`units-conditions` ``; suggested by @billdenney in #461.

* Conversions do not accumulate rounding errors in the factor, so that
  `set_units(3.6, km/h) == set_units(1, m/s)`, and they keep `dimnames` and
  other attributes.

# version 1.1-2

* Fix error in `cbind()`/`rbind()` methods with R-devel, where
  the matched call now contains the name of the method; #460

# version 1.1-1

* Undo 74bc453 for R < 4.3 compatibility; #458

# version 1.1-0

* Document label parsing in `scale_{type}_units()`; #431

* Add `[<-.mixed_units` method; #432

* Several fixes in documentation files; #433 @tszberkowitz

* Simplify unitless powers automatically; #435 addressing #179, #434

* Register ASCII versions of user-defined units; addressing #437

* Reject unit exponents beyond udunits' own limit of ±255 in the tokenizer
  instead of expanding them into repeated symbols, which made
  `as_units("x-911543")` take minutes to fail; #439 addressing #438 @billdenney

* `as_units()` consults udunits once per distinct symbol instead of once per
  repetition of a symbol, and reports each unrecognized symbol once; #441
  addressing #440 @billdenney

* Format units longer than 255 bytes in full instead of silently truncating
  them, which made e.g. `convert_to_base()` fail on such units; #444 @billdenney

* Convert once per distinct pair of units instead of once per element in
  `ud_convert()`, `ud_are_convertible()` and so in every conversion of `units`
  objects, and parse each distinct unit once in `mixed_units()` and in
  `set_units()` on mixed units; e.g., `set_units(x, km)` on 1e6 values takes
  2 ms instead of 11 s; #445 @billdenney

* Process `mixed_units` elements in groups of the same unit instead of one by
  one in `mixed_units()`, `set_units()`, arithmetic and comparison operators,
  and `drop_units()`; #455 addressing #446 @niklhart

* Print names of `mixed_units` elements; #457 addressing #172 @gezerui888

* Fix spacing in `str()` output for `units` objects with R >= 4.7, where
  `str()` no longer starts with a blank; #450

* Rework `install_unit()` and `remove_unit()`; #449, #452 addressing #448, #451:
  - an installation either succeeds as a whole or maps nothing;
  - symbols and names for units that already have one are installed as
    aliases, e.g., `install_unit("deg2", "1 degree")`;
  - symbols and names that udunits already reads as a different unit are
    refused, as they would otherwise silently redefine it (e.g., a name `"m"`,
    or a symbol `"km"`) or never be reached (e.g., a symbol `"gal"`, which the
    database name wins over), including names that only differ in case from a
    symbol (e.g., `"KG"`), and so are ids that udunits does not read back as
    the new unit (e.g., `"zz1"`);
  - `NA`, empty, and invalid strings in the current locale are refused;
  - `remove_unit()` undoes only what `install_unit()` did, so it no longer
    strips the symbol or name of the unit an alias points to, and it leaves
    symbols and names from the database untouched with a warning;
  - new argument `override` to redefine symbols and names from the database
    on purpose, e.g., `install_unit("gal", "1 gallon", override = TRUE)`; the
    database mappings set aside are reported, and `remove_unit()` restores
    them.

# version 1.0-1

* Add internal workaround for udunits2 bug with parsing of units that contain
  "per", e.g. "percent" or "person"; #414

* Update minimum Rcpp version; #421

* Fix `print` methods for `units` and `mixed_units`, which now correctly return
  invisibly the object being printed; #422

* Wrap all pointers to avoid memory leaks derived from errors.

* Check for exception propagation in udunits2; #423

* Fix `ud_convert()` for empty input vectors; #428

# version 1.0-0

* Breaking change: a new tokenizer fixes longstanding issues with parsing
  complex unit expressions, but may break existing code that relied on the
  previous (buggy) behavior. The major change is that now numbers are
  consistently treated as prefixes, so that units like `ml / min / 1.73m^2`
  used in physiology are now correctly parsed as `ml / (min * 1.73 * m^2)`.
  See `?as_units` for details; #416 addressing #221, #383

* Printing: follow NIST recommendations. In particular, numerator and
  denominator are separated by a single slash, and a parenthesis is used when
  the denominator contains several symbols (see example above); #86

* Vectorize `ud_*()` helpers; #405 addressing #404

* Loading units no longer initializes the RNG state; #409

* Fix scale training in `ggplot2` scales; #412

* Add `scale_{type}_units()` scales for additional continuous aesthetics
  (colour, fill, alpha, size, linewidth); #369

* Implement `matrixOps.units`, with support for `%*%` (R >= 4.3.0); #226

* New `convert_to_base()` implements conversion to base units; #132 @jamarav

# version 0.8-7

* Deep copy of `ud_convert()` input to avoid side effects; #403

* Set C++17 standard for old versions of R; #402

# version 0.8-6

* Add methods for `cbind` and `rbind`; fixes #311

* Performance improvements in `data.frame` methods; suggested in #361 @grcatlin

* Fix `weighted.mean.units` for unitless objects; #363

* Fix incorrect use of `round()` in `%%` and `%/%` methods; #365 @UchidaMizuki

* Fix `ggplot2` deprecation warnings; #367

* Fix `hist()` error; #368

* Add support for `lims()` in `ggplot2` scales; #370

* Fix simplification of inverse units; #378

* Replace call to `Rf_error()` with `Rcpp::stop()`; RcppCore/Rcpp#1247

* Fix UBs in the C++ glue code; #380

* Add support for `brew` path discovery in macOS; #384

* Several performance improvements; #387, #388, #393, #400 addressing #386, #389

* Improve `keep_units()` helper for more general usage scenarios;
  #394 @d-morrison addressing #392

* Add `ud_convert()` to convert units of a vector; #399 @dlebauer addressing #398

* Fix `scale_units` for upcoming version of ggplot2; #401

# version 0.8-5

* avoid -Wformat-security warning on CRAN

# version 0.8-4

* Identical unit division and multiplication will now respect
  `units_options(simplify = FALSE)` reverting a change from #310; #355
  @billdenney

* Fix `scale_units` when both `unit` and `trans` are specified; #357

# version 0.8-3

* Remove tolerance from comparisons with logical operators, restoring behavior
  changed in previous release; #353 addressing #351

# version 0.8-2

* Names are preserved when doing unit conversions; #305 @billdenney

* Identical units will always divide (`/`) and allow integer division (`%/%`).
  And, inverse units will always be able to multiply; #310 @billdenney

* Compare units via `ud_compare()`, fixing inconsistent results for aliases
  and symbols; #339, #346, #347

* Fix `units<-()` to treat an empty unit the same as `NULL`; #332

* New `as.data.frame()` method for `mixed_units`; #309

* Use short paths for database loading on Windows to fix UTF-16 issues; #342

* Add example in the docs about reversing a ggplot2 units scale; #343

* Force storage mode to double; #344 addressing #324

* Fix units in transformed axis; #323

* Consider unitless as radians in trigonometric functions; #328

# version 0.8-1

* fix `%/%` and `%%` if arguments have different units; #313

* fix multiplier parsing for `exp(log(x))` operations; #321

* fix specification of secondary axes with `scale_units`; #326

# version 0.8-0

* enhance unit mapping for newly installed units; #290

* remove deprecations: `install_symbolic_unit`, `remove_symbolic_unit`,
  `install_conversion_constant`, `install_conversion_offset`; #290

* fix multipliers for round trip log-exp operations; #292

* integrate `ggplot2` scales (previously in the `ggforce` package) to
  automatically print axes with units; #294 addressing #164

* fix `all.equal.units` for non-units `current`

* fix zero power; #285

* fix `unique.units` to support arrays and matrices, implement methods for
  `duplicated` and `anyDuplicated`

* fix plot labels with spaces; #298 addressing #297

* always add units to labels, including user-provided ones; as part of #298

* new symbols/names with a percentage character are not allowed due to an
  upstream bug; #289

# version 0.7-2

* enhance `pillar` integration; #273, #275, #280 @krlmlr

* new `unique` method for `units` and `mixed_units` objects; #283 addressing
  #277 @lewinfox

# version 0.7-1

* allow longer units grouping; #270 addressing #269 @bart1

* fix regression in `set_units` method for `mixed_units` to ensure that
  ordering is preserved; #272 addressing #271

# version 0.7-0

* add `load_units_xml` to enable database reloading as well as loading
  user-provided unit systems; #254 addressing #243, #244

* add `install_unit` and `remove_unit` for adding/removing custom user-defined
  symbols or names, with optional mapping to existing units;
  `install_symbolic_unit`, `remove_symbolic_unit`, `install_conversion_constant`,
  `install_conversion_offset` are deprecated; #261 addressing #89

* add `keep_units`, a helper to apply functions that do not preserve units;
  #255 addressing #252

* fix `as_units("")`, which is now equivalent to `unitless`; #199

* fix plot axes for `plot.formula` and `plot.data.frame`; #213

* fix arithmetic for powers above 1 and below -1; #264

* improve arithmetic of logarithms; #249

* export `ud_are_convertible`; #263 addressing #258 @cregouby

* remove deprecations: `as.units`, `as_cf`, `make_unit`, `parse_unit`; #259

* remove deprecated pre-computed `ud_units` database; #259

# version 0.6-7

* port `isFALSE` to fix regression in old R versions; #230 addressing #229

* fix replacement operation for `units` objects; #233 addressing #232

* fix compatibility with dplyr 1.0; #247 addressing #239

# version 0.6-6

* prettier `str` print for units and mixed units; #228 addressing #227

* add compatibility with upcoming tibble v3.0.0; #225

# version 0.6-5

* skip test on CRAN to avoid issues with strict latin1 environments

# version 0.6-4

* fix support for weights with units in `weighted.mean`; #205

* invalid names for new units now trigger a proper error message; #209 addressing #208

* fix issues in strict latin1 environments; #202

# version 0.6-3

* improve platform dependent encodings handling; #183

* don't force `as.numeric` when unnecessary; #182 addressing #181

* fix valgrind issues on CRAN and tidy up tests; #193 addressing #192

* new method `drop_units` for data frames; #191 addressing #187

# version 0.6-2

* fix support for logarithms and decibels; #177 addressing #176
* add delayed S3 registration mechanism for R >= 3.6.0

# version 0.6-1

* vectors with mixed units are now supported; #145

* `NA` values for units now trigger a proper error message; #163

# version 0.6-0

* print units as [unit] more consistently, e.g. for single unit and in data.frames; #132

* improve printing of unitless units; provide option to print something else than 1; #150

* fix printing unitless in labels when `negative_power` is `TRUE`; #133

* `install_symbolic_unit` now adds a dimensionless unit, integrated in the units system, meaning that prefixes on it work as well; #71

* `install_conversion_constant` and `install_conversion_offset` now install a new unit that is a function of an existing udunits unit.; #71, #84

* unit simplification can now be user-controlled by `units_options`; #89

* `set_units(15, mg/kg)` is now no longer simplified to 1e-9 unitless; #89

* directly uses the udunits2 C library; drop dependence on R package `udunits2`, fixing R package `udunits2` memory leaks; #135

* drops `%*%`, no longer gives warning when loading

# version 0.5-1

# version 0.5-0

* deal with trigonometric functions for units degree; return units rad on inverse trigonometric functions.

* Unit creation has been significantly refactored. `units<-` now accepts strings
or quoted language objects on the right hand side, powered by new S3 methods for
`as_units`. All valid unit symbols and unit names recognized by package 'udunits2' are 
now accepted. New user facing function `make_units()` (plural s) is also
provided. See `?as_units` for details. @t-kalinowski

* new functions `valid_udunits()` and `valid_udunits_prefixes()` generate tidy
dataframes listing all the valid unit names, symbols, and prefixes recognized by
udunits. @t-kalinowski

* new function `install_symbolic_unit()` for adding custom, user-defined units. 
@t-kalinowski

* `make_unit` and `parse_unit` (singular unit) have been deprecated, please use 
`as_units` instead.

* `ud_units` is no longer necessary and is soft-deprecated, and may be removed
in a future release.

* add `%*%` as an S3 generic; #54 

* add `%%` and `%/%` to `Ops.units`

* support unary + and - ; #56

* add `seq` method for `units`, converting units to those of the first argument

* Deprecate `as.dt` for `as_difftime`, `as.units` for `as_units` and `as_cf` for `deparse_unit`

# version 0.4-6

* add `all.equal` method for `units`; #51

* add `deparse_unit` to replace `as_cf`

* add calender/time conversions between `udunits` time units like `minutes from 1900-0-0`, and R's `POSIXct` and `Date`

* add `as_units` to replace `as.units`

* rename `as.dt` to `as_difftime`

# version 0.4-5

* add support for user-defined unit conversion; #31

* allow for 1/n integer powers, as in `set_units(1:10, m^-2) ^ 0.5`; #29

* properly set log units after log transform; #33

* `sin`, `cos` and `tan` no longer complain when units is `rad`, and return `unitless`; #40 

* now allow for `set_units(1:3, "°C")` and also `set_units(1:3, "degree_Celsius")` by resolving names to symbols first; #43

* `set_units(x)` with `x` numeric sets units to `unitless`; #41

# version 0.4-4

* fix a result units bug when multiplying or dividing units vectors of different length, #34

* add a `rep` method for `units` vectors

# version 0.4-3

* support for `set_units(1:10, m)` which does not require to declare or define, `m` (`m` is resolved automatically from `ud_units`)
