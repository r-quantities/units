# Define or remove units

Installing new symbols and/or names allows them to be used in
`as_units`, `make_units` and `set_units`. Optionally, a relationship can
be defined between such symbols/names and existing ones (see details and
examples).

## Usage

``` r
install_unit(symbol = character(0), def = character(0),
  name = character(0), override = FALSE)

remove_unit(symbol = character(0), name = character(0))
```

## Arguments

- symbol:

  a vector of symbols to be installed/removed.

- def:

  either

  - an empty definition, which defines a new base unit;

  - `"unitless"`, which defines a new dimensionless unit;

  - a relationship with existing units (see details for the syntax).

- name:

  a vector of names to be installed/removed.

- override:

  logical; if `TRUE`, symbols and names that are read as a different
  unit in the units database are redefined (see details).

## Details

At least one symbol or name is expected, but multiple symbols and/or
names can be installed (and thus mapped to the same unit) or removed at
the same time. If `def` resolves to a unit that already has a symbol
(resp. name), the new symbols (resp. names) are installed as aliases:
they can be used as input, but the unit keeps its own symbol (resp.
name) for output. Otherwise, the first symbol and the first name become
those of the unit.

An installation either succeeds as a whole or leaves the system
unchanged: if any symbol or name is already read as a different unit,
nothing is installed. Note that UDUNITS-2 reads an identifier by name
(regardless of case), then by symbol, and then by removing a prefix, so
a new symbol or name also collides with names or symbols of the other
kind, with prefixed units (e.g., `"km"`), and, for names, with symbols
that differ only in case (e.g., a name `"KG"` would shadow `"kg"`).
Removing a symbol or name only undoes what `install_unit` did for it;
symbols and names from the units database, or from anywhere else, are
left untouched with a warning.

To redefine a symbol or name from the database on purpose, use
`override = TRUE`: the database mappings that give it another meaning
are set aside (and reported with a message), and `remove_unit` puts them
back. The new meaning also applies to prefixed forms (e.g., redefining
`"gal"` redefines `"kgal"`), and to existing `units` objects that use
the identifier, so it is best done at the start of a session.
Identifiers installed by `install_unit` cannot be overridden, but must
be removed first, and other identifiers that a new name would shadow are
still refused. As names are matched regardless of case, overriding a
symbol also sets aside a database name spelled the same in any letter
case (e.g., overriding the symbol `"gal"` makes `"Gal"` unavailable
until it is removed); override the name instead to redefine every
spelling.

The `def` argument enables arbitrary relationships with existing units
using UDUNITS-2 syntax:

|  |  |  |  |
|----|----|----|----|
| **String Type** | **Using Names** | **Using Symbols** | **Comment** |
| Simple | meter | m |  |
| Raised | meter^2 | m2 | higher precedence than multiplying or dividing |
| Product | newton meter | N.m |  |
| Quotient | meter per second | m/s |  |
| Scaled | 60 second | 60 s |  |
| Prefixed | kilometer | km |  |
| Offset | kelvin from 273.15 | K @ 273.15 | lower precedence than multiplying or dividing |
| Logarithmic | lg(re milliwatt) | lg(re mW) | "lg" is base 10, "ln" is base e, and "lb" is base 2 |
| Grouped | (5 meter)/(30 second) | (5 m)/(30 s) |  |

The above may be combined, e.g., `"0.1 lg(re m/(5 s)^2) @ 50"`. You may
also look at the `<def>` elements in the units database to see examples
of string unit specifications.

## Examples

``` r
# define a fortnight
install_unit("fn", "2 week", "fortnight")
year <- as_units("year")
set_units(year, fn)        # by symbol
#> 26.08873 [fn]
set_units(year, fortnight) # by name
#> 26.08873 [fn]
# clean up
remove_unit("fn", "fortnight")

# working with currencies
install_unit("dollar")
install_unit("euro", "1.22 dollar")
install_unit("yen", "0.0079 euro")
set_units(as_units("dollar"), yen)
#> 103.756 [yen]
# clean up
remove_unit(c("dollar", "euro", "yen"))

# an example from microbiology
cfu_symbols <- c("CFU", "cfu")
cfu_names <- c("colony_forming_unit", "ColonyFormingUnit")
install_unit("cell")
install_unit(cfu_symbols, "3.4 cell", cfu_names)
cell <- set_units(2.5e5, cell)
vol <- set_units(500, ul)
set_units(cell/vol, "cfu/ml")
#> 147058.8 [CFU/ml]
set_units(cell/vol, "CFU/ml")
#> 147058.8 [CFU/ml]
set_units(cell/vol, "colony_forming_unit/ml")
#> 147058.8 [CFU/ml]
set_units(cell/vol, "ColonyFormingUnit/ml")
#> 147058.8 [CFU/ml]
# clean up
remove_unit(c("cell", cfu_symbols), cfu_names)

# redefine "gal" (in the database, the unit of acceleration cm/s^2)
install_unit("gal", "1 gallon", override = TRUE)
#> redefined symbol "gal" (was 0.01 meter·second⁻²; the name "gal" is set aside, in any letter case)
set_units(set_units(1, gal), L)
#> 3.785412 [L]
# clean up: "gal" is cm/s^2 again
remove_unit("gal")
set_units(set_units(1, gal), cm/s^2)
#> 1 [cm/s^2]
```
