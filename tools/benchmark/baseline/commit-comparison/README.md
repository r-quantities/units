# Effect of the four intervening commits

The controlled comparison shows no substantial performance change in the tested
core mixed-units workloads. Differences for construction, conversion, scaling,
addition, pairwise multiplication, dropping units and coercion range from -1.8%
to +4.1%. Two sessions per commit do not establish equivalence or resolve small
effects; these are exploratory local measurements.

## Controlled comparison

Both commits were installed from Git archives and tested with the **original**
benchmark, unchanged, using today's pinned dependencies and the same R, compiler,
UDUNITS installation and machine. Four fresh R sessions ran sequentially in order
old, new, new, old. Each original workload uses five iterations with GC included.
The table shows the median of the two session medians, in milliseconds. Positive
changes mean the newer commit was slower.

| Workload | Old, 2 units | New, 2 units | Change | Old, 8 units | New, 8 units | Change |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Construct | 17.983 | 17.927 | -0.3% | 17.986 | 18.728 | +4.1% |
| Convert | 70.345 | 70.643 | +0.4% | 75.079 | 73.739 | -1.8% |
| Scale | 517.889 | 516.428 | -0.3% | 525.096 | 528.867 | +0.7% |
| Add | 582.770 | 580.295 | -0.4% | 620.364 | 637.751 | +2.8% |
| Multiply shuffled pairs | 520.942 | 517.037 | -0.7% | 441.533 | 446.546 | +1.1% |
| Drop units | 89.213 | 90.254 | +1.2% | 85.311 | 86.360 | +1.2% |
| As units | 406.451 | 413.235 | +1.7% | 414.108 | 419.733 | +1.4% |

Basic list operations have larger percentage fluctuations at tiny absolute costs.
For example, two-unit concatenation changed from 0.125 to 0.159 ms (+27%), but
eight-unit concatenation changed from 0.109 to 0.106 ms (-3%). All operations and
the ranges across sessions are included in the CSVs; the table above is not the
entire result set.

All 32 decoded workload results and retained object sizes matched across all four
sessions. Allocation estimates also remain available per session. These checks
do not imply full API compatibility, especially for deliberately changed custom
unit installation/removal behavior.

## Why the historical tables differ more

The historical baseline and the expanded baseline do not isolate the commits:
the runner, fixture seed, scenario order, sampling strategy, loaded namespaces,
dependency versions and macOS version differ. The expanded runner also retains
different diagnostic objects between workloads. Consequently, timing differences
between those two tables cannot be assigned to source changes alone.

For example, historical versus expanded eight-unit construction is 19.351 versus
66.219 ms (3.42x), while the controlled commit comparison is 17.986 versus
18.728 ms (1.04x). Historical versus expanded eight-unit `drop_units()` is 90.346
versus 194.691 ms (2.15x), while the controlled comparison is 85.311 versus
86.360 ms (1.01x). The large historical shifts are not reproduced when the
benchmark setup is held fixed. This experiment does not identify which setup
difference caused each shift.

## Source changes

Old: `a823fef46d92ee4e1b2e2fa28ddf4c19d67cefb6`.
New: `d01bffe2afbb8a3b48ded76963fdc0d463eda0bc`.

- `ecbaa91`: adjust `str.units()` spacing, including support for R >= 4.7.
- `3652916`: rework custom-unit installation and removal.
- `2129d28`: reject shadowed identifiers and support explicit database overrides.
- `d01bffe`: update reverse-dependency records.

`R/mixed.R`, `R/arith.R`, `R/conversion.R`, `R/make_units.R`, `R/udunits.R`
and `R/symbolic_units.R` are unchanged between these commits. The change in
`R/misc.R` is confined to `str.units()`. The C++ changes move unit-system globals
into a shared namespace and add the custom-unit registry and its cleanup, without
changing the ordinary conversion/comparison algorithms. The benchmark does not
call `str()`, `install_unit()` or `remove_unit()`.

## Artifacts and reproduction

- [All 128 session/workload timings](timings.csv)
- [Aggregate medians, changes and session ranges](summary.csv)
- [Historical versus expanded tables, for context](historical-vs-expanded.csv)
- [Sessions, commit identifiers and runner/dependency hashes](sessions.txt)

The unchanged runner can be recovered with:

```sh
git show a684d22cee7bc43cd7bb0de564b0378a1996f2ec:tools/benchmark/mixed.R > /tmp/original-mixed.R
```

Build each source commit into a separate library as described in the parent
benchmark instructions. Run the following with each selected library and a fresh
prefix, in old/new/new/old order:

```sh
Rscript --vanilla /tmp/original-mixed.R "$selected_library" "$output_prefix" "$dependency_library"
```

Raw RDS outputs are in the ignored `../../results/commit-comparison/` directory.
