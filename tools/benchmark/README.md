# Mixed-units compatibility experiment

The separate [unit-discovery study](baseline/unit-discovery/README.md) compares
pure-R and temporary native prototypes without changing package implementation.
The [structural-arithmetic experiment](structural-arithmetic/README.md) records
the first package implementation, whole-operation results and validation.
The [reconstruction experiment](reconstruction-results/README.md) benchmarks a
native scalar constructor without changing package sources.
The [integrated reconstruction](reconstruction-integrated/README.md) records its
package integration, validation and installed before/after controls.
The [conversion rewrite](conversion-results/README.md) records direct-list
assembly, structural preparation, native reconstruction and fallback caveats.
The [drop-units rewrite](drop-results/README.md) records grouped ordinary-method
delegation and conservative fallback tradeoffs.
The [shared constructor reconstruction](constructor-results/README.md) retains
normalization and public numeric-method delegation while using native assembly.
The [as_units investigation](as-units-investigation/README.md) profiles the existing
concatenation path and records an exploratory prototype without package changes.
The compatibility runner now contains 231 cases, including expanded conversion,
drop-units and constructor coverage.

`mixed-compatibility.R` records public behavior without changing package code.
Run the **same runner** in separate R sessions against installations of unchanged
`main` and the candidate. Its first argument must be the library containing the
intended `units` installation; it verifies that this installation was loaded.

Restore the dedicated dependency environment, then select its library explicitly.
Run these commands from the repository root (with `renv` installed):

```sh
Rscript --vanilla tools/benchmark/environment/restore.R
dependency_library="$(Rscript --vanilla -e 'cat(renv::paths$library(project="tools/benchmark/environment"))')"
Rscript --vanilla tools/benchmark/mixed-compatibility.R /tmp/lib-main /tmp/main-compatibility.rds \
  "--deps=$dependency_library" --require-optional
Rscript --vanilla tools/benchmark/mixed-compatibility.R /tmp/lib-candidate /tmp/candidate-compatibility.rds \
  /tmp/main-compatibility.rds "--deps=$dependency_library" --require-optional
```

Install the baseline and candidate builds of `units` into `/tmp/lib-main` and
`/tmp/lib-candidate` first. Both runs use the same released quantities/errors and
other dependencies pinned in `environment/renv.lock`. The selected build library
precedes the dependency library, whose released `units` is only a dependency
installation and is never the version under test. Package versions and paths are
recorded in each report. Use the same R version and dependency library for both runs.

The nested environment has its own activation file; the package root is not
activated. Its installed library is ignored by Git. `renv::restore()` reproduces
the lockfile; to deliberately update dependencies, load this environment, install
the desired releases, and call `renv::snapshot(type = "all")`. Review and commit
the lockfile change. This environment also includes `bench` and `lobstr` for the
subsequent timing benchmark.

The candidate run exits with status 1 on any difference. It saves its report
before comparing, so failures remain inspectable. Different runner cases or
schema versions require a new baseline. Use distinct baseline and output files.

Each case starts with fresh fixtures. The report retains the returned R object,
including its classes, attributes, names and underlying type. Warnings, messages
and errors retain their condition classes and text. Comparisons use `identical()`;
they do not normalize away storage, diagnostics or numeric differences. The one
exception is errors-package identity tokens: ID environments are replaced
with traversal-order identifiers and their finalizer flags for comparison, retaining sharing relationships
within each case. Raw objects remain unchanged in the saved reports. Expected
baseline errors are observations, not runner failures. Printed differences show
both object structures; the saved reports retain the complete objects.

Coverage includes construction and conversion, list access and iteration,
replacement with numbers/NA/NULL, concatenation, recycling, arithmetic in both
operand orders, matrix and ordinary-units operands, missing elements, summaries,
equality, data-frame integration, and quantities with per-element errors.
Persistence cases operate on baseline objects deserialized in the candidate
process. Session information and the loaded package path accompany each report.

`dplyr`, `quantities` and `errors` are optional runner dependencies. Missing
dependencies produce explicit `skip` records and an incomplete-coverage message.
Matching skips do not constitute successful integration validation. Install the
same dependency versions in both environments before claiming complete coverage.
`--require-optional` exits with status 2 if any cases were skipped (status 1 takes
precedence when comparison differences are found).
No tidyr cases are currently included. The runner is not a reverse-dependency
check, and the finite case list is not a claim of overall compatibility.

Generated RDS reports belong outside the repository; local RDS files and the
`results/` directory are ignored.

## Performance benchmark

The recorded unchanged-main measurements are in the [baseline summary](baseline/README.md).

`mixed.R` requires quantities/errors, bench and lobstr; it fails if they are
unavailable. Run from the repository root, using the same dependency library as
the compatibility runner:

```sh
Rscript --vanilla tools/benchmark/mixed.R /tmp/lib-main \
  tools/benchmark/results/main "$dependency_library" \
  d01bffe2afbb8a3b48ded76963fdc0d463eda0bc
```

Build the baseline from an archive of the supplied commit into its own library,
and the candidate into a separate library. The commit argument is provenance
supplied by the caller, not inferred from the installed package version. Verify
that it matches the source you installed. Record candidate changes as well as
its commit if benchmarking an uncommitted working tree. Do not run baseline and
candidate benchmarks concurrently.

For example, to build the exact baseline without changing the working tree:

```sh
baseline_dir="$(mktemp -d)"
mkdir -p "$baseline_dir/source" "$baseline_dir/library"
git archive d01bffe2afbb8a3b48ded76963fdc0d463eda0bc | tar -x -C "$baseline_dir/source"
R_LIBS_USER="$dependency_library" R CMD INSTALL \
  --library="$baseline_dir/library" "$baseline_dir/source"
Rscript --vanilla tools/benchmark/mixed.R "$baseline_dir/library" \
  tools/benchmark/results/main "$dependency_library" \
  d01bffe2afbb8a3b48ded76963fdc0d463eda0bc
```

The selected scenarios are:

| Scenario | Elements | Distinct units |
| --- | ---: | ---: |
| Empty | 0 | 0 |
| Scalar | 1 | 1 |
| Small | 10 | 2, 8 |
| Medium | 100 | 2, 8 |
| Large | 10,000 | 1, 2, 8, 2,000 |
| Quantities with errors | 100 | 2 |

Fixtures are balanced and shuffled with a fixed seed. Actual symbolic unit counts
are asserted and actual matched/shuffled pair counts are recorded. The 2,000-unit
case uses products of m, s, kg and L with exponents from 0 to 6; conversion targets
use cm, min, g and mL. These are genuinely distinct symbolic products, with bounded
unit complexity. Results also depend on unit complexity, not just group count.

Workloads cover construction, conversion, arithmetic and comparisons, half-vector
subsetting, concatenation, repetition, replacement, duplicate detection,
`drop_units()` and `as_units()`. Scalar extraction and subsetting are measured
individually and in loops of 100 operations. Replacement loops start with a local
copy of the input and perform 100 assignments, retaining the normal copy costs.
The quantities scenario includes arithmetic, conversion, coercion and basic list
operations. Known-unit NA and unknown-unit NULL elements have separate arithmetic
workloads. Empty conversions that currently error remain in compatibility checks.
`as_units()` always uses a separate convertible m/cm fixture, regardless of the
main fixture's unit count; its groups column is intentionally unspecified.
Construction always measures plain numeric input, including in the quantities
scenario. All fixtures and replacement values are prepared outside timing.

Every arithmetic and construction workload, plus ordinary mixed conversion, is checked against its element-wise
reference before timing. `--check-only` runs the fixtures/checks without timing.
The RDS diagnostic results preserve types, values, units, uncertainty values and
other attributes, omitting errors identity tokens. Use the compatibility runner
for those identity relationships and full diagnostics. Candidate diagnostic
results can be compared with `identical(readRDS(...), readRDS(...))`; this finite
workload comparison is not overall API compatibility.

Timing uses `bench::mark()` with a 0.2-second target, at least five iterations and
at most 2,000. Slow operations may exceed the target; very cheap operations may
hit the iteration cap first. GC iterations are included. CSVs record medians,
iteration and GC counts, allocation per invocation, and time per operation for
loops. Retained object size is measured separately with lobstr. Allocation figures
are profiler estimates, not retained or peak memory, and can undercount small
allocations. Microsecond results include function-call/loop overhead and should
be interpreted with their absolute costs, not only ratios.

Each run writes `-timings.csv`, `-sizes.csv`, `-checks.rds` and `-session.txt`.
Timings are checkpointed after each workload; the other files and the final
completion message distinguish a finished run. Metadata includes the supplied
source commit, runner and lockfile hashes, UTC timestamps and session versions.
Use a fresh output prefix for each run to avoid confusing old metadata with an
interrupted rerun. The groups field on missing-value workloads describes the
original source fixture before elements were replaced with missing values.
Compact baseline CSVs and session metadata may be retained in `baseline/`;
generated RDS reports are never committed.


### Preparation, grouping, fallback and probing

[The cost investigation](cost-investigation/README.md) decomposes current methods
and compares prefix, spaced, random and stratified samples across vector lengths,
frequency distributions, orderings and joint operand pairs. It includes guarded
whole-operation controls, diagnostic replay, quantities history/registry controls,
and a bounded collision-free sampling proposal. Production heuristics are
unchanged. See its methods for sequential reproduction and explicit model limits.

The [practical priorities after review](cost-investigation/README.md#practical-priorities-after-review-2026-12-02)
focus on removing unnecessary probes, recovering missed grouping gains and
keeping cheap gates where always grouping regresses. Sophisticated probing is
optional follow-up; no heuristic changes were implemented.

The [full integrated comparison](full-comparison/README.md) is complete against
unchanged main `d01bffe` and candidate `1597949`: four fresh balanced runs,
306 matching workload results per run, and 231 matching compatibility cases
without skips. Earlier sleep/power-interrupted attempts remain archived and
excluded. The report retains large gains and substantial slower cells, including
many-type unknown-NULL scaling and shuffled multiplication that need follow-up.


The [isolated slowdown follow-up](isolated-slowdowns/README.md) tests 50 selected
cells in 200 fresh processes, without rerunning the full benchmark. The largest
shuffled-multiplication, as_units and list-access penalties do not reproduce in
isolation; small arithmetic overhead and a smaller medium-eight multiplication
penalty persist. Original unfavorable full-run results remain unchanged.

The [small drop-dispatch experiment](drop-dispatch/README.md) tests a simple N/K
rule, retained reuse gating and the cost of full preparation discarded on fallback.

The [small arithmetic length-cutoff investigation](arithmetic-cutoffs/README.md)
compares complete grouped/element-wise calls on short inputs and an empty/scalar
bypass prototype. It supports retaining current arithmetic gates rather than
adding a blanket larger cutoff; no package implementation changed.

[Patch-review fixes](review-fixes/README.md) records restored arithmetic and
constructor delegation, the base-R test binding helper retaining testthat 3.0.0,
final package/compatibility/quantities checks and focused conversion overhead.

The [prepared full-GC intervention](gc-intervention/README.md) compares matched
main/candidate runs with and without an explicit collection, retaining first-call
and collection costs separately. Measurement remains queued for idle mains power.
