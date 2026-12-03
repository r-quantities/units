# List-based mixed_units: benchmark and investigation guide

This is the entry point to the full experimental archive. It separates final
implementation/evidence from earlier prototypes and intermediate measurements.
The smaller PR-facing documentation will be prepared during the agreed cleanup;
no investigation is removed by this reorganization.

## Current outcome

The implementation keeps list-of-scalar-units storage and the public API.
Structural discovery and scalar reconstruction use the existing Rcpp dependency;
ordinary R methods retain arithmetic/conversion policy. Unsupported shapes and
metadata retain existing paths. Arithmetic groups by actual operand-unit pairs;
dropping units uses full classification, with an N<16 bypass and K<=N/2 gate.
Arithmetic retains its existing reuse gate after the short-input investigation.

Validation is complete: package suites/checks on R 4.5/R 4.6, all 231 compatibility
cases with no optional skips, matching 306-workload results in all four full runs,
and 166 reverse dependencies attempted with no new failure traced to the change.
Package/revdep failures, warnings and skips remain documented; this is not a
claim of universal compatibility or that every dependency's check is clean.

The latest full comparison finds large few-unit gains: at 10,000 elements/eight
types, approximately 171x scaling, 134x addition, 32x construction, 11x conversion
and 61x dropping. It also retains regressions. Telemetry detected macOS background
CPU work despite user idleness, so that comparison is not interference-free.
The many-type shuffled multiplication case has almost no pair reuse and remains
an unfavorable complete-operation result. Controlled follow-ups with the daemon
paused show sensitivity to accumulated heap/GC state: an explicit full collection
narrows the first-call gap, but costs seconds itself. No forced GC was added to
production. The user agreed to document this extreme case as a limitation and
stop deeper investigation for this PR. No uniform overhead bound is claimed.

## Start here

1. [Latest full comparison](final-comparison-20261203/README.md): final implementation,
   complete-call timing/allocation/GC tables, individual runs and background-CPU caveat.
2. [Final reverse-dependency validation](../../revdep/list-optimization/final-20261203/README.md):
   165 bulk comparisons plus EmissV, main/candidate follow-ups, existing failures and skips.
3. [Patch-review fixes](review-fixes/README.md): delegation regressions fixed,
   final package/compatibility checks, testthat 3.0.0 workaround and conversion overhead.
4. [Context-preserving multiplication diagnostic](multiplication-context/README.md),
   then [full-GC intervention](gc-intervention/README.md): why earlier fallback
   selection does not explain the large penalty, and what the collection intervention
   establishes without identifying the exact mechanism. Both studies are complete.
5. [Maintainer reply draft](../../maintainer-reply-draft.md): the proposed GitHub
   response, including the final validation result and concise performance caveats.

The full comparison uses main d01bffe and candidate 5648f334. Final revdep checks
use frozen candidate 742f045, whose production code/tests match that benchmark
candidate; intervening changes are documentation/evidence. Follow-ups use the
same installed benchmark libraries. Each report identifies its own source and
reference version: do not multiply speedups across studies or present older
prototype measurements as final-candidate results.

## Investigation index

“Integrated” identifies an implementation milestone, not a promise that its
original timings describe the current package. Read each report's revision and
limitations. Earlier unfavorable/interrupted observations are preserved separately.

| Study | Question / finding | Implementation status |
|---|---|---|
| [Baseline](baseline/README.md), [commit controls](baseline/commit-comparison/README.md) | Establish unchanged-main timings and assess intervening commits | Baseline only |
| [Unit discovery](baseline/unit-discovery/README.md) | Compare R/native discovery; structural hashing chosen | Prototype foundation |
| [Structural arithmetic](structural-arithmetic/README.md) | Batch ordinary operations by unit pair | Integrated |
| [Reconstruction prototype](reconstruction-results/README.md) | Replace per-scalar R assembly with native assembly | Prototype |
| [Integrated reconstruction](reconstruction-integrated/README.md) | Validate installed native reconstruction and tradeoffs | Integrated |
| [Conversion](conversion-results/README.md) | Direct-list grouped conversion with ordinary-method delegation | Integrated; public constructor delegation later fixed |
| [Dropping units](drop-results/README.md) | Batch ordinary drop methods with eligibility guards | Integrated; initial prefix probe later removed |
| [Construction](constructor-results/README.md) | Share native scalar assembly without losing normalization | Integrated |
| [as_units.mixed_units](as-units-investigation/README.md) | Cost is in ordinary c.units; prototype changes dispatch shape | Read-only; separate-PR follow-up |
| [Cost/probing investigation](cost-investigation/README.md) | Preparation, grouping and fallback across sizes/distributions | Read-only; informed later dispatch decisions |
| [Earlier full comparison](full-comparison/README.md) | Whole-run gains/regressions before final fixes | Historical; known concurrent activity |
| [Isolated controls](isolated-slowdowns/README.md) | Many whole-run slowdowns do not reproduce in isolation | Read-only; no universal exoneration |
| [Drop dispatch](drop-dispatch/README.md) | Prefix probe misses late reuse; full classification recovers gains | Probe removed; short/reuse gates retained |
| [Arithmetic cutoffs](arithmetic-cutoffs/README.md) | Length alone loses profitable grouping on short inputs | Read-only; arithmetic gates unchanged |
| [Review fixes](review-fixes/README.md) | Remove extra drop policy and restore public constructor delegation | Integrated; base-R test helper retains old minimum |
| [Latest full comparison](final-comparison-20261203/README.md) | Measure final implementation with fixed runner/dependencies | Complete; background-CPU caveat |
| [Multiplication context](multiplication-context/README.md) | Bypassing preparation does not remove fallback penalty | Read-only; complete |
| [Full-GC intervention](gc-intervention/README.md) | Collection changes subsequent fallback speed, at a large upfront cost | Read-only; complete; no production GC change |

## Reproduction

Use separate installed libraries, the pinned dependencies and fresh sequential
processes. Performance measurements require stable mains power and an otherwise
idle machine; inspect system background activity as well as foreground apps.
Record power/memory/CPU observations and preserve interrupted attempts. Suspend
OS processes only with explicit user authorization and reliable restoration.
Compatibility/correctness checks do not require performance conditions.

### Compatibility runner and environment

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

Generated RDS reports must remain outside version control: use ignored output
directories or locations outside the repository. Never commit benchmark binaries.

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
