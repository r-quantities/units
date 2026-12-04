# List-based mixed_units: benchmarks and validation

This directory contains the reproducible workload/compatibility runners and the
final evidence for the list-based optimization. The implementation retains list
storage and ordinary units method delegation, using native structural discovery
and scalar reconstruction. Unsupported metadata/shapes use existing paths.

## Results and limitations

The [latest complete comparison](final-comparison-20261203/README.md) uses unchanged
main d01bffe and candidate 5648f334 in four sequential fresh sessions. At 10,000
values/eight recurring types it measures approximately 171x scaling, 134x addition,
32x construction, 11x conversion and 61x dropping. All 306 saved workload results
agree across runs; all 231 compatibility cases agree without optional skips.

These are complete-call observations, with an important caveat: telemetry detected
uneven macOS background CPU work despite user idleness. No uniform overhead bound
is claimed. Short calls can pay extra dispatch costs; highly diverse pairs can
pay preparation costs before fallback. Unfavorable measurements and individual
runs remain in the tables.

The [compact diagnostic evidence](diagnostics/README.md) documents the extreme
10,000-value/9,994-unit-pair multiplication penalty and subsequent controlled
experiments. An explicit full GC narrows the gap but costs seconds itself. This
supports sensitivity to accumulated heap/GC state without identifying the precise
mechanism. No forced GC or additional heuristic was added to production, and
further investigation of this extreme case is outside this PR's agreed scope.

[Final reverse-dependency validation](../../revdep/list-optimization/final-20261203/README.md)
covers 166 packages with no new failure traced to the optimization. Existing
failures, infrastructure problems and skipped tests remain coverage limitations.
Package suites pass on R 4.5/R 4.6; checks have no errors/notes and only recorded
pre-existing compiler/unbuilt-vignette warnings. These finite checks are not a
claim of universal compatibility.

[Package validation](validation.md) records the version matrix, expectation counts,
known warnings and old-testthat build limitation.

## Reproduction

Run commands from the repository root. Restore the isolated dependency environment:

```sh
Rscript --vanilla tools/benchmark/environment/restore.R
dependency_library="$(Rscript --vanilla -e 'cat(renv::paths$library(project="tools/benchmark/environment"))')"
```

The nested renv environment pins quantities/errors, bench, lobstr and other
benchmark dependencies. The package root is not activated. Install exact source
revisions into separate libraries; the selected library must precede the shared
dependency library. The source commit argument is caller-supplied provenance,
not inferred from a package version. For example:

```sh
baseline_dir="$(mktemp -d)"
mkdir -p "$baseline_dir/source" "$baseline_dir/library"
git archive d01bffe2afbb8a3b48ded76963fdc0d463eda0bc | tar -x -C "$baseline_dir/source"
R_LIBS_USER="$dependency_library" R CMD INSTALL \
  --library="$baseline_dir/library" "$baseline_dir/source"
```

Build the candidate the same way using its intended commit. Do not compare
different dependency libraries/R versions, or silently substitute a dirty source
tree. Run the balanced sequence into a fresh ignored or external output directory:

```sh
caffeinate -i sh tools/benchmark/run-comparison.sh \
  MAIN_LIBRARY CANDIDATE_LIBRARY "$dependency_library" /tmp/units-comparison \
  MAIN_COMMIT CANDIDATE_COMMIT
```

`caffeinate` is a macOS convenience, not a requirement on other platforms. The
launcher first checks compatibility, waits 45 seconds for setup activity to settle,
then measures main/candidate/candidate/main in fresh sequential R sessions and
writes summaries automatically. It refuses to overwrite an attempt with a STARTED
marker. Keep interrupted attempts and restart in fresh processes, especially for
quantities arithmetic: resuming midway changes dependency/process history.

Use stable mains power, prevent sleep, leave the machine otherwise idle, and check
system background activity. On macOS, the launcher refuses battery power. With
python3 available it records lightweight telemetry; unavailable platform commands
are recorded as errors, not evidence of stable conditions. Telemetry can be disabled
with BENCHMARK_TELEMETRY=0, in which case that limitation is recorded. Do not suspend
OS services without explicit permission and reliable restoration. CPU sampling is
coarse and cannot rule out brief disturbances or thermal effects. Power/sleep
settings are never permanently changed by the runner. Do not run checks/builds or
other benchmarks concurrently with performance measurements.

For one session or correctness-only evaluation:

```sh
Rscript --vanilla tools/benchmark/mixed.R LIBRARY /tmp/run-prefix \
  "$dependency_library" SOURCE_COMMIT
Rscript --vanilla tools/benchmark/mixed.R LIBRARY /tmp/check-prefix \
  "$dependency_library" SOURCE_COMMIT --check-only
```

`--check-only` executes fixtures/results/references without bench timing. Individual
sessions write timings, retained sizes, decoded results and session metadata.
Summarize four complete prefixes with:

```sh
Rscript --vanilla tools/benchmark/summarize.R RAW_DIRECTORY NEW_SUMMARY_DIRECTORY
```

The summarizer checks 306 observations per session, fixture order/counts and
runner/lockfile hashes, and retains all slower cells. RDS outputs must remain
outside version control; ignored results/raw directories or external locations
are appropriate. No benchmark binary results are committed.

## Coverage and interpretation

| Scenario | Elements | Distinct types |
|---|---:|---:|
| Empty/scalar | 0 / 1 | 0 / 1 |
| Small | 10 | 2, 8 |
| Medium | 100 | 2, 8 |
| Large | 10,000 | 1, 2, 8, 2,000 |
| Quantities/errors | 100 | 2 |

Fixtures use a fixed seed, balanced/shuffled labels and actual matched/shuffled
unit-pair counts. The many-type fixture uses compound units with bounded exponents;
complexity matters as well as group count. Separate investigations of skewed and
stacked distributions are available in the archive below.

Workloads include arithmetic/comparisons in both operand orders, construction,
conversion, concatenation, repetition, subsetting, replacement, duplicate detection,
coercion, drop_units and as_units.mixed_units. Scalar access/replacement also run
in loops of 100. Known-unit NA and unknown-unit NULL have distinct workloads.
The as_units fixture is separately convertible m/cm input regardless of the main
scenario's dimensions. Constructors use plain numeric input even in the quantities
scenario. Fixtures and references are outside the measured expressions.

bench::mark uses min_time=.2, min_iterations=5, max_iterations=2000, filter_gc=FALSE.
Slow operations can exceed the target; cheap calls can hit the iteration cap.
GC iterations are included. Allocation is profiler-visible allocation, not peak or
retained memory; lobstr retained sizes are separate. Report absolute times and
per-operation loop costs as well as ratios. Two process observations per version
are not confidence intervals. Do not add phase medians or multiply speedups from
different experiments into a new whole-operation claim.

## Compatibility

```sh
Rscript --vanilla tools/benchmark/mixed-compatibility.R MAIN_LIBRARY /tmp/main.rds \
  "--deps=$dependency_library" --require-optional
Rscript --vanilla tools/benchmark/mixed-compatibility.R CANDIDATE_LIBRARY /tmp/candidate.rds \
  /tmp/main.rds "--deps=$dependency_library" --require-optional
```

The runner verifies the selected installation. It compares values, types, classes,
attributes, names and captured diagnostics, and loads main-serialized fixtures in
the candidate process. Recognized errors identity environments are normalized only
by traversal-order sharing tokens and finalizer flags; raw observations are retained.
Expected baseline errors are cases, not test-runner failures. Schema/case-list
changes require regenerating a baseline. Missing optional dplyr/quantities/errors
produce explicit skips; --require-optional rejects incomplete coverage.
The finite comparison is not a reverse-dependency check or proof of all API behavior.

## Archive and deferred work

The complete investigations and maintainer reply are preserved at the pushed
[archive tag](https://github.com/niklhart/units/tree/mixed-units-list-investigation-2026-12-03).
Earlier prototypes, component sweeps, disturbed/interrupted comparisons and detailed
GC diagnostic machinery were removed from the PR's final contents, not from that
archive or the local ignored raw outputs. Unfavorable final observations are retained.

A [separate ordinary-concatenation opportunity](https://github.com/niklhart/units/blob/mixed-units-list-investigation-2026-12-03/tools/benchmark/as-units-investigation/README.md)
remains: profiling as_units.mixed_units() placed nearly all of a 10,000-element,
eight-compatible-type fixture's approximately 0.59-second runtime in c.units.
An exploratory grouping prototype changes argument shape before dispatch and is
not a production-compatible optimization. Investigate guarded improvements inside
shared ordinary c.units in a separate PR. Its delegation and mixed-list concatenation
are unchanged here. Vctrs integration is also separate work.
