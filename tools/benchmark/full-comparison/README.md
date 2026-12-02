# Full integrated candidate versus unchanged main

**Complete:** all four fresh-process runs finished, with 306 workloads each.
All saved decoded workload results agree across all four runs. The separate
231-case compatibility comparison also matches unchanged main, including
attributes, diagnostics and errors identity-sharing, with no optional skips.

This measures the current integrated package **before** changing the provisional
probing/reuse rules. The [practical priorities](../cost-investigation/README.md#practical-priorities-after-review-2026-12-02)
are documented separately. No package implementation or heuristics changed here.

## Large vectors: eight types

10,000 elements. Times are medians of the two per-run medians per version;
ratios are computed from those complete-operation measurements, not products of
component speedups.

| Operation | Main (ms) | Candidate (ms) | Main / candidate |
|---|---:|---:|---:|
| `scale` | 624.067 | 3.544 | 176.09x |
| `add` | 597.764 | 6.029 | 99.15x |
| `multiply_pairs` | 670.626 | 9.280 | 72.27x |
| `divide_pairs` | 1640.518 | 22.091 | 74.26x |
| `construct` | 29.392 | 1.377 | 21.34x |
| `convert` | 63.074 | 4.774 | 13.21x |
| `drop_units` | 131.076 | 2.335 | 56.15x |

## Large vectors: 2,000 types

10,000 elements, 2,000 matched pairs and 9,994 shuffled pairs. A ratio below one
means the candidate is slower.

| Operation | Main (ms) | Candidate (ms) | Main / candidate |
|---|---:|---:|---:|
| `scale` | 606.342 | 144.638 | 4.19x |
| `add` | 790.588 | 184.550 | 4.28x |
| `multiply_pairs` | 541.417 | 725.776 | 0.75x |
| `divide_pairs` | 23047.830 | 23281.130 | 0.99x |
| `construct` | 339.885 | 235.576 | 1.44x |
| `convert` | 1433.215 | 1002.832 | 1.43x |
| `drop_units` | 192.389 | 31.480 | 6.11x |

Few-type gains are substantial. Many-type gains depend on the operation, and
nearly distinct shuffled pairs retain the element-wise path. In particular,
shuffled multiplication is slower in both candidate observations; do not treat
this as uniformly negligible fallback overhead.

## Unfavorable observations and follow-up

| Workload | Main (ms) | Candidate (ms) | Change |
|---|---:|---:|---:|
| `large-2000/unknown_missing_scale` | 604.133 | 1126.280 | +86.4% |
| `large-2000/multiply_pairs` | 541.417 | 725.776 | +34.1% |
| `large-2000/as_units` | 570.363 | 736.176 | +29.1% |
| `medium-8/multiply_pairs` | 4.439 | 5.499 | +23.9% |
| `small-8/add` | 0.412 | 0.462 | +12.2% |
| `scalar/scale` | 0.054 | 0.057 | +6.1% |

The large-2000 unknown-NULL scaling and shuffled multiplication ranges do not
overlap across the two versions: these are important regression candidates that
need focused investigation before a PR. Unknown-NULL scaling was 535–673 ms on
main versus 1,120–1,133 ms on the candidate. Shuffled multiplication was
467–616 versus 717–735 ms. This full-run evidence does not establish their cause;
retain it rather than dismissing it because classification itself can be cheap.

A [first isolated diagnostic](null-scaling-diagnosis/README.md) for unknown-NULL
scaling does not reproduce its 86% full-run slowdown: public dispatch and literal
fallback are both about 0.58–0.61 seconds on equivalent fixtures. Native
preparation rejects the first NULL after allocating 120 KB; it performs no
grouped execution. The original observation remains valid, but its exact cause
requires profiling the preceding-workload/GC context rather than assuming an
intrinsic classification or multiplication regression.

`as_units()` is unchanged and remains the separate-PR concatenation opportunity.
Its large-2000 timing ranges overlap substantially (398–743 versus 722–751 ms),
so the +29% aggregate is not an isolated demonstration of a method-code change.
Small-many-type arithmetic also shows measurable overhead: the small-8 addition
increase is about 0.050 ms (+12.2%), and medium-8 shuffled multiplication adds
about 1.06 ms (+23.9%). No acceptance threshold has been assumed.

## Basic access, quantities and memory

On the eight-type large fixture, scalar `[[` extraction was 0.369 microseconds
for both versions. Repeated replacement on the 2,000-type fixture was about
0.703 versus 0.707 microseconds per assignment. All basic-operation cells,
including unfavorable nanosecond/microsecond differences, remain in the CSVs;
these examples do not assert identical performance for every operation.

Released quantities/errors remain on metadata-preserving fallbacks. Their saved
results match main. Bulk quantities timings include a +2.8% scalar-left scaling
observation and +4.8% division observation, with overlapping run ranges. These
are process-history-sensitive measurements, not evidence of grouped uncertainty
arithmetic or uniformly negligible overhead. See [all quantities cells](quantities.csv)
and the [dependency-state investigation](../cost-investigation/README.md).

Speed does not imply less measured allocation. For large-2000 dropping, profiled
allocation rises from 371,312 to 613,992 bytes per call despite the speedup.
Retained fixture size is 1,764,864 versus 1,765,256 bytes at eight types, and
2,769,992 versus 2,881,936 bytes at 2,000 types (+111,944 bytes, about 4%). The
list representation is unchanged; do not call its memory footprint identical.
Allocation profiling can undercount small allocations and excludes parts of the
native heap. GC counts and allocation data are retained per run.

## Isolated follow-up

[The 50-case isolated controls](../isolated-slowdowns/README.md) do not reproduce
the large shuffled-multiplication, as_units or list-access penalties. A smaller
medium-eight multiplication penalty and empty/scalar/small-many-type arithmetic
overhead persist. The earlier full-run observations above remain unchanged;
absence in isolation is not proof that context-dependent costs are resolved.

## Interpretation and scope

The integrated optimizations already deliver large gains with few unit types,
while the observed slow fallback/many-pair cells deserve attention before adding
more probing machinery. The full comparison does not fix or validate the
heuristic changes proposed by the earlier cost investigation. It also does not
replace package checks or the broader reverse-dependency rerun required before a
PR; no new package source changes were made in this task.

There are two observations per version. The reported minimum/maximum envelopes
are observed ranges, **not confidence intervals**. A finite decoded workload
comparison plus the compatibility runner is not proof of overall compatibility.

## Complete evidence

- [All 306 comparisons, absolute/relative costs and repeat ranges](comparison.csv)
- [All four timing runs, including allocation, iterations and GC](all-runs.csv)
- [Every slower aggregate cell](slower-cells.csv)
- [Quantities workloads](quantities.csv)
- [Retained object sizes](sizes.csv)
- [Validation summary](validation.txt)
- [Main 1](main-1-session.txt), [candidate 1](candidate-1-session.txt),
  [candidate 2](candidate-2-session.txt), [main 2](main-2-session.txt) provenance

Raw RDS observations, logs, manifests and interrupted attempts remain in ignored
`raw/`. No RDS results are committed.

## Source and execution

- Unchanged main: `d01bffe2afbb8a3b48ded76963fdc0d463eda0bc`, verified against
  remote origin/main on 2026-12-02.
- Candidate: `15979491ccff0a871ba9b6c6035676537bfe63ba`, installed from an exact
  Git archive in a separate library; subsequent changes are tooling/docs only.
- Same R 4.5.2/macOS arm64, pinned dependencies, unchanged runner, fixtures and
  sampling throughout. Sequential main/candidate/candidate/main order.
- The successful sequence ran on 2026-12-02 from 12:17 to 13:28 CET, with a
  temporary idle-sleep assertion. Earlier interrupted attempts are excluded.
  The power log records no sleep/wake event during the actual measurement window;
  the 12:17:06 wake occurred before the first run started at 12:17:34.

## Interrupted attempts

A second attempt was stopped before another planned power change at 12:14 CET,
after 286 baseline workload checkpoints. It is preserved in
`raw/paused-before-power-change/` and excluded as an incomplete run. The later
12:17 restart produced the complete four-run comparison above.

### Initial sleep interruption

The host entered clamshell sleep on battery at 11:37:13 CET on 2026-12-02,
with maintenance wakes before full wake on AC at 11:44:31. This overlapped the
first baseline's quantities timings and the start of the first candidate.
That completed baseline and the candidate's partial checkpoints are preserved
in ignored `raw/sleep-interrupted/`, with an explicit exclusion record. They
are excluded from the primary comparison because of the recorded environment
interruption, not because of their numerical results.

The initial driver was stopped before its remaining runs. A replacement full
main/candidate/candidate/main sequence starts from fresh processes on AC power,
using a temporary `caffeinate -i` assertion against idle system sleep. It does
not change permanent power settings or prevent explicit lid closure. Existing
compatibility observations were unaffected; the replacement driver also records
its own compatibility checks. All source versions and benchmark settings remain
unchanged.

## Reproduction

Restore the pinned environment and install exact source archives as described in
the [benchmark guide](../README.md). From the repository root:

```sh
sh tools/benchmark/full-comparison/run.sh MAIN_LIBRARY CANDIDATE_LIBRARY \
  DEPENDENCY_LIBRARY tools/benchmark/full-comparison/raw \
  d01bffe2afbb8a3b48ded76963fdc0d463eda0bc \
  15979491ccff0a871ba9b6c6035676537bfe63ba
```

The unmodified runner uses a 0.2-second target, at least five iterations and a
2,000-iteration cap, including GC. Expensive ordinary arithmetic can substantially
exceed that target. Checkpoints and complete outputs remain in ignored `raw/`;
RDS observations are never committed. The source-built installation logs are
preserved there too. No package implementation changes are made by this driver.

Released errors 0.4.5 accumulates process-history costs in uncertainty arithmetic.
All complete runs preserve the same scenario/workload order and source fixture
checks. Retain the full quantities observations and iteration counts. Inspect
matched histories and fresh-process repeats before interpreting differences as
classifier overhead; fresh input objects and GC alone do not reset that state.

