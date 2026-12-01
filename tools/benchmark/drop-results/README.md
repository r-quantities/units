# Grouped drop_units

The baseline is `631c2e633bc8058be76b74ec20414d16bcbb40af`: the previous optimized
version, including arithmetic, reconstruction and `set_units()` improvements.
This measures the additional drop-units change, not total gains over main.

## Implementation

`mixed_prepare()` extracts plain double scalars and groups structurally identical
units. Each group is reconstructed as an ordinary homogeneous `units` vector,
passed to the registered `drop_units.units()` method, and assigned into a numeric
result. Names are restored exactly. Native code does not implement a separate
unit-stripping policy. Tests override the ordinary method with unit-dependent
value changes to verify that its policy affects the grouped path.

Small lists (fewer than 16 elements) keep `sapply()` directly. Other unsupported
shapes, enriched elements, unexpected method results and diagnostics also retain
that path. This preserves integer/complex payloads, inner names, arrays, NULL
handling and scalar simplification. Empty input remains a list, possibly with
empty names, rather than becoming numeric(0). Quantities keeps its existing
behavior; this is not a new promise about errors metadata after simplification.

An exploratory version prepared whole vectors before testing reuse. It increased
an all-distinct workload from 18.93 to 23.69 ms. Those initial, single-session
results remain in `initial-*.csv`; they are not the balanced final experiment.

The final implementation probes at most 256 elements first. If more than 98% of
the probe's units are distinct, it declines the optimization. Otherwise it checks
the full dictionary and requires at least two elements per group on average.
These are eligibility heuristics, not agreed performance acceptance thresholds.
The probe may miss a speedup when units repeat only later in the vector. This
changes performance eligibility, never the result. A misleading prefix can still
lead to full preparation followed by fallback; there is no uniform overhead bound.
No pointer cache is used and
no new native code or dependency is introduced.

## Balanced timings

`drop-controls.R` used separate installed libraries, the pinned dependencies and
fresh baseline/candidate/candidate/baseline sessions, without concurrent checks
or builds. The table shows means of two session medians; `timings.csv` retains
individual medians, measured allocation, iteration counts and GC. All captured
benchmark outputs are identical across the four sessions.

| Workload | Elements | Types | Baseline ms | Candidate ms | Baseline/candidate |
| --- | ---: | ---: | ---: | ---: | ---: |
| Scalar | 1 | 1 | 0.01393 | 0.01439 | 0.97x |
| Small | 10 | 8 | 0.08540 | 0.08583 | 0.99x |
| Boundary | 16 | 8 | 0.13206 | 0.09590 | 1.38x |
| Medium | 100 | 8 | 0.79276 | 0.11392 | 6.96x |
| Few units | 10,000 | 8 | 85.214 | 2.257 | 37.75x |
| Many units | 10,000 | 2,000 | 97.431 | 30.621 | 3.18x |
| All distinct, fallback | 2,000 | 2,000 | 22.292 | 21.444 | 1.04x |
| Nearly distinct, fallback | 2,000 | 1,999 | 24.848 | 18.712 | 1.33x |
| Late reuse, fallback | 10,000 | 2,000 | 90.896 | 109.366 | 0.83x |
| Quantities, fallback | 100 | 2 | 1.652 | 1.791 | 0.92x |

The fallback rows are not algorithmic speedup claims: they execute the original
`sapply()` after eligibility checks. Their timing variability includes favorable
as well as unfavorable results. Late reuse deliberately places distinct units
first, then repeats one unit, demonstrating a missed batching opportunity.

Focused balanced fresh-session repeats (`fallback-repeat.csv`) give:

| Workload | Baseline ms | Candidate ms | Difference |
| --- | ---: | ---: | ---: |
| Late reuse | 85.362 | 85.512 | +0.150 ms / 0.18% |
| Quantities | 1.585 | 1.590 | +0.006 ms / 0.37% |

These repeats do not erase the unfavorable sequence timings. Performance depends
on workload/measurement history; do not claim uniformly negligible overhead.

Measured allocation increases: for 10,000 elements it goes from 371,312 bytes to
618,560 bytes with eight types and 614,032 bytes with 2,000 types. The fast path
uses extra vectors and dictionaries to avoid thousands of R method calls. Raw GC
counts and iteration counts are retained; vector-allocation bytes do not capture
all small-object traffic. Zero-byte records for small workloads are profiler
observations, not proof of zero allocation.

## Validation and reproduction

- All 215 compatibility cases match the exact baseline on R 4.5 and R 4.6 without
  skips. The runner retains all previous cases and adds empty/named input, unusual
  elements, non-double payloads and quantities extraction cases.
- Full package tests pass on both platforms. Regression tests cover method
  delegation, input immutability, names, unsupported results, diagnostic replay,
  metadata fallback and the conservative probe's missed opportunities.
- Package checks have no errors or notes: the host retains the three known warnings
  (compiler flag and two unbuilt-vignette warnings); Linux retains the two known
  unbuilt-vignette warnings. NISTunits and measurements remain unavailable in the
  host check.
- Released quantities 0.2.4 passes a full check against this candidate on R 4.6,
  with no errors, warnings or notes.
- The earlier 166-package reverse-dependency run predates this change. Repeat the
  broader check before a PR once the remaining optimizations are settled.

Run from the repository root with separately installed baseline/candidate builds:

```sh
Rscript --vanilla tools/benchmark/drop-controls.R LIBRARY DEPS OUTPUT_PREFIX
Rscript --vanilla tools/benchmark/drop-controls.R LIBRARY DEPS OUTPUT_PREFIX late-reuse
Rscript --vanilla tools/benchmark/drop-controls.R LIBRARY DEPS OUTPUT_PREFIX quantities
```

Run builds sequentially in balanced order. `sessions.txt` and `source-hashes.csv`
identify the environment and sources. Raw RDS observations are under ignored
`raw/` and `/tmp/units-drop/`; no RDS results are committed.
