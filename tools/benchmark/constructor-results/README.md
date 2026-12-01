# Mixed-unit constructor reconstruction

Baseline: `f6722bb1dc376692122fabf0e35e460f28f8e683`, the previous optimized
version including arithmetic, conversion and dropping units. These are additional
construction gains, not a comparison with unchanged main.

## Design and scope

Inspection confirmed that the previous ordinary-units constructor already groups
its repeated label and reparses it only once per homogeneous input, not once per
scalar. That normalization can change symbolic metadata and invokes ordinary
`set_units.numeric` policy. Directly copying input metadata would bypass both.

The implemented change therefore leaves `mixed_units.units()` delegation to
`mixed_units.numeric()` unchanged. The numeric constructor retains its validation,
recycling, grouping, ordinary assignment, numeric coercion and name restoration.
Only the last scalar assembly changes: eligible plain atomic results go through
`mixed_reconstruct()` instead of per-element R `.as.units()` calls. Unsupported
results retain the original lapply. No C++ changes, dependencies, sampling or new
reuse cutoffs are introduced.

This common path accelerates both construction from ordinary units vectors and
numeric input with unit labels. It does not eliminate the text round-trip or the
label/grouping preparation, and it does not strip new metadata to obtain speed.
Released quantities keeps its public method dispatch and error identity sharing.
The previous behavior for matrices, empty input, extra attributes and non-double
units payloads is retained through the existing normalization path.

An initial experimental direct ordinary-units helper was discarded before timing
in favor of preserving public numeric-constructor delegation and one shared
construction path. Its validation output remains outside Git in
`/tmp/units-build/`; performance results below describe only the shared implementation.

## Balanced performance

Separate installed libraries, pinned dependencies, fresh sessions in
baseline/candidate/candidate/baseline order, without concurrent checks/builds.
Values are means of the two session medians; `timings.csv` retains individual
medians, measured allocation, iteration counts and GC.

| Workload | Elements | Unit types | Baseline ms | Candidate ms | Baseline/candidate |
| --- | ---: | ---: | ---: | ---: | ---: |
| Ordinary units, scalar | 1 | 1 | 0.09763 | 0.09681 | 1.01x |
| Ordinary units, small | 10 | 1 | 0.11430 | 0.09844 | 1.16x |
| Ordinary units, large | 10,000 | 1 | 23.405 | 0.814 | 28.75x |
| Ordinary units, named | 10,000 | 1 | 38.340 | 0.838 | 45.78x |
| Numeric, one label | 10,000 | 1 | 31.982 | 0.780 | 41.02x |
| Numeric, eight labels | 10,000 | 8 | 27.411 | 1.245 | 22.02x |
| Stacked blocks, allow_mixed=TRUE | 10,000 | 8 | 38.255 | 1.654 | 23.12x |
| 2,000 short ordinary-unit blocks | 10,000 | 2,000 | 421.177 | 345.224 | 1.22x |
| Released quantities | 100 | 1 | 9.732 | 9.270 | 1.05x |

The stacked workload calls ordinary `c.units(..., allow_mixed=TRUE)`. The many-block
workload converts 2,000 homogeneous vectors of length five; its cost includes all
constructor dispatch/normalization, not just native assembly. All benchmark
observations match the baseline, including types, names, attributes and errors
identity-sharing relationships, using the compatibility runner's existing token
normalization. Do not interpret the modest quantities difference as an established
optimization of uncertainty processing.

Measured allocation is equal for corresponding variants (1.263 MB for the large
ordinary-units case). This is a reduction in R call overhead, not a demonstrated
vector-allocation saving. The profiler does not capture all small-object traffic;
zero-byte small-workload records are not proof of zero allocation. Raw GC counts
and iteration counts remain in the CSV.

## Validation and reproduction

- All 231 compatibility cases match the exact baseline on R 4.5 and R 4.6 without
  skips. The additional cases cover normalization, names, empty/matrix input,
  integer/logical/complex units payloads, extra metadata and quantities construction.
- Full package tests pass on both platforms. New tests verify original input
  preservation, scalar mutation independence, normalization and public numeric
  constructor delegation, plus changes to registered ordinary assignment policy
  and diagnostic propagation through the normal construction path.
- An existing arithmetic allocation-count test now resets its spy after building
  the fixture: fixture construction legitimately uses the same native allocator.
- Package checks have no errors or notes and only the known warnings: three on
  the host (compiler flag and unbuilt vignettes), two on Linux (unbuilt vignettes).
  NISTunits and measurements remain unavailable in the host check.
- Released quantities 0.2.4 passes its R 4.6 reverse-dependency check with zero
  errors, warnings or notes. The broader 166-package run predates this change;
  repeat it before a PR after the follow-up work is settled.

From the repository root, with separately installed baseline/candidate builds:

```sh
Rscript --vanilla tools/benchmark/constructor-controls.R LIBRARY DEPS OUTPUT_PREFIX
```

Run comparisons sequentially in balanced order. `sessions.txt` and
`source-hashes.csv` identify the environment and sources. Raw RDS observations
are under ignored `raw/` and `/tmp/units-build/`; no RDS results are committed.
