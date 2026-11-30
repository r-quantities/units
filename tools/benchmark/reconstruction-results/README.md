# Native scalar-result reconstruction

These are historical prototype measurements. The helper is now integrated into
the package; see the [integration validation](../reconstruction-integrated/README.md).
The benchmark setup uses the installed helper when available, with the original
sourceCpp prototype retained for older versions.

The prototype removes per-scalar R calls from reconstruction while preserving the
list-of-units representation. It gives large additional gains when arithmetic has
few unit groups. Many-unit results are smaller and less consistent.

This experiment changes **no package source or installed files**. The prototype
is in `tools/benchmark/reconstruction.cpp`, compiled into a temporary sourceCpp
library. A benchmark-only setup replaces one call inside `.mixed_ops_grouped` in
the current R process. Both variants use the same installed structural-arithmetic
implementation, unit methods, eligibility rules and sparse-group fallback.

## Reconstruction alone

Each call receives plain values and already computed symbolic-unit metadata and
returns the same plain list as `lapply(values, .as.units, value = unit)`.
Medians include garbage collection:

| Scalars per call | R reconstruction ms | Native ms | Speedup |
| --- | ---: | ---: | ---: |
| 1 | 0.00234 | 0.00037 | 6.3x |
| 5 | 0.00804 | 0.00049 | 16.3x |
| 100 | 0.1380 | 0.00377 | 36.6x |
| 1,250 | 1.7588 | 0.04260 | 41.3x |
| 10,000 | 25.2517 | 0.34612 | 73.0x |
| 100,000 | 263.3943 | 5.32756 | 49.4x |

The 1,250-scalar case approximates a group in a 10,000-element, eight-unit vector;
the five-scalar case approximates a group with 2,000 unit types. These component
speedups must not be read as complete-operation speedups.

The helper allocates one fresh scalar for each value, copies its payload without
coercing the type, and attaches the supplied units and the ordinary `units` class.
Unit metadata is shared, as it is in the R constructor. Outer names are preserved.
It performs no arithmetic, conversion or symbolic simplification. Destination
assignment (`out[i] <- ...`) still happens in R once per group; native scattering
into the complete output list was not needed for these gains.

## Complete operations

Four fresh R sessions ran sequentially in R/native/native/R order, using the
existing `arithmetic-controls.R` fixtures, seed and pinned dependencies. Both
variants were byte-compiled and loaded the same prototype DLL before timing.
The only changed expression was:

```r
# Existing R reconstruction
lapply(drop_units(result), .as.units, value = units(result))
# Prototype
reconstruct_native(drop_units(result), units(result))
```

`drop_units()` and `units()` remain ordinary R generic calls. The setup asserts
that exactly one matching expression was replaced. The constructor prototype
handles the current ordinary scalar shape; it is not a replacement for arbitrary
class or unit-conversion methods.

Medians below are the median of two session medians, in milliseconds. These
compare against **already grouped structural arithmetic**, not the original
element-wise implementation on main.

| 10,000 elements, 8 types | R reconstruction | Native reconstruction | Additional speedup |
| --- | ---: | ---: | ---: |
| Scale | 24.899 | 3.499 | 7.1x |
| Add | 33.612 | 5.804 | 5.8x |
| Multiply shuffled pairs | 26.389 | 10.211 | 2.6x |
| Equality, no reconstruction | 5.492 | 5.341 | 1.03x |

The larger multiplication workload has up to 64 unit pairs, hence more ordinary
operator calls. Arithmetic and group bookkeeping now account for more of its
runtime. Equality is a negative control: it never calls the reconstruction helper.

## Many units and remaining uncertainty

| 10,000 elements, 2,000 types | R reconstruction ms | Native ms | Additional speedup |
| --- | ---: | ---: | ---: |
| Scale | 172.270 | 185.970 | 0.93x (8% slower) |
| Add | 230.494 | 207.875 | 1.11x |
| Multiply almost-unique pairs, fallback | 538.901 | 513.840 | 1.05x |
| Equality, no reconstruction | 170.674 | 159.922 | 1.07x |

The unfavorable scaling result is retained. A targeted repeat used identical
operands for both grouped functions within one session, ten iterations per block
in R/native/native/R order, with GC before each block and GC iterations retained.
It used seed 42 and a separately generated balanced fixture, not the exact fixture
from the fresh-session controls. This gave:

| Targeted many-unit repeat | R ms | Native ms | Additional speedup |
| --- | ---: | ---: | ---: |
| Scale | 200.938 | 160.690 | 1.25x |
| Add | 235.919 | 222.635 | 1.06x |

Thus the scaling regression was not reproduced in that repeat, but a stable
many-unit gain has not been established either. With 2,000 groups, dispatch and
unit operations dominate, and allocation/GC timing matters. Almost-unique pairs
use the existing fallback, so the helper is not called; differences there, in
equality, and in slicing show timing/context variation rather than reconstruction
benefits. Ten-element, eight-type inputs also fall back and changed by less than
1% on the arithmetic controls.

The few-unit gains are large and consistent enough to warrant integration behind
the existing result-shape guard. The many-unit behavior should be checked again
when integrating; this benchmark does not justify a universal speedup claim.

## Validation

- All 15 saved control results match across all four sessions, including values,
  unit metadata, class and names.
- All 163 compatibility records match the saved main baseline with the prototype
  active, including diagnostics and quantities identity-sharing relationships.
  No optional-dependency skips occurred.
- The package test suite passes with the prototype active and `NOT_CRAN=true`.
  The script also verifies that the replacement remains active after the tests.
- Component checks cover doubles, integers, logicals, complex values, NA/NaN/Inf,
  names, empty vectors, NULL units and additional attributes on the supplied unit.
- Unsupported value attributes/classes and matrices are rejected, rather than
  silently losing their metadata. Existing grouped arithmetic would fall back.
- A forced-GC (`gctorture(TRUE)`) check passed. Mutating one output scalar does not
  mutate its siblings or the supplied metadata; input serialization is unchanged.

The prototype uses public R allocation and attribute-setting APIs and allocates
independent scalar payloads. It does not add pointer caching, modify discovery,
change error propagation or attach a dictionary to mixed vectors.

## Reproduction

From the repository root, with the benchmark dependency environment restored and
the structural-arithmetic candidate installed in `selected_library`:

```sh
Rscript --vanilla tools/benchmark/reconstruction.R "$selected_library" \
  "$dependency_library" tools/benchmark/results/reconstruction-components
```

For each whole-operation session, use a fresh output prefix and set mode to `r`
or `native`. Run sequentially in R/native/native/R order:

```sh
UNITS_RECONSTRUCTION="$mode" Rscript --vanilla -e '
  a <- commandArgs(TRUE)
  .libPaths(c(a[1], a[2], .libPaths()))
  library(units)
  source("tools/benchmark/reconstruction-setup.R")
  invisible(setup_reconstruction(Sys.getenv("UNITS_RECONSTRUCTION")))
  source("tools/benchmark/arithmetic-controls.R")
' "$selected_library" "$dependency_library" "$output_prefix"
```

Use `reconstruction-repeat.R LIBRARY DEPS PREFIX` for the targeted many-unit
repeat. Setup is intended for one variant per fresh session; the targeted repeat
explicitly keeps both grouped functions for direct comparison. Compilation,
fixture generation and correctness checks are outside timing. Components target
0.2 seconds with 10–2,000 iterations; whole operations use the existing controls'
0.2-second target and 5–2,000 iterations. All include GC iterations.

Small R allocations are not completely captured by the allocation profiler;
identical reported allocation counts do not imply identical temporary allocation
work. These are exploratory local timings, not guarantees. No new package
dependency is introduced, and this helper has not been integrated into `R/` or
`src/`.

- [Component timings](components-timings.csv) and [session](components-session.txt)
- [Whole-operation timings](controls-timings.csv), [summary](controls-summary.csv)
  and [sessions](controls-sessions.txt)
- [Targeted repeat](repeat-timings.csv) and [session](repeat-session.txt)
- [Compatibility validation](compatibility.txt) and [test log](tests.txt)
- [Source hashes](source-hashes.csv)
