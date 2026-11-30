# Structural hashing plus list-based arithmetic

This first implementation keeps list storage and batches `*`, `/`, `+`, `-`,
`==` and `!=` by identical symbolic-unit pairs. The native helper uses structural
hashing without a pointer cache. All unit arithmetic and conversion policies
remain in the existing ordinary `units` methods.

## Controlled whole-operation performance

The focused control ran unchanged main `d01bffe` and the final candidate in four
fresh R sessions, sequentially in baseline/candidate/candidate/baseline order,
using the same pinned dependencies, fixtures and runner. Each entry below is the
median of two session medians, including GC iterations. Positive overhead means
the candidate is slower; speedup is baseline time divided by candidate time.

| 10,000 elements, 8 unit types | Baseline ms | Candidate ms | Speedup |
| --- | ---: | ---: | ---: |
| Scale | 519.560 | 24.046 | 21.6x |
| Add, with conversion | 554.246 | 33.334 | 16.6x |
| Multiply shuffled unit pairs | 466.546 | 27.042 | 17.3x |
| Equality | 445.283 | 5.850 | 76.1x |

| 10,000 elements, 2,000 unit types | Baseline ms | Candidate ms | Result |
| --- | ---: | ---: | ---: |
| Scale | 549.425 | 185.247 | 3.0x faster |
| Add, matched convertible pairs | 904.901 | 269.442 | 3.4x faster |
| Equality | 796.312 | 153.218 | 5.2x faster |
| Multiply almost-unique pairs | 517.236 | 537.769 | 4.0% overhead |

The almost-unique case uses the element-wise fallback after discovering the pair
groups. Its overhead is the eligibility/grouping probe. A pilot without the reuse
guard was substantially slower for this case. The conservative guard now requires
at least two elements per unit pair on average before batching.

Ten-element, eight-unit fixtures also fall back. Their candidate timings are
0.387–0.502 ms versus 0.361–0.475 ms: approximately 6–7% overhead, or 25–28
microseconds per invocation. Scalar/scalar calls skip preparation. These remaining
small/sparse overheads are a tuning opportunity, not hidden by the large-vector
speedups. The slicing control fluctuates despite unchanged slicing code; these
local timings are exploratory, not guarantees or precise estimates of tiny effects.

All 15 focused workload results matched across all four sessions.

## Broader matrix

The unchanged expanded runner completed all 306 workloads across 11 scenarios.
All saved diagnostic results match the baseline exactly, including types, values,
units, names and other captured attributes. The full matrix includes both operand
orders, subtraction, division, equality/inequality, known and unknown missing
elements, quantities, small vectors, basic list operations and many unit types.

The full-matrix timings show roughly 21–30x gains for the scaling, addition and
shuffled multiplication workloads, and 97–107x comparison speedups with eight unit
types. They also show substantial variation in unchanged
workloads and some fallbacks: for example, sparse 2,000-unit multiplication appears
74% slower there, versus 4% in the fresh-session controls. Consequently, use the
controls above to assess that overhead; the broad matrix is useful for coverage
and context, not as a precise attribution of every timing difference.

Quantities continues through the original element-wise path. Its full-matrix
shuffled multiplication was 9.03 s versus 9.10 s in the baseline for 100 elements.
No enriched-element batching or uncertainty propagation was introduced.

The full matrix was measured before a one-line C API cleanup, replacing the
non-public `IS_S4_OBJECT()` query with public `Rf_isS4()`. Its recorded source
hashes are preserved. The focused controls, final compatibility comparison and
package check use the cleaned final implementation. The full-matrix C++ source
can be reproduced from the final file by that single substitution; its hash was
verified. Both queries classify the ordinary S3 scalars in these fixtures the
same way. No arithmetic or grouping algorithm changed in that cleanup.

## Implementation and limits

- `src/mixed.cpp`: validate ordinary double-valued unit scalars, extract numeric
  values, and return structural IDs, representative indices and unit metadata.
  Length-prefixed numerator/denominator terms avoid separator collisions. The
  dictionary and all IDs exist only for that call; there is no persistent state.
- `R/mixed.R`: group positions by operand-unit IDs, call ordinary operators on
  homogeneous vectors, and reconstruct scalar list elements. Comparisons return
  ordinary logical vectors. Existing naming and recycling behavior is retained.
- Errors, subclasses, extra metadata, unit scalars stored as integers, inner scalar names,
  irregular recycling, NULL elements and other unsupported shapes use the old
  method. Known-unit numeric NA values can be batched.
- If a grouped call signals a warning/message, errors, or returns an unsupported
  result shape, its speculative result is discarded and the original method is
  replayed to preserve diagnostics. No copied compatibility/conversion rules
  were added to mixed arithmetic, and `Ops.units` is unchanged.
- Subsetting, replacement, concatenation, construction, conversion, `as_units()`,
  `drop_units()`, `all.equal()` and vctrs integration are unchanged.

A separate component probe on 10,000 elements measured native preparation at
1.92 ms, scalar reconstruction with one common unit at 17.81 ms, and complete
eight-unit scaling at 38.75 ms in that probe session. These are separately timed
measurements, not additive components; the reconstruction probe uses one unit,
and GC behavior differs. They nevertheless show that scalar construction deserves
attention before assuming a pointer cache is the next major whole-operation gain.
The probe can be reproduced in the candidate environment with:

```r
set.seed(42)
x <- mixed_units(runif(10000), rep(c("m", "s", "kg", "L", paste0("m^", 2:5)), length.out = 10000))
v <- as.numeric(x)
u <- units(x[[1]])
bench::mark(
  prepare = units:::mixed_prepare(unclass(x)),
  rebuild = units:::.as.mixed_units(lapply(v, units:::.as.units, value = u)),
  scale = x * 2,
  min_time = .2, min_iterations = 20, max_iterations = 1000,
  check = FALSE, filter_gc = FALSE
)
```

## Validation

- Full package test suite passed: 980 passing expectations, no failures or skips.
- All 163 compatibility records match the saved main baseline, including warning
  and error text, types, names and quantities identity-sharing relationships.
  No optional-dependency skips occurred.
- The 306 full-matrix diagnostic results match the baseline exactly.
- Focused regression tests cover structural collisions and independent objects,
  unsupported scalar/unit metadata, recycling and names, NA/NaN/Inf, matrices,
  NULL elements, sparse fallback, ordinary method overrides and warning replay.
- Released quantities/errors are tested explicitly and declared in Suggests.
- Final `R CMD check --no-manual --no-build-vignettes` has no errors or notes.
  Its three warnings are the R-header compiler warning about
  `-Wfixed-enum-extension` and two warnings for unbuilt vignettes, also documented
  in the previous baseline checks. Examples, compiled-code checks and tests pass.

A full CRAN reverse-dependency check has not been run for this experiment; that
remains necessary before proposing the change for release.

## Reproduction and artifacts

Install main and the working candidate into separate libraries, restore the
existing benchmark environment, and run the full matrix using the parent
instructions. For the focused controls, use the same dependency library and fresh
prefixes, running sequentially in baseline/candidate/candidate/baseline order:

```sh
Rscript --vanilla tools/benchmark/arithmetic-controls.R "$selected_library" \
  "$dependency_library" "$output_prefix"
```

The candidate is based on `bdc3c76` plus the working-tree changes in `R/mixed.R`,
`src/mixed.cpp` and generated Rcpp wrappers. Input storage is still a list.
Source hashes distinguish the timed full-matrix prototype from the final API
cleanup. Raw RDS reports remain under the ignored `../results/` directory.
Profiler allocation estimates do not capture every small R allocation or C++
container allocation and should not be read as peak/retained memory.

- [Focused session timings](controls-timings.csv)
- [Focused aggregate comparison](controls-summary.csv)
- [Focused sessions](controls-sessions.txt)
- [Full-matrix candidate timings](candidate-timings.csv)
- [Full baseline/candidate comparison](comparison.csv)
- [Candidate retained input sizes](candidate-sizes.csv)
- [Full-matrix session](candidate-session.txt)
- [Component probe](stages.csv)
- [Final package check](package-check.txt)
- [Full-matrix source hashes](source-hashes.csv)
- [Final source hashes](final-source-hashes.csv)
