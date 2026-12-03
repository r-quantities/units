Thanks for suggesting that I first optimize the existing list representation. That turned out to be the right direction: large whole-column gains are possible while keeping the list of scalar `units` objects and the existing public API. A representation change does not seem necessary for the recurring-unit workloads.

This also addresses an important weakness of my dictionary-based proposal. Subsetting, concatenation, replacement and the other basic list operations retain their existing implementations. They no longer need to copy, synchronize or validate an attached dictionary. The optimization is confined to the expensive operations, without changing how mixed objects are stored or requiring a migration for saved objects.

The approach is to replace repeated element-wise calls with homogeneous grouped calls: one call per unit type, or per operand-unit pair for arithmetic, followed by reconstruction in the original order. Structural unit discovery and scalar reconstruction run in C++, using the existing Rcpp dependency. Group partitioning and calls to ordinary methods remain in R; the native helpers contain no arithmetic, conversion or simplification policy. Temporary dictionaries exist only within a call.

Batching is conservative: unsupported element shapes or metadata retain the original path, and arithmetic falls back when unit pairs are insufficiently reused. Dropping units also retains an early short-vector fallback.

The latest complete comparison against unchanged main used separate installed libraries, pinned dependencies and four fresh sessions in main/candidate/candidate/main order. For 10,000 elements with eight recurring unit types, the complete-operation measurements were:[^conditions]

| Operation | Main | List-based optimization | Speedup |
|---|---:|---:|---:|
| Multiply by a scalar | 579 ms | 3.4 ms | about 171x |
| Addition | 772 ms | 5.75 ms | about 134x |
| Construction | 40.5 ms | 1.25 ms | about 32x |
| `set_units()` conversion | 61.8 ms | 5.46 ms | about 11x |
| `drop_units()` | 144 ms | 2.37 ms | about 61x |

These are whole-operation gains, not products of component speedups. The expanded benchmark also covers empty/scalar/small inputs, many distinct units, actual unit-pair counts, both operand orders, missing elements, quantities fallback, and repeated access/replacement. Gains depend on reuse: short arithmetic calls incur additional dispatch costs, and highly diverse inputs can pay for preparation before falling back. Empty arithmetic calls added roughly two microseconds in this comparison. I have retained unfavorable results and run-to-run ranges, including variable basic-operation timings and a substantial slowdown in the extreme shuffled-unit-pair case.[^many-pairs] I would not claim a uniform maximum-overhead bound from these measurements.

The implementation keeps the dependency direction and extension behavior you requested:

- Grouped arithmetic calls the ordinary operators and `Ops.units`, without copying the “both operands” guard. Conversion uses ordinary conversion methods and the public mixed-unit constructor. Method-override regression tests check that changes in these methods affect the optimized paths too.
- `as_units.mixed_units()` retains its `c.units` delegation, and equality checking retains ordinary `all.equal.units` policy. `Ops.units` needs no knowledge of mixed storage or emulation of base dispatch warnings.
- Elements carrying errors, subclasses or other unsupported metadata retain the existing paths. Released quantities/errors work unchanged, including your `errors::set_errors()` and `parse_quantities()` examples; no coordinated release or new runtime dependency is required.
- Bare-number/NA replacement, unknown-unit NULL elements, names, serialization and other-class operands retain main's behavior. Compatibility checks include the previously divergent cases and `mean`, `var`, `scale` and `lm`; keeping list storage avoids exposing raw mixed measurements as a numeric vector.

The package suite passes on R 4.5 and R 4.6. All 231 compatibility cases match unchanged main, including diagnostics, attributes and errors identity-sharing, with no optional compatibility skips. All 306 saved workload results agree across the four benchmark sessions. Package checks have no errors or notes and only the documented pre-existing warnings; the released quantities check is clean. The original testthat minimum is retained.

The final-candidate reverse-dependency validation is also complete: 165 bulk comparisons against released CRAN units, plus a separate EmissV check, cover the same 166-package scope. Seven paired follow-ups against unchanged main include quantities, constructive, hydraulics and ECOTOXr. No new failure was traced to this optimization. Quantities, hydraulics and EmissV check cleanly; constructive and ECOTOXr have identical failures on main and candidate. The two candidate-only bulk flags were resolved in isolation: PKbioanalysis's shared database-lock error disappeared, and WISP.data's unit-registration failure reproduced on main. Existing failures, infrastructure issues and skipped tests—including ECOTOXr's database-dependent tests—remain documented as coverage limitations.

I also investigated `as_units.mixed_units()`, which combines compatible mixed elements into one homogeneous `units` vector. It passes the scalar elements to ordinary `c.units`; profiling a 10,000-element/eight-compatible-type fixture placed nearly all of its approximately 0.59-second runtime there, in per-argument checks and conversions. There is potential for grouping inside shared ordinary `c.units`, but compressing arguments before dispatch changes what registered methods receive. I have therefore left this for a separate PR, preserving the current delegation. This follow-up concerns ordinary units concatenation; basic mixed-list concatenation is unchanged. vctrs integration is also outside this PR.

The evidence includes reproducible runners, dependency versions, timing/allocation/GC tables and reverse-dependency reports. No benchmark RDS files are included in this branch's history.

[^conditions]: The latest full comparison uses main `d01bffe` and candidate `5648f334`, including the final delegation and drop-dispatch fixes. The machine was on stable mains power and left idle, but telemetry detected uneven macOS `mediaanalysisd` CPU activity. These measurements therefore support the scale of the gains, with that interference caveat; they are not an interference-free performance guarantee. Subsequent focused diagnostics temporarily paused and restored that process. The earlier concurrently disturbed runs remain archived separately.

[^many-pairs]: With 10,000 elements, 2,000 types per operand and shuffled labels, there are 9,994 distinct unit pairs: almost no batching opportunity. The latest full comparison measured multiplication at 485 ms on main versus 704 ms on the candidate (+45%). A separate context-preserving full-GC intervention narrowed the first-call gap from 486/813 ms to 476/494 ms. This supports sensitivity to accumulated heap/GC state, but does not identify its precise mechanism. The collection itself cost 2.6–2.9 seconds; it is a diagnostic observation, not a proposed production fix. The unfavorable timings and collection cost are retained, and I have deferred deeper investigation of this extreme case.
