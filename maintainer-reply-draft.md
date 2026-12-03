<!-- Working draft for the GitHub discussion; not ready to post.
Final-candidate broad reverse-dependency validation is running. Replace the
validation placeholder below after triage. The performance figures are from the
completed benchmark of candidate 1597949 against main d01bffe, before the final
drop-dispatch and delegation fixes; do not present them as final-candidate timings.
-->

Thanks for suggesting that I first optimize the existing list representation. I have now explored that route, and it looks like the right direction: substantial whole-column speedups are possible while keeping the list of scalar `units` objects and its public API. A representation change does not seem necessary to obtain most of the gains in the few-unit workloads.

The basic idea is to replace repeated element-wise calls with calls on homogeneous groups: one ordinary operation per unit type, or per pair of operand unit types for arithmetic. The results are then restored to their original positions as scalar `units` objects. This directly addresses a weakness of my previous dictionary-based proposal: subsetting and other basic operations no longer have to maintain or validate a new representation. Subsetting, concatenation, replacement and the other basic list operations retain their existing implementations, with no attached dictionary or cache to copy or synchronize. That removes the representation-related work that made those operations slower in the earlier design; measured timings still need to be assessed separately.

To make this worthwhile beyond a simple R prototype, structural unit discovery and scalar-result reconstruction run in C++, using the package's existing Rcpp dependency. Group partitioning and the calls to ordinary methods remain in R. The native helpers do not implement arithmetic, conversion or unit-simplification policy.

For an indication of the gains, the completed four-session balanced comparison against unchanged main measured the following complete operations on 10,000 elements with eight recurring unit types:

| Operation | Main | List-based optimization | Speedup |
|---|---:|---:|---:|
| Multiply by a scalar | 624 ms | 3.5 ms | about 176x |
| Addition | 598 ms | 6.0 ms | about 99x |
| `set_units()` conversion | 63 ms | 4.8 ms | about 13x |

These figures are from the benchmarked revision before the final delegation and drop-dispatch fixes, rather than timings of the final candidate. They demonstrate that keeping the list does not preclude the large gains. They are favorable few-unit cases, not a claim of uniform speedups. The benchmark also includes empty/scalar/small inputs, many distinct units, both operand orders, missing elements, and repeated access/replacement.

The overhead measurements need some qualification. In the 50 selected fresh-process follow-up cases, the largest measured slowdown was about 32%, corresponding to an additional 1.9 microseconds for an empty arithmetic operation. Ten-element/eight-type arithmetic had overhead of about 2.4–7.3%, or 20–33 microseconds per call; ordinary scalar arithmetic typically added 1–3 microseconds. The large subsetting and extraction slowdowns seen in the full run did not reproduce in those isolated controls. However, the full run still contains larger unfavorable observations, including approximately +214% for 100 repeated subsetting calls (0.296 to 0.929 ms) and +86% for a large unknown-NULL scaling case (604 to 1,126 ms). Their context-dependent causes remain unresolved, so I cannot yet give an overall “never more than X%” bound for the final candidate. Both sets of observations are retained rather than treating unchanged implementations or isolated repeats as proof of unchanged performance.

The implementation follows the constraints you identified:

- Grouped arithmetic calls the ordinary operators and `Ops.units`; conversion calls the ordinary conversion methods and the public mixed-unit constructor. There is no copied compatibility guard or independent unit policy in the native helpers. Method-override regression tests check this delegation.
- `as_units.mixed_units()` retains its `c.units` delegation, and the ordinary equality policy is preserved. `Ops.units` does not acquire mixed-storage knowledge.
- Elements carrying errors, subclasses or other unsupported metadata retain the original element-wise path. Released quantities/errors work unchanged, including your `set_errors()` and `parse_quantities()` examples; no coordinated release is needed.
- The list representation retains main's handling of bare replacements, unknown-unit NULL elements, saved objects and other-class operands. The compatibility checks include these cases and the base-function behavior you highlighted, rather than interpreting a finite value comparison as general compatibility.

Package tests and the expanded 231-case compatibility comparison pass on R 4.5 and R 4.6, with released quantities/errors installed and no optional compatibility skips. Package checks have no errors or notes and only the documented pre-existing warnings; the released quantities check is clean.

**[Validation paragraph to finalize before posting:]** The earlier broader check attempted all 166 direct CRAN reverse dependencies and found no failures attributable to the arithmetic optimization, with pre-existing failures and coverage gaps documented. That run predates the subsequent conversion/construction/drop changes. A fresh broad check of the final candidate is currently running; I will include the final results and any limitations before submitting the PR. The aim is to report “no new failures attributable to this change” if supported by the completed checks, rather than imply that every dependency's suite passes without failures or skips.

I have kept vctrs integration out of this work. I also investigated `as_units.mixed_units()`, which combines compatible mixed elements into one homogeneous `units` vector. It passes the scalar elements to ordinary `c.units`, so that method still performs checks and conversions separately for thousands of scalar arguments. Profiling a 10,000-element/eight-compatible-type fixture put nearly all of its approximately 0.59-second runtime inside `c.units`, rather than the final unit assignment. Grouping those arguments showed substantial exploratory potential, but changing the argument shape before dispatch is not a generally compatible implementation. A guarded optimization inside shared ordinary `c.units` deserves a separate PR with its own validation. The current PR leaves both `as_units.mixed_units()` delegation and basic mixed-list concatenation unchanged.

The benchmark evidence is stored as scripts, CSVs and text reports; no benchmark RDS files are included in this branch's history.
