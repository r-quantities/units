# List-based `mixed_units` optimization

These instructions apply throughout this repository. They capture the maintainer's
review of the earlier dictionary redesign and the implementation direction agreed
with the user. Preserve these constraints when continuing the experiment.

## Agreed direction

Keep the existing list-of-scalar-units representation and public API. Accelerate
expensive operations by grouping ordinary elements by their symbolic units or unit
pairs. Temporary native dictionaries are implementation details of a single call;
do not attach a dictionary or cache to mixed objects or introduce another storage
representation. Basic list operations should retain their existing implementation
and performance.

The user accepts a slight performance penalty with many distinct unit types if it
is not excessive. No numerical acceptance threshold has been agreed. Measure and
report the overhead in absolute and relative terms, including small vectors and
repeated operations; do not interpret this tolerance as permission for substantial
regressions or a representation change.

## Maintainer requirements

### Released quantities and per-element metadata

The maintainer's hard requirement is: **"either the released quantities keeps
working unchanged, or the PR comes with a concrete plan."**

For this list-based route, preserve compatibility with released quantities without
requiring changes or a coordinated release. Each element must remain capable of
carrying its own errors and other attributes. Use the existing element-wise path
when batching cannot preserve them. Do not strip errors to obtain a speedup.

Explicitly validate these review examples with released quantities/errors:

```r
library(quantities)
x <- mixed_units(c(1, 100), c("m", "cm"))
errors::set_errors(x, 0.1)
parse_quantities(c("1(1) m", "2(1) s"))
```

Also test arithmetic, conversion, extraction and reconstruction of elements with
errors, including error values and identity-sharing relationships where relevant.
Correctly discovering their units does not make enriched elements eligible for
batched arithmetic.

If a future representation change is proposed, it needs an explicit design first:
per-element error representation, changes to quantities, and release ordering in
which quantities supports both representations before the new units release.
It also needs a transition for constructive and other affected reverse dependencies,
an answer for basic-operation regressions, and a nonnumeric base representation
(`is.numeric(x)` must remain FALSE). Do not pursue that alternative implicitly.

### One source of unit policy

The other hard requirement is: **"I don't want two paths that can diverge."**

- Delegate grouped arithmetic to the existing ordinary operators and `Ops.units`.
  Delegate conversion to the ordinary `units` conversion/replacement methods.
- Do not duplicate the "both operands ... units objects" guard or other unit
  compatibility, conversion or simplification rules in mixed methods. Changes to
  the ordinary method's policy must also affect mixed operations. Keep regression
  coverage demonstrating delegation, including method overrides.
- Preserve `as_units.mixed_units()` delegation through `c.units` and equality
  checking through `all.equal.units`. Do not replace these with independent
  conversion/equality policies for mixed objects.
- Keep the dependency direction mixed methods -> ordinary units methods.
  `Ops.units` must not acquire mixed-storage knowledge or manually imitate base
  R's "Incompatible methods" warning.
- Do not introduce a new dimensionless interpretation for bare numeric or NA
  replacements/concatenation. Preserve main's behavior and ordinary-method policy;
  mixed lists can contain elements that require the legacy path.
- Native helpers may extract/classify data or reconstruct already computed results.
  They must not implement separate arithmetic or conversion rules. Reconstructed
  objects must match the existing R constructor in types, classes, attributes,
  names and mutation behavior. Retain guards/fallbacks for unsupported shapes.

### Public behavior and representation

Preserve list subsetting, `[[`, concatenation, replacement, repetition, `$`, names,
iteration, coercion, recycling and missing-element behavior. In particular:

- Keep unknown-unit NULL elements distinct from known-unit NA values.
- Maintain compatibility with objects serialized by main. Any incompatible future
  change requires a migration path or a clear error, not opaque failures.
- Do not make base functions operate silently on raw mixed measurements. Averaging
  `1 m` and `100 cm` as raw numbers to obtain `50.5` is unacceptable. Include
  `mean`, `var`, `scale` and `lm` in behavioral checks.
- Preserve matrix/other-class operand behavior, including the main-supported
  `x * matrix(1:3)` pattern, via fallback where necessary.
- Do not introduce raw-value ordering through `dplyr::arrange()` or dictionary-order
  dependence in `identical()`/waldo comparisons.
- Do not manufacture accidental errors using irrelevant computations merely to
  reproduce wording. Preserve existing diagnostics where practical; any intentional
  improvement to an accidental error should be explicit, clear and tested.

## Validation and benchmark requirements

The maintainer explicitly requested:

1. Element-wise access, small vectors and many distinct units in the benchmark.
2. A reverse-dependency check, with quantities explicitly covered.
3. Any vctrs integration in a **separate PR**.
4. No committed `.rds` benchmark results; remove/squash those binaries from a PR's
   history if that PR contains them. Do not rewrite unrelated branch history.

Apply those requirements as follows:

- Preserve the expanded compatibility cases. Do not delete divergent cases to
  make compatibility claims pass. Include bare-number concatenation/replacement,
  `length<-`, `$`, `is.na`, summaries, serialization and other-class operands.
- Compare types, structure, classes, attributes, names and diagnostics as well as
  decoded values/units. Keep raw observations available outside version control.
  The runner's explicit normalization of errors identity tokens preserves sharing
  relationships; do not broadly normalize away incompatibilities.
- Benchmark few-unit and many-unit cases, actual unit-pair counts, both operand
  orders, comparisons, missing elements, repeated scalar access/replacement and
  quantities fallback workloads. Include allocation/GC context and absolute costs.
- Use the pinned benchmark dependencies and separate installed libraries. Run
  performance comparisons sequentially in fresh sessions, preferably in balanced
  R/native/native/R or baseline/candidate/candidate/baseline order. Keep fixtures,
  runner, dependencies and sampling fixed when attributing changes to code.
- Retain unfavorable results and distinguish component timings from complete
  operations. Do not claim overall compatibility from a finite decoded workload
  comparison, or multiply speedups from different sessions into a precise claim.
- Report missing dependencies and skips explicitly. Declare packages used by
  optional package tests in Suggests. quantities/errors are already declared;
  add tidyr if introducing tests that use it, rather than silently skipping them.
- Run the package suite, compatibility runner and appropriate package checks for
  implementation changes. Record limitations and pre-existing warnings accurately.
- Before a release/PR, include reverse-dependency results. Start with quantities,
  constructive, hydraulics and ECOTOXr, but a source search is not a substitute for
  a proper broader check: callers may receive mixed objects via `allow_mixed=TRUE`.
  Check constructive's list-type assumptions and snapshots, hydraulics' named
  access/data-frame formatting/transposition, and ECOTOXr's list/arithmetic patterns.

### Preparation, grouping and fallback cost investigation

This investigation is complete for the current PR. The following methodology
applies to future authorized work; it does not request new experiments now.

Investigate these costs across the different operations, rather than treating
probing as specific to `drop_units()`:

- Measure preparation/classification, grouped execution and fallback costs, plus
  complete operations including preparation that is discarded before fallback.
  Distinguish element-wise fallbacks (arithmetic and dropping units) from the
  already-grouped legacy conversion path; probing need not benefit them equally.
- Make the investigation dependent on total vector length, probe/sample size and
  their ratio. Do not interpret the distinct fraction in a sample as the full
  vector's distinct fraction. Existing cutoffs, including 98% probe diversity
  and two elements per group on average, are provisional performance heuristics,
  not established optima or correctness requirements.
- Vary unit counts, frequency distributions and ordering: balanced and strongly
  imbalanced frequencies, rare/singleton units, shuffled and periodic inputs,
  stacked homogeneous blocks (including `allow_mixed = TRUE` workflows), and
  early/late reuse. For arithmetic, investigate joint operand-unit pair counts
  and frequencies, not just each operand's unit count.
- For concatenation/as_units, distinguish argument count from total measurement
  count, and vary the fraction already in the first argument's reference unit.
  Hold that reference unit fixed when isolating ordering effects in benchmarks.
- Compare prefix, evenly spaced, random and stratified probes, including their
  own costs, uncertainty, missed speedups and unnecessary preparation. Any random
  sampling must preserve the user's RNG stream and support reproducible checks.
- Use the measurements to assess operation-specific break-even rules and whether
  sampling is worthwhile at all. Sampling only screens profitability; it cannot
  replace full eligibility validation needed to preserve metadata and behavior.

## Current status and remaining work

Status at 2026-12-03. Implementation and review fixes are complete. Keep production
code, DESCRIPTION, native registration and regression tests unchanged during cleanup.
Arithmetic retains its current reuse gate. Dropping uses full classification,
N<16 element-wise fallback and K<=N/2 grouping; no prefix probe remains.
Conversion delegates through public mixed_units construction. Arithmetic restores
already-computed values without an extra drop_units policy call. The base-R test
binding helper retains testthat >=3.0.0; do not reintroduce a version bump.

Validation: 1,155 host/1,159 Linux expectations, 231 compatibility cases without
optional skips on R 4.5/R 4.6, package checks without errors/notes and with known
compiler/unbuilt-vignette warnings only. Final 166-package revdep validation found
no new failure traced to the optimization; existing failures and skips remain.

The full benchmark and controlled diagnostics are complete. The full comparison
has a background-CPU caveat. The extreme 9,994-pair multiplication penalty is
sensitive to accumulated heap/GC state; explicit collection reduces subsequent
call time but costs seconds. The user agreed to treat it as a documented limitation
and stop deeper investigation for this PR. No production forced GC, new heuristic,
background service suspension or additional experiment is requested. Nothing is
running and all temporary daemon suspensions were restored.

The complete investigation and maintainer reply are preserved at the pushed
[tag](https://github.com/niklhart/units/tree/mixed-units-list-investigation-2026-12-03),
commit 9956fd2362e7e67c35f006071d92fdc5ddcc6281. Cleanup removes superseded files
from final contents, not history or local ignored raw outputs. Keep unfavorable
final results and limitations. Do not rewrite history; maintainer squash merge
can keep the longer investigation history out of upstream main.

After cleanup, verify production/tests match the tag, retained workflows have no
removed-file dependencies, package tests pass and branch history has no benchmark
binaries. Leave the cleanup uncommitted/unpushed for review unless asked otherwise.
Prepare the PR only after review. Do not perform new benchmarks automatically.

Cleanup verification is complete: all 92 protected files match the tag, 1,155
host expectations pass without skips/warnings/failures, and the correctness-only
306-workload results match saved final main observations. Generalized summaries
reproduce stored evidence; prepared paired inputs verify source hashes. Launcher
smoke checks (stub Rscript), script syntax and local links pass. Earlier raw
outputs remain ignored and untouched. No commit, push or PR was performed.

## Retained workflows and evidence

- tools/benchmark/README.md: reproduction, results, caveats and archive links.
- tools/benchmark/mixed.R and mixed-compatibility.R: unchanged 306/231-case runners.
- tools/benchmark/environment/: pinned dependencies and isolated restore.
- tools/benchmark/run-comparison.sh and summarize.R: balanced fresh-session workflow.
- tools/benchmark/final-comparison-20261203/: final individual/aggregate observations.
- tools/benchmark/diagnostics/: compact context/GC results including collection costs.
- revdep/list-optimization/: final reports and reproducible bulk/paired workflows.
- tests/testthat/: production regression coverage and scoped base-R binding helper.

### Separate-PR follow-ups

Keep as_units.mixed_units() and ordinary c.units delegation unchanged. Profiling
found ordinary c.units dominates compatible mixed coercion, but pre-dispatch
argument compression changes registered-method inputs. Investigate guarded
shared c.units optimization separately, with naming, NULL/type/diagnostic policy,
quantities/errors identity-sharing and method-override validation. The full
[study](https://github.com/niklhart/units/tree/mixed-units-list-investigation-2026-12-03/tools/benchmark/as-units-investigation)
is archived. Keep vctrs integration in a separate PR. Pointer caching or storage
changes require a new explicit design and authorization.
