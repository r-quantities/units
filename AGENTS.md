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

## Current status and implementation order

Status at 2026-12-03. This overview is authoritative for current work; dated
records below preserve historical evidence and may describe formerly pending tasks.

- Implementation is settled for this PR: list storage, ordinary-method delegation,
  native discovery/reconstruction, grouped arithmetic/conversion/drop/construction,
  full drop classification with short/reuse gates, and existing arithmetic gates.
  Review fixes and the base-R test binding helper are integrated; testthat remains
  >=3.0.0. No forced GC, pointer cache, new runtime dependency or storage redesign.
- Validation is complete: 1,155 host/1,159 Linux expectations, 231 compatibility
  cases without optional skips on R 4.5/R 4.6, package checks with known warnings
  only, and the final 166-package revdep scope with no new failure traced to the
  optimization. Existing failures/infrastructure issues/skips are retained.
- The latest full benchmark and both context/GC diagnostics are complete. The
  full comparison has a background-CPU caveat; follow-ups paused/restored the
  approved daemon. Extreme 9,994-pair multiplication remains a documented limitation,
  sensitive to heap/GC history. Forced collection costs seconds and is not a fix.
- The user explicitly stopped deeper investigation of that extreme case for this
  PR. Do not start more experiments or change heuristics without new instruction.
  Nothing is running and no OS process remains paused by these experiments.
- [Benchmark entry point](tools/benchmark/README.md) indexes the full archive;
  [final revdep report](revdep/list-optimization/final-20261203/README.md) distinguishes
  bulk versus main-paired checks. The [maintainer reply](maintainer-reply-draft.md)
  is updated with completed evidence and caveats.

Next steps agreed with the user:

1. Commit the complete consolidated current state, including the maintainer reply.
   “Consolidate” does not mean squash or rewrite existing history.
2. Tag that consolidated commit as the full investigation archive.
3. Clean up the same branch for a focused PR diff: preserve production code/tests,
   retain a self-contained reproducible toolkit and final evidence/limitations,
   and verify no benchmark RDS binaries appear in branch history. The tag preserves
   superseded experiments and the reply draft before their removal from PR contents.
4. Prepare the PR. Longer branch history can remain for maintainer squash merge;
   do not rewrite history or create a different PR branch implicitly.

No consolidation commit, tag, file removal or PR creation has been performed by
this documentation update. Current requested work is archive-entry-point review.

### Earlier implementation milestones (historical)

The following records describe earlier snapshots. Their pending-work statements
are superseded by the overview and agreed next steps above.

- Structural hashing, conservative eligibility checks and grouped basic arithmetic
  are integrated. There is no pointer cache. Low unit-pair reuse and unsupported
  data use the original element-wise path.
- Native scalar-result reconstruction is integrated as `mixed_reconstruct()` in
  `src/mixed.cpp`, called from the existing guarded arithmetic path in `R/mixed.R`.
  Ordinary unit operations and metadata getters remain in R. The benchmark setup
  now selects the installed helper when available and retains the historical
  sourceCpp prototype for older package versions.
- Integrated validation passes 1,049 package test expectations, all 163 compatibility
  cases without skips, and all 306 saved workload results against the main baseline.
  Package check has no errors or notes and the three previously documented warnings.
- Focused installed before/after controls are recorded in
  `tools/benchmark/reconstruction-integrated/`. Few-unit gains are substantial;
  many-unit scaling has an unfavorable result that must remain visible.
- The reconstruction experiment shows strong additional gains with few unit types;
  many-unit results are less consistent and include an unfavorable scaling run.
- Targeted paired reverse-dependency checks are complete: quantities and hydraulics
  pass cleanly; constructive and ECOTOXr have identical failures on main and the
  candidate. ECOTOXr skips 15 tests requiring its external database. See
  `revdep/list-optimization/` for versions, diagnostics and raw-output locations.
- Those checks exposed a candidate-only R 4.6 compilation failure from ATTRIB().
  The native helpers now use the supported R 4.6 attribute APIs, with an older-R
  compatibility branch. Package tests pass on R 4.5 and R 4.6; all 163 compatibility
  cases still match main on both R versions.
- All 166 direct CRAN reverse dependencies have now been attempted. The original
  bulk run's PKbioanalysis database-lock flag is resolved by isolated sequential
  repeats; WISP.data's registration failure reproduces on unchanged main. Rust
  and compiler-memory gaps were retried: osmnxr and tinyVAST pass on both versions;
  a5R passes tests but has the same vignette plotting error on both. No new failure
  was traced to this optimization. Retain the original failures and test skips in
  `revdep/list-optimization/`; external-data and optional-test coverage remains
  limited as documented there.

- `set_units.mixed_units()` now has a conservative direct-list fast path using
  structural preparation and native reconstruction. Ordinary source assignment,
  target conversion and constructor normalization remain delegated. The original
  method is retained for unsupported inputs and diagnostic replay.
- Conversion validation passes all 196 compatibility cases on R 4.5 and R 4.6,
  the package suite and checks (only the previously documented warnings), and a
  clean released-quantities reverse-dependency check. The broader 166-package run
  above predates this conversion change; rerun it before a PR after follow-up work.
- Balanced conversion controls show roughly 12x gains for 10,000 values / 8 pairs
  and 1.46x for 2,000 pairs. Unfavorable short-window quantities timings remain
  visible alongside near-baseline isolated/context repeats; do not claim uniform
  negligible overhead. See `tools/benchmark/conversion-results/`.

- `drop_units.mixed_units()` now batches eligible plain scalars by structural
  unit group and delegates each group to the ordinary registered drop method.
  Small lists and unsupported inputs/results retain sapply(). The initial bounded
  prefix probe was removed in the drop-dispatch revision below; full classification
  now precedes the existing K<=N/2 profitability gate.
- Drop-units validation passes all 215 compatibility cases on R 4.5 and R 4.6,
  the full package suite and checks with only known warnings, and a clean released
  quantities check. The earlier broad reverse-dependency run predates this change.
- Balanced drop-units controls show about 38x gains for 10,000 elements / 8 types
  and 3.2x for 2,000 types, at the cost of more measured vector allocation. Full-run
  fallback timings include unfavorable results; isolated repeats are near baseline.
  Preserve both and do not claim uniform negligible overhead. See
  `tools/benchmark/drop-results/`.

- Construction now reuses native scalar assembly in the shared numeric mixed-unit
  constructor. `mixed_units.units()` still delegates to that public method, and
  all ordinary assignment, normalization, grouping and naming policy is retained.
  The existing formatter/parser round-trip is not removed: it was already once
  per homogeneous input, and directly copying metadata could change behavior.
- Constructor validation passes all 231 compatibility cases, the package suite
  and checks on R 4.5/R 4.6 (only known warnings), plus a clean released-quantities
  check. Balanced installed controls show about 29x for 10,000 ordinary-unit
  values, 23x for eight stacked blocks, and 1.22x for 2,000 short blocks. Measured
  vector allocation is unchanged. See `tools/benchmark/constructor-results/`.

- A read-only `as_units()` investigation is recorded in
  `tools/benchmark/as-units-investigation/`. On compatible mixed-scalar input,
  nearly all time is in ordinary `c.units`, not the final unit assignment. Full
  native preparation is cheap relative to current scalar concatenation on the
  measured large fixtures; do not import the drop-units probe by analogy.
- A grouped-argument prototype shows substantial potential but is not production
  compatible: compression before dispatch changes what registered c.units methods
  receive. Keep the public as_units call shape/delegation intact and investigate
  guarded optimization inside shared ordinary c.units. Preserve its naming,
  NULL/type/diagnostic policy and quantities dispatch. Scalar/all-distinct prototype
  regressions and existing edge behaviors are retained. No package implementation
  changed in this investigation; its prototype has not had package/revdep validation.

- A read-only preparation/grouping/fallback investigation is recorded in
  `tools/benchmark/cost-investigation/`. Both process sweeps pass 534 operation/
  fixture checks across 92 fixtures; focused A/B/B/A controls retain production
  guards. No package implementation or heuristics changed in that investigation.
- The current prefix screen misses profitable reuse: guarded dropping takes
  about 82 -> 53 ms at 10,000 values / 5,000 balanced types, and 82 -> 22 ms
  with a dominant block last at 2,000 types. At 300 values / 8 types, removing
  the probe alone gives about 0.203 -> 0.152 ms. Retain the distinct-input costs
  too; there is no agreed numerical overhead tolerance.
- Actual joint pairs and ordinary conversion work matter. Guarded arithmetic
  still benefits at 6,345 pairs / 10,000 values, above the current reuse cutoff.
  Group-count-only cost models have unfavorable held-out errors. Do not promote
  exploratory interpolation to production rules or extrapolate missing cells.
- For arithmetic, investigate counting pairs before allocating index groups and
  share that work with later partitioning. Drop already exposes exact K via the
  native dictionary and gates before partitioning; it needs no extra histogram.
  After preparation is sunk, compare remaining execution costs with fallback.
- A collision-free simple-random-sample screen is promising for large dropping,
  conditional on a reliable cost boundary. Its balanced-population upper bound
  holds under arbitrary frequency skew, but controls cardinality inference, not
  performance loss from a wrong boundary. Risk/budget values in the study are
  provisional. A fixed per-call seed does not provide the arbitrary-input
  probability guarantee. Preserve user RNG state and design reproducible checks.
- Released errors 0.4.5 shows process-history growth in the fallback controls:
  fresh inputs and GC alone do not reset it. Read-only inspection found empty
  covariance-registry entries accumulating after inputs/results were cleared.
  Match arithmetic histories in fresh R processes; do not attribute sequential
  quantities timing growth to microsecond native eligibility rejection. Keep
  the unfavorable bulk observations; do not clear dependency state or strip
  errors to improve timings. Investigating the dependency itself is separate.
- Diagnostic replay is another real fallback cost: late incompatibility can
  discard many completed groups before original error replay. It is not the
  same as early eligibility rejection; retain these costs and diagnostics.

- Full current-candidate versus unchanged-main comparison is complete in
  `tools/benchmark/full-comparison/`: main `d01bffe`, candidate `1597949`, separate
  freshly installed libraries and the unchanged 306-workload runner. All four
  fresh balanced runs have identical decoded results; all 231 compatibility
  cases match, with no optional skips. Earlier interrupted attempts remain
  archived and excluded. The successful sequence ran 12:17–13:28 CET on
  2026-12-02; no sleep/wake event falls within its actual measurement window.
- Full-run few-type gains are large: at 10,000 values / 8 types, approximately
  176x scaling, 99x addition, 21x construction, 13x conversion and 56x dropping.
  These are complete-operation comparisons, not multiplied component gains.
- Retain substantial unfavorable full-run cells: large-2000 unknown-NULL scaling
  is about 604 -> 1,126 ms (+86%) and shuffled multiplication 541 -> 726 ms (+34%),
  with non-overlapping observed ranges. Medium-8 shuffled multiplication is
  about +24%. Investigate these with focused matched controls before a PR;
  cheap classification alone is not grounds to dismiss whole-operation costs.
  As_units has an unfavorable but broadly overlapping aggregate and remains a
  separate-PR opportunity. Native assembly increases retained fixture size by
  111,944 bytes (about 4%) at 2,000 types; allocation/GC data remain available.
  No package implementation or heuristics changed in this comparison.
- The narrower optimization priorities are documented in the cost investigation:
  remove unnecessary probes on clearly profitable/small calls, recover missed
  grouping gains, retain cheap gates where always grouping regresses, and treat
  sophisticated large-drop probing as optional. No heuristics were implemented.

- First isolated controls for large-2000 unknown-NULL scaling are recorded in
  `tools/benchmark/full-comparison/null-scaling-diagnosis/`. The first element is
  NULL: native preparation allocates 120,096 bytes and rejects immediately, with
  no grouping/execution. Public dispatch and literal fallback on equivalent
  R/native-built fixtures are about 0.58–0.61 s in this control; the full-run 86%
  slowdown does not reproduce. Changing class-vector sharing did not explain it.
  Preserve the original unfavorable timings; profile original full-workflow GC
  time/levels and retained state before assigning an exact cause or proposing a fix.

- The other slowdown candidates were tested in isolation in
  `tools/benchmark/isolated-slowdowns/`: 50 selected workloads, each in four fresh
  main/candidate/candidate/main processes, with the original fixture definitions
  and sampling settings. All match the original full-run expected results and
  preserve normalized errors identity-sharing across versions. No full benchmark
  rerun or implementation change occurred in this follow-up.
- Large shuffled-multiplication, as_units and list-access slowdowns do not
  reproduce in those isolated conditions; do not remove the original full-run
  observations or claim their context-dependent causes are fixed. Medium-eight
  shuffled multiplication retains about +3.7% (+0.154 ms). Empty/scalar arithmetic
  adds microseconds, and ten-element/eight-type arithmetic adds about 20–33 us
  (+2.4–7.3%). These support cheap path-selection investigation before new probes.
  Another full benchmark run is deferred per the user's instruction.

The earlier implementation-stage priorities above led to the completed studies
and dispatch decisions recorded later. They are historical, not an instruction
to restart profiling, probing work or reverse-dependency validation now.

### Separate-PR follow-up: ordinary concatenation

The user explicitly deferred substantive `c.units` optimization to a separate PR.
Leave `as_units.mixed_units()` delegation and ordinary concatenation unchanged in
the current mixed-units PR. This follow-up affects ordinary units concatenation
as well as mixed coercion, and needs its own review, benchmarks and validation.

Start from [the as_units investigation](tools/benchmark/as-units-investigation/README.md).
Its 10,000-element/eight-type fixture takes about 589 ms in current as_units,
versus 0.008 ms for the final assignment and 2.37 ms for an exploratory grouped
prototype. These are opportunity measurements, not validated implementation gains.
The prototype regresses for scalar/all-distinct inputs and changes argument shape
before dispatch, so do not adopt it directly.

Investigate a guarded optimization inside shared ordinary `c.units`, retaining
public call shape, conversion/drop method policy, names, NULL handling, types,
diagnostics and released quantities/errors behavior. Use the recorded component
profiles and 19 behavior cases as starting evidence; extend method-override,
uncertainty/identity-sharing and reverse-dependency coverage for that separate PR.

Finish and validate arithmetic as a reviewable change before expanding conversion
scope. Keep vctrs work separate. Further optimizations, including pointer caching,
should follow whole-operation profiling rather than component speed alone.

## Existing tools and evidence

- `tools/benchmark/README.md`: environment setup, runner usage and experiment links.
- `tools/benchmark/environment/`: isolated renv lockfile, activation and restore script.
- `tools/benchmark/mixed-compatibility.R`: 231 behavioral cases, optional-dependency
  enforcement, diagnostics and baseline-persistence checks.
- `tools/benchmark/mixed.R`: 306 workloads across 11 scenarios.
- `tools/benchmark/arithmetic-controls.R`: focused fresh-session comparisons.
- `tools/benchmark/baseline/`: baseline from unchanged main `d01bffe` and controlled
  comparison with the previous benchmark commit `a823fef`.
- `tools/benchmark/baseline/unit-discovery/`: structural grouping experiments.
- `tools/benchmark/structural-arithmetic/`: integrated arithmetic results/checks.
- `tools/benchmark/reconstruction-results/`: reconstruction prototype, whole-operation
  results, unfavorable cases, repeat experiment and validation logs.
- `tools/benchmark/reconstruction-integrated/`: installed integration timings and
  validation, including small/many-unit controls and package-check output.
- `tools/benchmark/constructor-results/`: shared constructor assembly gains,
  public numeric-method delegation, normalization and quantities validation.
- `tools/benchmark/as-units-investigation/`: read-only concatenation cost profile,
  grouped-argument prototype limits, regressions and public behavior characterization.
- `tests/testthat/test_mixed_constructor.R`: constructor normalization, input and
  mutation behavior, numeric-method delegation and ordinary assignment policy.
- `tools/benchmark/drop-results/`: drop-units performance, conservative eligibility,
  allocation and fallback tradeoffs, plus validation.
- `tests/testthat/test_mixed_drop.R`: drop-method delegation, shapes, names,
  diagnostics, metadata fallback, full-list reuse gating and short-vector bypass.
- `tools/benchmark/conversion-results/`: staged conversion measurements, validation
  and unfavorable/context-dependent fallback results.
- `tests/testthat/test_mixed_conversion.R`: conversion policy, normalization,
  legacy grouping behavior and fallback regressions.
- `tests/testthat/test_mixed_grouped.R`: structural distinctions, eligibility,
  method delegation, diagnostics, recycling, names and quantities regressions.
- `revdep/`: existing broader reverse-dependency workflow.

Generated RDS files belong in ignored output directories or outside the repository.
Commit only scripts, concise reports, CSVs and useful text metadata/logs. Historical
baseline revisions above identify experiments, not a claim that remote main will
remain at those revisions.

## Dated investigation log (historical)

These entries preserve progress, interruptions, launches and conclusions. A
statement that something was pending, running or queued records its state then;
use the current overview above to decide what remains to be done.

### Small drop-dispatch follow-up (2026-12-02)

Read-only controls in `tools/benchmark/drop-dispatch/` cover 21 plain fixtures,
four balanced timing blocks and exact result checks. All tested K<=N/2 cases
favor grouping; all-distinct cases favor fallback. A conservative implementation
experiment can remove the prefix probe while retaining N<16 and K<=N/2 gates.
This recovers about 85.5 -> 23.0 ms for N=10,000/K=2,000 dominant-last and
88.6 -> 56.0 ms for balanced K=5,000. It is not free: separate all-distinct
N=10,000 controls show full preparation plus fallback 99.5 versus 93.3 ms
(+6.7%, unfavorable in all four paired blocks). No overhead tolerance is agreed.
Prototype timings exclude public/container checks; do not claim exact future
public gains. No package implementation changed. The region N/2<K<N, enriched
inputs, method overrides and metadata complexity are not settled by this small
experiment. Keep the full benchmark rerun deferred per the user's instruction.

### Integrated drop-dispatch revision (2026-12-02)

The user authorized removing the prefix screen. `R/mixed.R` now performs full
classification before the unchanged K<=N/2 execution gate, retaining public
N<16 fallback and all metadata/result/diagnostic guards. No random probing or
other-operation heuristic change. The earlier read-only experiment above is
superseded as implementation status, not as performance evidence.

Validation: 1,140 host and 1,144 Linux package expectations pass without skips;
all 231 compatibility cases match unchanged main on R 4.5.2/R 4.6.2. Package
checks have no errors/notes and only known warnings (three host, two Linux).
Released quantities 0.2.4 checks cleanly on R 4.6.2, 725 expectations, no skips.
Installed before/after/after/before controls in `tools/benchmark/drop-dispatch/`
show 0.200->0.152 ms at N=300/K=8, 89.65->23.68 ms at dominant-last
N=10,000/K=2,000 and 91.86->57.29 ms at balanced K=5,000. All-distinct
N=10,000 is 92.17->94.38 ms (+2.4%, overlapping ranges); retain the earlier
unfavorable +6.7% discarded-preparation experiment. Raw validation outputs are
in `/tmp/units-drop-dispatch-validation/`. No full benchmark rerun. Broader
reverse-dependency checks remain required before a PR.

### Arithmetic length-cutoff investigation (2026-12-02)

Read-only controls in `tools/benchmark/arithmetic-cutoffs/` cover 112 plain-input
N/K/workload cases with four balanced timing blocks and exact result checks.
Homogeneous N=2 inputs benefit from grouping in six of seven measured workloads;
matching-unit addition instead takes 48.9 versus 33.1 microseconds element-wise.
At N=8/K=1, all seven workloads favor grouping (scaling 84 versus 383 microseconds).
At K=N/2, matching-unit addition remains slower grouped through N=64 while
conversion addition/scaling/other measured operations benefit. All-distinct
inputs favor fallback; forced grouping worsens them. A larger blanket arithmetic
length cutoff is not supported. Keep current arithmetic heuristics unless a
separately measured improvement justifies a narrow change. Do not duplicate
ordinary conversion/equality policy to create a mixed-only cost classifier.

The prototype early empty/scalar max-length check saves only 0.02–0.16 us for
empty cases and has mixed scalar results (-2.32 to +0.10 us elapsed change).
This does not establish a worthwhile production improvement. Measurements are
exploratory; no uncertainty arithmetic, subtraction, !=, or numeric-left division
is included. No package code, heuristic, full benchmark or revdep work changed.

### Patch-review fixes and testthat compatibility (2026-12-03)

The review's delegation mismatches are fixed. Arithmetic reconstruction extracts
already-computed raw values/units attributes after shape guards, without an extra
drop_units method call. Conversion delegates to public mixed_units(converted),
sharing constructor normalization and native assembly; custom mixed numeric
constructor policy affects both grouped and legacy paths. Regression tests cover
both formerly divergent results.

The user prefers keeping testthat >=3.0.0. The temporary minimum bump was reverted;
all 13 new local_mocked_bindings calls now use tests/testthat/helper-bindings.R,
a scoped base-R helper restoring namespace functions and lock states on return,
error and nested use. S3 registrations remain explicitly managed by tests. No
new dependency, deprecated mocking API or skipped override test was introduced.
Six affected files (254 expectations) pass with testthat 3.0.0 on host R 4.5.2;
its archived bundled C++ framework needed isolated modern-compiler adjustments,
documented in tools/benchmark/review-fixes/README.md. Its R APIs remain unchanged.
Do not claim the archived framework builds unmodified on modern R/platforms.

Final validation: 1,155 host and 1,159 Linux expectations pass without skips;
231 compatibility cases match unchanged main on R 4.5.2/R 4.6.2. Package checks
have no errors/notes and known warnings only (three host, two Linux). Released
quantities 0.2.4 checks cleanly with 725 expectations, no skips. Raw outputs live
in /tmp/units-review-final/; broader revdep checks remain pending before a PR.
Focused installed before/after/after/before conversion controls retain additional
public-constructor delegation costs: about +4–8% (0.009 ms scalar through
54.352 ms at 10,000 values/2,000 pairs). The unchanged quantities fallback has
context-sensitive favorable timings; do not claim a new optimization there.
No full benchmark rerun. See tools/benchmark/review-fixes/ for timing rows,
source hashes, exact validation and archived-framework limitations.

### Final-candidate revdep run paused for commute (2026-12-03)

At the user's explicit departure request, the final-candidate broad run drained
cleanly via its STOP scheduler hook and exited normally. Container
units-final-revdep-20261203 is stopped; no forceful termination was needed.
Frozen source 742f045f6d320b613892cb697e857beef3b0bf43. The new SQLite database
at revdep/checks/list-optimization/final-20261203/candidate/revdep/data.sqlite
passes integrity_check: 92/165 bulk package comparisons complete, 73 pending,
184 individual checks saved. EmissV still needs its separate paired check.
Partial summaries are in revdep/list-optimization/final-20261203/; failures and
other flags are not yet triaged and do not support a final compatibility claim.
On user instruction to resume, remove STOP/PAUSED and relaunch the same ignored
input/run.R with the same source archive and existing retry image, preserving
completed entries. Do not initialize a new source into this database. Benchmark
rerun and eventual evidence cleanup remain deferred until validation is finished.

### Final-candidate revdep run resumed (2026-12-03)

The user authorized resumption. The database passed integrity_check (92 done,
73 queued), STOP/PAUSED were removed, and the same frozen 742f045 source and
retry image resumed the queue without resetting completed entries. Container:
units-final-revdep-20261203; attached execution session 21120. Current output:
revdep/checks/list-optimization/final-20261203/resume.log, preserving run.log.
The stop-file scheduler mechanism remains available if another stop is requested.
After bulk completion, EmissV still needs its separate paired check and flagged
results need triage against unchanged main. Do not start the full benchmark until
validation is finished and the user has stable power, as agreed.

### Second final-revdep commute stop (2026-12-03)

The user requested another stop. The container was already gone: resume.log ends
in untar2 "incomplete block on file" (infrastructure failure), not a graceful
pause. STOP is present, and no validation/benchmark work is running. SQLite
integrity_check is ok: 101/165 complete paired comparisons, 64 queued, 202 saved
individual checks. Partial summary refreshed under revdep/list-optimization/final-20261203/.
Read-only inspection identified incomplete prioritizr_9.0.1.tar.gz and
qatarcars_1.1.0.tar.gz downloads in the ignored scratch checks cache. On the next
user-authorized resume, preserve/quarantine these and fetch verified replacements
before resuming the same frozen candidate/database. Do not reset completed
checks, attribute extraction failures to the optimization, or restart during the
commute. EmissV and final flagged-result triage remain pending.

### Final-revdep connection recovery and resumption (2026-12-03)

The user returned to power/internet, authorizing continuation. Database integrity
remained ok (101 done, 64 queued). All cached tar archives were inspected; only
prioritizr 9.0.1 and qatarcars 1.1.0 were incomplete. Originals are preserved in
the ignored final-20261203/incomplete-downloads/ directory; replacement CRAN
archives passed complete tar reads and matched the saved PACKAGES MD5 metadata.
STOP/PAUSED were removed and the same frozen source/database/retry image resumed.
Container units-final-revdep-20261203, execution session 17207; output resume-2.log.
No benchmark started. EmissV follow-up and final flag triage remain pending.

### Final-revdep bulk complete; targeted follow-ups running (2026-12-03)

The repaired bulk run completed all 165 paired checks and wrote reports.
Candidate statuses: 142 OK, 20 ERROR, two NOTE, one WARNING; released baseline:
141 OK, 20 ERROR, three NOTE, one WARNING. Bulk-summary.csv and diagnostic/skips
summaries are in revdep/list-optimization/final-20261203/. The 18 shared-error
packages have identical captured error texts across versions. Only PKbioanalysis,
WISP.data, AISanalyze and tinyVAST differ in captured diagnostics; the latter two
fail on released only, with tinyVAST showing compiler OOM. Candidate-only flags:
PKbioanalysis shared samples.db lock and WISP.data installation registration.
Do not claim final validation until their isolated repeats are reviewed.

Sequential main d01bffe/frozen-candidate 742f045 follow-ups are now running for
PKbioanalysis, WISP.data, quantities, constructive, hydraulics, ECOTOXr and EmissV.
Container units-final-followups-20261203; execution session 24389; ignored
input/followups.R, followups.log and targeted/summary.csv under the same scratch
final-20261203 directory. Tarballs verified against saved CRAN MD5 metadata;
units libraries and HOME/XDG directories isolated. Follow-up runner checkpoints
individual results and checks STOP between jobs. No benchmark started.

### Final-candidate reverse-dependency validation complete (2026-12-03)

All 165 bulk comparisons plus separate EmissV are complete for frozen candidate
742f045. Seven paired follow-ups against unchanged main d01bffe are complete;
no new failure was traced to this optimization. PKbioanalysis's candidate-only
bulk DuckDB lock disappears in isolated sequential checks: both sides have no
errors/warnings and the same NOTE (155 passing expectations, 25 skips).
WISP.data's registration failure reproduces on main with the same Nephelometric
Turbidity Unit diagnostic. quantities (725 expectations, zero skips), hydraulics
and EmissV (18 expectations, zero skips) check cleanly on both sides. Constructive
has identical captured failures (four failed expectations, 503 passes, 26 skips).
ECOTOXr has identical test/vignette errors (external-site UTF-8 and missing SVGs),
with 15 database-dependent skips per version. Preserve these coverage limits.

Final summaries, diagnostics, test skips/counts, tarball metadata and sessions
are in revdep/list-optimization/final-20261203/. Raw RDS/logs/libraries remain
ignored under revdep/checks/list-optimization/final-20261203/targeted/ and the
bulk scratch tree. All seven paired diagnostic lists are identical except
WISP.data's log path; its underlying error is the same. No validation containers
remain active. Next: a full balanced benchmark while otherwise idle on stable
power, then the agreed evidence/PR cleanup; do not clean exploratory evidence
before that sequence completes. The user identified concurrent computer work as
a likely confounder in the earlier full benchmark. If a controlled full rerun
does not reproduce those slowdowns, archive the disturbed runs outside the PR's
primary evidence with an explicit exclusion reason, retaining controlled regressions.

### Final controlled benchmark launched (2026-12-03)

The user confirmed the computer is idle, on stable power, with sleep disabled,
and authorized the full benchmark. Main d01bffe and candidate
5648f334b07459dc32143ec5c77df68232ebae7b were frozen from a clean working tree
into separate source trees/libraries at /tmp/units-final-benchmark-20261203/.
The candidate's R/src/DESCRIPTION/tests files match the revdep-validated 742f045
snapshot; intervening changes are evidence/documentation. Both fresh installs
and all 231 required-optional compatibility cases pass before measurement.

The automatic pipeline is running under a temporary caffeinate -i assertion,
execution session 48401. Script: tools/benchmark/final-comparison-20261203/run.sh;
ignored outputs/logs/stage.txt under its raw/ directory. It waits 45 seconds after
setup, then runs the unchanged 306-workload runner in four sequential fresh
sessions main/candidate/candidate/main with pinned dependencies. It automatically
validates results and writes comparison CSVs after all four sessions finish;
summary.log and stage.txt record success/failure. Do not start another benchmark
or validation job concurrently, restart on top of raw/, or resume a quantities
process midway. No package implementation or heuristics changed.

Low-overhead telemetry records power, swap, memory/pressure and sampled CPU/process
activity approximately every 60 seconds. Initial AC power, sleep=0 and low-power
mode=0 were observed. Thermal APIs may be unavailable; preserve errors rather than
claiming measured thermal stability. See the new comparison README for limitations.
Earlier interrupted/disturbed attempts remain separate; no cleanup or exclusion
of prior runs has yet occurred. Await all four sessions before interpreting the
final performance results or updating the maintainer draft with final numbers.

### Final full benchmark completed with background-CPU caveat (2026-12-03)

All four sessions completed (306 workloads each), all decoded results agree;
231 compatibility cases agree without skips. Results are in
 tools/benchmark/final-comparison-20261203/ (main d01bffe, candidate 5648f334),
with ignored raw logs/RDS/telemetry retained. Measurements ran 12:11–13:22 CET,
71m28s. At 10,000/eight types: about 171x scaling, 134x addition, 32x construction,
11.3x conversion and 60.6x dropping. Large-2,000 unknown-NULL scaling is now
545->531 ms (earlier +86% does not reproduce), but shuffled multiplication is
485->704 ms (+45%, +219 ms, non-overlapping ranges). Retain this unfavorable
result; isolated controls cannot dismiss it. Other regressions remain in tables.

The user left the computer idle, on stable mains, sleep disabled. All 70 power
samples show AC, swap stays zero, memory-free samples 89–93%. However telemetry
captured macOS mediaanalysisd above 100% CPU in 26 samples, reaching 275.4%.
Readings above 100% by session: main-1 nine, candidate-1 one, candidate-2 two,
main-2 fourteen. The attempt is not interference-free. Do not assign any specific
slowdown to this process: activity was more evident during baseline sessions,
and sampled process accounting does not establish per-workload causality.
Thermal warnings were not recorded; no temperature/frequency history is available.
No daemon was reconfigured and no automatic rerun started. Both pipeline and
monitor exited; no benchmark/validation work remains running. Review findings
before deciding on further measurements, final PR overhead statements or cleanup.

### Context-preserving multiplication diagnostic prepared and launched (2026-12-03)

New read-only experiment: tools/benchmark/multiplication-context/. Both installed
versions passed a 257-workload correctness-only prefix and exact target matching;
candidate variants verify current=two preparations/one partition, direct fallback
=neither, preparation-only=two preparations/no partition. Instrumented methods
also match with zero-valued test clocks. Battery guard self-check passes. No
performance measurements were run during preparation on battery.

On the user's return to idle/mains, preflight found mediaanalysisd at about 180%
CPU. The user explicitly approved temporarily pausing/restoring it. supervise.py
paused verified PID 1100 (state T) and launched the focused diagnostic. Execution
session 70438; outputs/STAGE/supervisor.jsonl under
 tools/benchmark/multiplication-context/raw/measurement-1, driver log adjacent.
Supervisor PID is in measurement-1/supervisor.pid; SIGTERM stops its benchmark
process group and restores the original daemon via cleanup. Verify restoration
if stopping or reporting results. Do not start overlapping checks/benchmarks.

Eight balanced fresh primary processes compare main/current, candidate/current,
candidate/direct fallback and candidate/preparation-only, followed by two separate
instrumented processes for phases/GC. Prefix replay fixes measured iteration
counts from the prior full run, retaining fixtures/order/results; it is not an
exact reconstruction of adaptive calibration or the heap. No explicit GC at the
target boundary. Only target dispatch is experimentally changed. Production
sources and heuristics remain unchanged. Current source snapshots d01bffe and
5648f334, pinned dependencies, exact original target 9,994 joint pairs. Wait for
completion before interpreting the penalty or proposing a production change.

### Context-preserving multiplication diagnostic complete (2026-12-03)

All eight primary and two instrumented sessions finished successfully in about
35 minutes. Supervisor restored the user-approved paused mediaanalysisd process;
its CPU time stayed 2379:48.14 across the pause. Nothing remains running. Results
and limitations: tools/benchmark/multiplication-context/README.md and CSVs;
raw traces, iteration/GC data and restoration log remain ignored in measurement-1.
Every target result matches the ordinary reference and saved main fixture.

Primary process medians: main 475/516 ms; candidate current 708/512 ms; direct
fallback 789/783 ms; preparation-only 728/888 ms. Bypassing preparation or
partitioning does not remove the penalty. Secondary instrumented calls locate
about 7 ms per preparation, 2 ms partition, and fallback 648 ms candidate versus
487 ms main. Component medians are not exact addends of primary timings.
Candidate/current process seven has a first 3,227 ms iteration with level-2 GC,
then 546/504/499/512 ms; process two stays 704–712 ms without level-2 GC.
This supports a heap/GC-history hypothesis, not a complete causal explanation.
Keep the expensive GC iteration and all unfavorable data. Do not promote pair
counting as an explanation or solution to the full 219 ms regression.

A potential next diagnostic is an explicit full-GC boundary intervention in
matched fresh processes, reporting collection costs separately. It has not been
run; no production forced-GC change, heuristic adjustment, benchmark cleanup or
further run was started. Await user discussion before extending the investigation.

### Full-GC intervention prepared only (2026-12-03)

At the user's request to prepare for a later run, tools/benchmark/gc-intervention/
now contains a balanced eight-process plan: main/none, candidate/none,
candidate/full, main/full, main/full, candidate/full, candidate/none, main/none.
It reuses the fixed 257-workload histories and exact fixtures from the prior
diagnostic. Only current public methods are used; no fallback-gate change.
An asserted AST wrapper leaves the historical context-worker source untouched.

The boundary follows normal target prechecks and precedes a new first-call
observation. Explicit gc(full=TRUE) cost, immediate multiplication and combined
cost are recorded separately. Later ordinary bench repetitions retain allocations,
per-iteration GC/time records and all GC iterations, but are secondary because
profiling/warm-up changes state. Do not equate faster post-GC medians with a
production optimization or hide the collection cost. Two observations per
condition are exploratory. Natural GC remains enabled; retained checks/fixtures
and dependency registries are not cleared.

Preparation validation finished successfully on both installed versions: all
257 preceding correctness workloads, exact target/reference/saved-main agreement,
and none/full boundary behavior with fake collector and clocks (zero/one
collector calls, one job call). Error propagation self-check passes. R/shell/Python
syntax checks pass. No target timing, experimental forced GC, daemon suspension,
benchmark process, new dependency or production change was started. Results and
source hashes are under the new directory; raw validation logs stay ignored.

Measurement remains queued until the user returns with idle mains power. The
supervisor is prepared to temporarily pause/restore a verified mediaanalysisd
PID under the previously authorized policy, with restoration protected even if
benchmark-process termination fails. It has not been run. Budget around half an
hour plus margin; the previous diagnostic took 35 minutes, and this plan has
more slower main-prefix replays. Preserve interrupted attempts and use fresh
processes/output directories. Do not start the full intervention automatically.

### Full-GC intervention launched (2026-12-03)

The user said "ok, go". AC power was verified. The current mediaanalysisd PID
88796 showed about 173% CPU; under the existing explicit authorization the new
supervisor verified identity, paused it (state T) and launched the eight-process
GC intervention. Execution session 10222; container-free local R processes.
Output/STAGE/supervisor.pid/supervisor.jsonl under
 tools/benchmark/gc-intervention/raw/measurement-1; driver log adjacent. User
source libraries remain frozen main d01bffe/candidate 5648f334. All first-call,
collection-cost and secondary-repeat measurements are automatic, followed by
summary generation. No production code/heuristic changes or overlapping work.

Wait for all eight processes and verify supervisor daemon-restoration event
before reporting completion. SIGTERM to the recorded supervisor PID stops the
benchmark process group and triggers protected restoration if the user requests
another stop. Do not silently resume an interrupted process or overwrite this
attempt. Expected runtime roughly 30–40 minutes, subject to prefix replay cost.

### Full-GC intervention complete (2026-12-03)

All eight processes completed successfully in about 33 minutes. mediaanalysisd
was restored; CPU time unchanged during suspension (32:15.43), supervisor exit0.
Nothing remains running. Exact target/reference/main-snapshot checks pass.
Results: tools/benchmark/gc-intervention/README.md, individual-runs.csv, summary.csv;
raw traces, iteration/GC records and restoration log remain ignored.

First-call medians: no explicit GC main485.5/candidate813.0 ms (+67.5%);
full-GC main475.5/candidate494.0 ms (+3.9%). Individual candidate calls809/817 ms
without versus498/490 ms after collection. Full collection costs candidate2.6125s
and main2.8615s; combined collection+first call3.1065/3.3370s. Keep these costs;
do not propose forced GC as a production performance fix. Candidate no-GC calls
spend only16/18ms collecting, so their excess runtime is not simply a GC pause
inside the call. The intervention supports a causal role of accumulated heap/
GC/resource state, without isolating generations, allocation, finalization/native
resources or another coupled mechanism. Only two observations per condition.

Secondary medians: candidate no-GC839.6/full-GC497.6 ms; main no-GC545.5/full-GC
484.3 ms. Preserve per-iteration observations and distinguish these later repeated
calls from primary first-call results. Residual post-GC overhead resembles earlier
preparation cost in magnitude, but cross-experiment component timings are not an
exact decomposition. No production change, further run, uniform-overhead claim
or cleanup was performed. Await discussion of scope/mechanism before more work.
