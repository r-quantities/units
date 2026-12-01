# Preparation, grouping, fallback and probing investigation

Investigation only; no package implementation or cutoff changes. Source version:
`957b684e761cd7673692d8ea384870da46574409` (its R/native source matches the
installed constructor candidate `6cbd521e5aaa3198115a356ac652affb8578e9ef`).

## Reproduction and scope

From the repository root, with the pinned benchmark environment restored:

```sh
Rscript --vanilla tools/benchmark/cost-investigation/run.R LIBRARY DEPS OUTPUT 1
Rscript --vanilla tools/benchmark/cost-investigation/run.R LIBRARY DEPS OUTPUT 2
Rscript --vanilla tools/benchmark/cost-investigation/probes.R LIBRARY DEPS OUTPUT
Rscript --vanilla tools/benchmark/cost-investigation/complexity.R LIBRARY DEPS OUTPUT
Rscript --vanilla tools/benchmark/cost-investigation/analyze.R OUTPUT
```

Run sequentially in quiet fresh processes. `LIBRARY` must contain the installed
candidate; `DEPS` is the pinned dependency library. `OUTPUT` is ignored `raw/` or
an external directory. No RDS results belong in version control. The runner
registers temporary equal-length alphabetic unit symbols in its own R process;
registration and fixture construction are excluded from measured operations.
Each symbol is an ordinary valid length unit with a distinct physical scale.
A separate control uses compound symbolic units to test that simpler metadata
does not silently stand in for all real workloads.

The two main processes reverse fixture, operation and stage order. Exploratory
cells use short windows, 2–6 iterations, include GC (`filter_gc=FALSE`), and force
GC before each cell. CSVs retain allocation and GC counts. They are exploratory
medians, not confidence intervals. Pauses/resumes and targeted confirmation runs
are documented with results. Component medians cannot be added to reproduce an
exact complete-operation timing.

Operations: dropping, scalar multiplication in both operand orders, addition,
equality, multiplication and representative division; conversion to metres;
constructor grouping and R versus native scalar assembly. The scalar constructor
control keeps the same ordinary grouping and normalization. It does **not**
replace the constructor with element-wise `set_units()` calls. The earlier
`as-units-investigation/` covers `as_units()`/`c.units`; that follow-up remains a
separate PR.

Fixtures cover length 1–10,000, few types through distinct types, balanced,
head-heavy and Zipf-like counts, random, periodic and homogeneous-block orders,
early/late reuse, correlated/independent operand pairs, first/last enriched
scalar, released quantities, and NULL. Actual joint group counts are recorded.
Large high-cardinality distribution/order fixtures concentrate on drop and
scalar arithmetic; the shuffled controls also include equality. Legacy
conversion above 1,000 values with more than 100 types is omitted because of
its expensive data-frame/rbind path; no conversion conclusion for those cells
is implied. Division covers selected small/medium shuffled cases.

## What the stages mean

- **prepare**: full native classification/eligibility scan and value extraction;
  arithmetic prepares both operands and expands recycling.
- **histogram**: cardinality/frequency calculation from fully prepared IDs,
  without allocating a list of element indices for each group. This is a
  benchmark alternative, not a production change.
- **partition**: construct index groups; conversion includes legacy-equivalent
  source-key encoding.
- **execution**: precomputed preparation/groups, ordinary methods and native
  scalar assembly. Does not include preparation or index grouping.
- **complete**: preparation, partition, forced grouped execution even when the
  current profitability heuristic would refuse it.
- **fallback**: original element-wise implementation for arithmetic/drop;
  the original **already grouped** implementation for conversion.
- **discarded**: preparation and partition followed by fallback; eligibility
  failure skips partition. This exposes the cost of abandoned work.
- **current**: the actual public package method, including guards/probes/replay.

Grouped benchmark kernels preserve ordinary arithmetic, stripping and conversion
policy. They assume the fixture's plain eligible shapes and intentionally omit
the package's complete guards/diagnostic-replay wrapper. Compare them with
`current`, not just `fallback`. No proposed sampler makes enriched elements
eligible. Raw observations are saved by the finalized runner; the existing
compatibility runner's errors-ID normalizer preserves sharing relationships.
Unsupported/error cells retain diagnostics, rather than disappearing from the
study.

## Probe experiments and their limits

Prefix, evenly spaced, random-without-replacement and randomized stratified
samples use identical positions for both arithmetic operands. Sizes 8–1,024 are
capped at full length. Random methods have 40 reproducible trials; deterministic
methods have one. The local RNG scope restores RNG kind and the exact prior
`.Random.seed`, including its absence. Its bookkeeping, indexing, subsetting,
native classification and histogram costs are included in probe timings.

Compared estimates: balanced finite-population occupancy inversion,
collision-derived effective cardinality, and singleton extrapolation. These are
**distribution assumptions**, not guaranteed estimates of distinct types.
The observed distinct count is only a lower bound on full cardinality. Empirical
operation/size curves are trained on balanced shuffled controls and checked
against held-out distributions, ordering and operand-pair structure.

Policy replay combines measured probe costs with measured complete/fallback
costs. This is a counterfactual cost estimate, **not an implementation benchmark**.
It even uses the measured fallback cost as a favorable calibration aid. A real
dispatcher would need a reliable prediction of that cost. Full-size probes get
no reuse credit in replay; a future implementation could reuse their complete
preparation. Group-count-only models ignore unit-policy complexity; held-out
errors are retained. Results must not justify a universal threshold or universal
sampling benefit.

### A bounded collision-free screen

`collision-bound.R` explores a stronger alternative to estimating cardinality
from the sample's distinct fraction. Let `N` be vector length, `K0` a proposed
cardinality break-even boundary and `m` the size of a simple random sample
without replacement. For **any** frequency distribution with at most `K0`
types, the probability of observing no repeated type is maximized when the
population counts are as balanced as possible.

To see why, write the probability as the coefficient of `t^m` in
`prod(1 + count[i] * t)`, divided by `choose(N,m)`. With two counts `a,b` and
fixed sum, balancing them increases `ab`; every affected polynomial coefficient
is nonnegative. Splitting a count to introduce another type also increases the
coefficient. Consequently balanced counts at `K0` give a distribution-independent
upper bound. The script computes it exactly in log space and exhaustively checks
all integer count partitions through `N=14`.

A possible screen chooses `m` from `N`, `K0` and a tolerated risk, then rejects
only if that sample is collision-free. This controls the chance of rejecting
**cardinality <= K0**, not the chance of losing a speedup: the latter also needs
a valid operation-specific cost boundary. No statistical claim here makes the
cost model universal. The bound applies to simple random samples of positions,
including joint operand pairs. It does not apply to a prefix, a deterministic
even grid, or the stratified sampler without another argument.

The replay uses a deliberately provisional `0.001` cardinality risk and a
sampling budget of 15% of full preparation. Those are investigation parameters,
not agreed performance tolerances. It tries 32 positions first; any repeated
type immediately abandons the screen and continues to full classification.
Otherwise it takes the larger qualifying sample. The samples may overlap but
are not incremental: both measured costs are charged. The rejection event is
a subset of the larger sample's collision-free event, so the bound remains
valid. A practical implementation could reuse per-call state, but none is added
here.

Fixed-size policy replays also include collision-free rejection without a risk
bound, to show why sample size still matters. Adaptive lower/upper-cardinality
bounds (`distinct <= K <= distinct + N - m`) supply a conservative comparison.
All continuations still require full eligibility validation.

The full-classification replay predicts remaining execution/index-grouping costs
from balanced shuffled controls and supplies each held-out fixture's measured
fallback cost as a favorable calibration aid. For arithmetic it charges the measured forced-grouped or
discarded-preparation path, plus histogram cost. Thus it conservatively charges
partition work even when a future histogram gate could reject before partitioning.
Dropping already exposes K directly in its native dictionary, so its replay
charges no histogram, uses the measured grouped kernel on acceptance and the
component estimate preparation + fallback on rejection, without a discarded split. Probe screens are compared with this same
classification gate, **not credited with gains from changing that gate**.
These are component-based counterfactuals; only the `current`, `complete`,
`fallback`, `discarded` and focused controls are directly timed operations.
Unweighted averages across the stress matrix do not represent production
workload probabilities. Forty random trials do not empirically establish a
0.001 tail probability; the analytic bound is what supports that claim.

These comparisons use the **current installed package**, not unchanged main.
Fallback arithmetic is the literal original `mapply` callback; fallback dropping
is `sapply`; fallback conversion is the retained legacy method, which itself now
calls the current optimized shared constructor. The constructor CSV's `previous`
label means a control with R scalar assembly and otherwise current guards and
normalization; it is not an installed historical package comparison.

The quantities matrix also retains repeated-operation context effects. The
separate `quantities-context.R` control runs fallback/public methods in fresh
processes, compares reusing versus renewing the inputs, and clears the previous
result before explicit GC. Construction occurs outside the timed interval. Its
single-call elapsed times are coarse for very fast operations and are intended
to diagnose growing arithmetic costs, not estimate microsecond dispatch overhead.

Cost interpolation abstains outside the measured balanced-control group-count
range. In particular, the reduced large-vector matrix does not train a
high-cardinality addition/multiplication/reverse-scaling curve at length 10,000;
those directly timed results remain available, but unsupported cost predictions
are NA. Adaptive/risk-bound replays require a complete measured cardinality range.
An unknown sample cost prediction continues to full classification. This avoids
silently extrapolating a few-group timing to thousands of unit pairs.

The explicit random seeds are **test-harness inputs**. A production sampler would
need randomness independent of the input while preserving the user's RNG stream,
plus an explicit way to reproduce checks. Resetting one fixed seed on every call
would make the positions deterministic and would not provide the stated
probability guarantee for arbitrary fixed input orderings. No production RNG
mechanism is implemented or benchmarked here; the timed local R scope is a
reference implementation whose cost includes preserving/restoring RNG state.

`fallback-controls.R` separately measures full diagnostic replay after an
ordinary operation fails, early versus late incompatibility, and supported matrix
operands in both orders. These are different from native eligibility rejection:
preparation may succeed and ordinary grouped execution may be partly completed
before the original method must replay the diagnostic. `confirm-drop.R` and
`confirm-arithmetic.R` retain the production result guards and handlers while
removing only profitability screens. Their A/B/B/A blocks are direct timings,
not component-sum predictions.


## Execution history and tooling corrections

The first exploratory process was interrupted after a saved checkpoint to reduce
large high-cardinality operation cells; incomplete cells were not used. All
published main cells have both process observations. The first 89-fixture sweep
completed its operation cells but stopped at an AST-rewriting error in the R
constructor control (NULL call arguments were inadvertently deleted). The
rewriter was corrected; constructor controls and three additional metadata/
quantities fixtures were completed after the reverse-order sweep. Package source
was unchanged throughout. Constructor results now have both session observations.
Early first-process cells used all.equal with attributes; the finalized runner
and the complete reverse-order sweep use the sharing-aware exact record check.
Raw observations for every combination are available from the finalized runner.

Postprocessing was corrected to handle a one-point scalar calibration curve and
to abstain outside measured cardinality support. These corrections did not rerun
or change operation timings. Direct guard-preserving controls are separate
fresh processes; their four blocks strengthen selected comparisons rather than
making the entire exploratory matrix a precision experiment.

`sh tools/benchmark/cost-investigation/run-all.sh LIBRARY DEPS OUTPUT` runs the
finalized workflow sequentially, including focused guards, diagnostic replay,
matched quantities histories, read-only covariance-registry observations and
postprocessing. Run from the repository root. Plots are generated in ignored
OUTPUT, not committed. CSVs beside the report are published from raw observations;
individual random trials and original logs remain in ignored OUTPUT.


The focused drop confirmation uses synthetic symbolic tokens because ordinary
`drop_units.units` does not consult the unit registry. Main sweep fixtures use
registered valid units, and the compound-unit control uses ordinary real units;
both corroborate the missed-gain finding. The synthetic stripping fixtures must
not be reused as valid conversion/arithmetic fixtures.
