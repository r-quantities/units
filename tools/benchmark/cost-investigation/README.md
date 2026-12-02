# Preparation, grouping, fallback and probing: findings

**Full classification should be the default starting point; the current prefix
screen and universal two-elements-per-group cutoff both miss worthwhile gains.**
Random probing is promising for large-vector `drop_units()` fallbacks, with a
length-dependent sample and an explicit uncertainty/cost budget. It is not yet a
validated production dispatcher. No package implementation or heuristics changed.

This study compares the current installed package with its retained fallback
methods and forced grouped execution, **not unchanged main**. It covers 92
fixtures and 534 operation/fixture checks in each of two fresh-session sweeps,
with reversed fixture/operation/stage order. The first sweep was resumed from
checkpoints; every published main cell has both observations. All checks pass. Longer A/B/B/A controls
retain the actual production guards. See [methods, scope and reproduction](METHODS.md)
and [environment](session.txt). Measurements are from R 4.5.2, macOS arm64,
bench 1.1.4, quantities 0.2.4 and errors 0.4.5.

## 1. Preparation matters, but sampling cannot remove it from successful grouping

For 10,000 elements and eight types, medians across the two sweeps are below.
Arithmetic operands are correlated here, giving eight joint pairs. Times are ms.

| Operation | Full preparation | Index partition | Grouped execution | Complete grouped kernel | Actual public method | Fallback |
|---|---:|---:|---:|---:|---:|---:|
| Drop units | 1.74 | 0.10 | 0.12 | 2.03 | 2.09 | 82.57 |
| Multiply by scalar | 1.97 | 0.36 | 0.87 | 3.15 | 3.29 | 522.56 |
| Scalar on left | 1.73 | 0.36 | 0.93 | 3.17 | 3.23 | 501.08 |
| Add, matching units | 3.68 | 0.38 | 0.64 | 4.86 | 4.91 | 145.04 |
| Equality | 3.61 | 0.39 | 0.37 | 4.65 | 4.59 | 337.87 |
| Multiply mixed operands | 3.60 | 0.37 | 0.83 | 5.08 | 5.18 | 418.03 |
| Convert to metres | 1.78 | 0.34 | 1.74 | 3.97 | 4.21 | 37.80 |

These are separately measured medians; they are not additive identities. Kernels
omit some public guards and plumbing. The guarded controls below establish the
important whole-operation findings. Conversion's partition kernel also performs
an extra source-key encoding pass; use public timings for its complete cost.

Preparation dominates several few-group operations. It also depends on symbolic
complexity: at 10,000 elements / 2,000 compound types, one operand's preparation
was about 4.9–5.1 ms, versus roughly 2 ms for short single-symbol metadata.
Do not model preparation from length and type count alone. The compound controls
use ordinary real units in a fresh default unit registry; they are robustness
workloads, not a pure isolated effect of token count.

Sampling can avoid a full scan **when choosing fallback**. It cannot replace full
eligibility validation for grouping: late errors/metadata/NULL must still be
found. Thus every continued grouped call pays for its probe in addition to full
preparation, unless the implementation explicitly reuses sampled work.

## 2. The current prefix screen loses substantial real gains

The following are directly timed, guard-preserving controls. “Forced” removes
only profitability screens. Medians are across four balanced blocks, in ms.

| Drop workload | Fallback | Current | Forced grouped |
|---|---:|---:|---:|
| 300 values / 8 types | 2.370 | 0.203 | 0.152 |
| 10,000 / 5,000, balanced shuffled | 82.527 | 82.458 | 53.303 |
| 10,000 / 2,000, dominant block first | 81.621 | 21.779 | 21.813 |
| Same frequencies, dominant block last | 82.000 | 82.046 | 21.935 |

The 300-value probe scans 256 values, then scans all 300 again. It adds about
0.051 ms to this fast path: removing it cuts the elapsed time by about 25%.
A reference prefix probe of 256 costs about 50 microseconds; a complete native
scan of these 300 values also costs about 50–60 microseconds.

At 10,000 / 5,000, the small sample looks almost distinct although every type is
used twice. Randomizing the same 256-position / 98% rule does not fix that:
it rejected profitable grouping in **85% of the 40 random trials**. Its sample
distinct fraction is not the population distinct fraction.

Ordering is independently important. Moving the dominant block changes current
performance by almost 4x while forced grouping stays near 22 ms. Periodic inputs
also defeat prefix screening: the compound 10,000 / 2,000 control took 82 ms
currently versus a 25.5 ms grouped kernel, although every type occurs five times.
Evenly spaced sampling avoids some prefix failures, but deliberately aligned
fixtures defeat it too. Random/stratified probes help ordering bias; neither
makes an occupancy model correct under arbitrary frequency skew.

## 3. Reuse thresholds depend on ordinary operation costs, including conversion

In the guarded arithmetic confirmation, each operand has 100 types, but their
independent ordering creates **6,345 joint pairs** among 10,000 positions.
The current average-two-elements cutoff refuses all three cases below.

| Operation | Fallback | Current | Guarded grouping |
|---|---:|---:|---:|
| Addition with converted operand units | 485.1 | 498.9 | 428.7 |
| Equality | 416.5 | 453.7 | 302.4 |
| Multiplication | 426.3 | 443.5 | 379.0 |

Counting each operand's types separately would report only 100, which is not the
execution group count. Probe the **same positions in both operands** and count
pairs. Conversely, pair count alone does not determine cost: ordinary addition
with matching metadata is much cheaper than addition requiring conversion.
A boundary learned from matching-unit addition cannot safely stand in for all
addition workloads. The held-out group-count-only predictions retain large
errors; unsupported extrapolations are NA, not guessed constants.

Use two separate decisions:

- Before preparation: compare `preparation + partition + execution` with fallback.
- After preparation is sunk: compare the **remaining** partition/execution cost
  with fallback. Do not charge preparation a second time in that decision.

For arithmetic, a histogram from prepared IDs can avoid allocating index groups
just to reject grouping. Dropping already exposes its exact type count as the
native dictionary length and already applies its full-count gate before
partitioning; it does not need another histogram. In the eight-type 10,000-value controls it costs about
0.06–0.16 ms, versus 0.10–0.39 ms for partitioning. Returning counts during native
classification may be better still, but has not been implemented or timed here.
This is a more direct first improvement than introducing statistical sampling.

## 4. Fallback has several very different costs

Eligibility rejection is position-dependent. First-element enrichment rejects
quickly; last-element enrichment pays almost a full scan. Both remain on the
original metadata-preserving path. Matrix operand order also changes preparation:
at length 300, the grouped attempt costs about 0.059 ms for a matrix on the right
versus 0.007 ms on the left. Complete matrix fallbacks were near 14.5–14.7 ms;
these small differences do not establish a consistent whole-operation penalty.

Diagnostic replay can be much more expensive than eligibility rejection:

| Addition with one incompatible element | Fallback | Current | Grouped attempt before replay |
|---|---:|---:|---:|
| 300 values, first element | 0.070 | 0.279 | 0.209 |
| 300 values, last element | 4.267 | 4.767 | 0.471 |
| 10,000 values / 2,000 types, first element | 0.076 | 4.869 | 4.767 |
| Same size/types, last element | 150.773 | 222.586 | 66.121 |

The last case completes many ordinary grouped operations before replaying the
original error. All six diagnostic/matrix fixtures match fallback values,
structure, warnings/messages and error classes/messages. Retain the unfavorable
costs; do not describe all fallbacks as negligible. Profitability sampling is not
a replacement for ordinary unit policy and should not introduce duplicate
compatibility guards to avoid these errors.

Released quantities has an additional **process-history effect**. In the bulk
300-value scale controls, fallback/public/discarded medians span roughly
9.7–35.9 seconds although native rejection takes only 1.4–2 microseconds.
Isolated matched histories show the same growing curves in both methods.
Renewing inputs and clearing prior results does not reset that history.

A read-only registry control with errors 0.4.5 found 240 empty registry entries
remaining after eight ten-value calls, clearing all inputs/results and two GCs;
covariance links had been removed. The installed `ids()` implementation scans
registry names. This supports a dependency-state explanation for growing work,
without claiming a complete diagnosis of registry cleanup. No dependency state
was cleared artificially and no errors were stripped. Use fresh R processes
and matched arithmetic histories for quantities comparisons; fresh inputs alone
are insufficient. The underlying dependency issue is a separate follow-up.

## 5. What probing is promising?

**A random collision-free screen is worth a focused prototype for large
`drop_units()` calls. A general cardinality estimator is not ready to drive all
operations.**

Prefix and evenly spaced samples can be biased by ordering. Even a random sample
cannot infer arbitrary unseen frequency tails from a simple distinct fraction.
For a 10,000-value vector with 9,000 types and a dominant type, random samples of
256 gave average estimates of about **1,144 types** under balanced occupancy and
**113 effective types** from collisions. Singleton extrapolation happened to be
near 9,000 here, but overestimates balanced repeated populations. None is a
universal distinct-count estimator.

A narrower test can avoid that assumption. For a chosen boundary `K0`, the
probability that a simple random sample contains **no repeats** is maximized by
balanced population counts among all frequency distributions with at most `K0`
types. We derive and compute that bound, and exhaustively validate it against
all integer count partitions through length 14. It applies to joint pairs too.

A possible dispatcher would:

1. Skip probing when its expected cost is too large relative to a full scan.
2. Try a small random sample; a repeat means abstain and fully classify.
3. Otherwise extend to a sample size chosen from total length, `K0` and a risk
   budget. Reject grouping only if the larger sample remains collision-free.
4. On continuation, validate every element and apply an operation-specific gate.

The exploratory replay uses a 32-position first sample, up to 1,024 positions,
a 0.001 cardinality risk, and a 15%-of-preparation sampling budget. These are
**study parameters, not agreed cutoffs or performance tolerances**. They skip
small-vector probing. Relative to the same full-classification dispatcher,
large drop workloads showed about 0.037 ms extra with obvious reuse, about
0.314 ms extra at 5,000 types, and an estimated 2.7 ms saved for all-distinct
input (about 3% versus the no-probe classification baseline). The worst replay overhead among active drop cases was about 2%.

Those are **counterfactual estimates**, not an implemented helper's timing.
They use favorable fallback-cost calibration and component kernels, and include
one unfavorable all-distinct scalar-multiplication replay of about 1.6%.
Arithmetic did not show a comparably robust sampling benefit. Forty trials do
not establish a 0.001 tail probability; the analytic bound supports the
cardinality statement, conditional on genuine random sampling.

Crucially, the bound controls mistaken conclusions about `K <= K0`, **not lost
speedups when the cost boundary is wrong**. The production design would need
independent private randomness, preserved user RNG state and reproducible tests.
Resetting a fixed seed on each call does not give the claimed guarantee for
arbitrary input ordering. The reference sampler preserves RNG kind and seed,
including absent seeds and a non-default RNG kind; it is not a production RNG
design. See [sample sizes](collision-sizes.csv) and [full caveats](METHODS.md).

## Practical priorities after review (2026-12-02)

The objective is to optimize cases where the choice materially changes complete
operation cost, rather than develop an optimized probe for every operation.

1. **Avoid probing clearly profitable grouped calls, especially small vectors.**
   The 300-value/eight-type control improves from 0.203 to 0.152 ms simply by
   removing its redundant probe. Preparation itself is the main remaining cost
   in many few-group calls; probing cannot remove their full eligibility scan.
2. **Recover profitable grouping rejected by current rules.** This is the largest
   demonstrated opportunity: about 82 -> 22 ms with late dominant reuse, 82 ->
   53 ms at 5,000 types, and 454 -> 302 ms for guarded equality at 6,345 pairs.
   Use actual joint pairs and ordinary operation costs. Full classification is
   the reference alternative; after it is sunk, compare remaining work with
   fallback rather than charging preparation again.
3. **Retain cheap execution gates where always grouping is materially slower.**
   Exploratory all-distinct addition at length 300 takes 8.32 ms grouped versus
   4.04 ms fallback; multiplication/division are about 33% slower grouped there.
   Guarded all-distinct dropping at length 10,000 is about 103 versus 83 ms.
   Equality may permit a simpler rule, but needs guarded validation and an
   explicit decision on acceptable overhead. No numerical tolerance is agreed.
   For arithmetic, investigate pair counting before index allocation and share
   that work with later partitioning. Drop already knows K from its dictionary.
4. **Treat sophisticated probing as optional follow-up.** First compare it with
   the improved no-probe decision. A perfect screen can save only preparation
   otherwise discarded before fallback; the bounded random collision screen's
   estimated all-distinct drop saving is about 2.7 ms, much smaller than the
   missed-grouping gains above. Do not adopt exploratory cost interpolation,
   risk/budget values or a universal diversity cutoff as production constants.
5. **Do not add this diversity screen to conversion or construction.** Conversion
   fallback is already grouped. Constructor grouping/ordinary normalization is
   needed by both R/native assembly paths: at 10,000 / 2,000 types, normalization
   took about 378 ms, while native assembly took 3.1 ms versus 20.4 ms in R.
   Sampling cannot remove that shared work. Shared ordinary `c.units` remains
   the previously documented separate-PR follow-up.

Before implementing these priorities, run the full current-package benchmark
against unchanged main with the same runner, fixtures and pinned dependencies.
That comparison measures the optimizations already integrated, including the
existing provisional heuristics; it does not measure the proposed changes above.

After an agreed implementation, rerun package/compatibility checks on R 4.5 and
R 4.6, released quantities checks and the broader reverse-dependency suite before
a PR. This investigation changes only tooling/documentation; it does not
constitute new package or reverse-dependency validation.

## Evidence and limits

[Component timings](components.csv), [complete operations](operations.csv),
[guarded dropping](drop-confirmation.csv), [guarded arithmetic](arithmetic-confirmation.csv),
[diagnostic replay](fallback-controls.csv), [compound units](complexity.csv),
[construction](constructor.csv), [quantities histories](quantities-context.csv),
[registry observation](quantities-registry.csv), [held-out models](held-out.csv),
[probe estimates](probe-estimates.csv), [fixed screens](probe-summary.csv),
[adaptive bounds](adaptive.csv), and [bounded collision replay](collision-screen.csv).

Raw per-process timings, allocations/GC, random trials, observations preserving
errors identities, diagnostic records, logs and the generated plot remain in
ignored `raw/`. Reported allocations are R-profiled allocation, not total memory
or the native dictionary's complete heap use. Short sweep windows and two
sessions are exploratory; focused controls strengthen selected findings but do
not establish universal break-even constants. Division is sampled on smaller
shuffled cases; conversion here uses a common target, not a complete target-pair
factorial. See methods for explicit omissions, source/control definitions and
resume history. Unfavorable measurements are retained.
