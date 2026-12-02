# Isolated follow-up of the other slower workloads

**No full benchmark was rerun.** Fifty selected workloads were each measured in
four separate, fresh R processes, in main/candidate/candidate/main order. Every
isolated result matches the original unchanged-main full-benchmark result. Raw
results, with only recognized errors identity tokens normalized for sharing,
also agree across all four processes for each case. No package implementation
or heuristics changed.

## Findings

Times below are milliseconds, except where explicitly stated. Values are medians
of two per-process medians per version. Repeat envelopes are observations, not
confidence intervals or significance tests.

| Workload | Main | Candidate | Isolated change | Full-run change |
|---|---:|---:|---:|---:|
| 10,000 / 2,000 types: shuffled multiplication | 584.91 | 572.18 | -2.2% | +34.1% |
| 100 / 8 types: shuffled multiplication | 4.196 | 4.350 | +3.7% | +23.9% |
| 10,000 / 2,000 types: `as_units()` | 457.54 | 445.90 | -2.5% | +29.1% |
| 100 / 8 types: `as_units()` | 3.222 | 3.219 | -0.1% | +31.5% |
| 100 / 2 types: `as_units()` | 3.189 | 3.195 | +0.2% | +19.2% |
| 10,000 / 2,000 types: 100 repeated `[` calls | 0.294 | 0.297 | +1.0% | +214.1% |
| Same fixture: 100 repeated `[[` calls | 0.0325 | 0.0321 | -1.2% | +87.4% |
| 100 / 8 types: single `[[` | 0.000369 | 0.000349 | -5.6% | +133.3% |
| Quantities division, 100 elements | 1,306 | 1,343 | +2.8% | +4.8% |
| Quantities scalar-left multiplication, 100 elements | 1,278 | 1,272 | -0.5% | +2.8% |

The large shuffled-multiplication slowdown, the `as_units()` slowdowns and the
large list-access regressions do **not** reproduce in these isolated conditions.
That is not proof that the original observations are irrelevant or fixed. This
experiment changes preceding-workload history, retained observations and GC
conditions, and runs at a different time from the original full comparison.
Full-workflow/GC and environmental explanations remain open; do not infer an
exact cause solely from the absence of an isolated slowdown.

Medium-eight shuffled multiplication retains a smaller, consistent penalty:
main 4.186–4.205 ms versus candidate 4.340–4.360 ms, about 0.154 ms. Its original
24% penalty is not reproduced at that magnitude. The public candidate attempts
preparation/grouping before the low-reuse fallback; this is a plausible source
of residual work, but the control does not apportion the cost among its stages.

## Small arithmetic: residual overhead persists

| Example | Main (microseconds) | Candidate (microseconds) | Extra time |
|---|---:|---:|---:|
| Empty multiplication | 5.56 | 6.89 | 1.33 |
| Empty addition | 6.05 | 7.81 | 1.76 |
| Scalar multiplication | 54.05 | 55.86 | 1.81 |
| Scalar addition | 46.47 | 48.83 | 2.36 |
| Ten elements / eight types: multiplication | 484.53 | 511.89 | 27.36 |
| Ten elements / eight types: addition | 433.17 | 464.91 | 31.74 |

All eleven empty arithmetic cells are slower with non-overlapping observed
ranges: roughly +19–32%, but only +1.2–1.9 microseconds. Ordinary scalar arithmetic
adds between essentially zero and 2.8 microseconds (roughly 0–6%); most observed
ranges do not overlap. The scalar unknown-NULL case adds about 2 microseconds
(+30%) because its legacy operation is particularly short.

For ten elements / eight types, the eleven arithmetic cases plus known-NA scaling
are slower by about 20–33 microseconds (+2.4–7.3%), with non-overlapping observed
ranges. Those regular fixtures have low reuse, so they pay preparation/dispatch
work without getting a successful grouped operation. Empty/scalar calls return
from the grouped helper before native preparation, but still pay the outer
selection and helper-call overhead. These are credible targets for cheap path
selection improvements; they do not justify rewriting ordinary unit arithmetic.

## Basic access and quantities

The large repeated-list-access regressions are absent. Small-two repeated `[`
has a residual +1.5%, about 4.3 microseconds per **100-call loop** (0.043 per call).
Other selected access cells have small differences with overlapping ranges or
favor the candidate. This supports investigating full-run context before
changing basic list implementations, which remain unchanged.

Quantities division has overlapping observed ranges (main 1,288–1,325 ms,
candidate 1,321–1,365 ms). Scalar-left multiplication is near baseline. Their
absolute costs differ from the full sequence because each workload now starts
in its own process with much less uncertainty-propagation history. Errors and
other attributes are retained during timing; no dependency registry is cleared
artificially. These observations do not establish uniformly zero overhead.

## Method and reproduction

- Exact installed versions from the full comparison: unchanged main `d01bffe`
  and candidate `1597949`, separate libraries, R 4.5.2/macOS arm64 and the same
  pinned dependencies. Temporary idle-sleep protection is used by the caller.
- `prepare.R` declares the 50-case selection before timing and extracts each
  original expected result. The previous large unknown-NULL investigation is
  not repeated. The expensive, broadly overlapping +1% large shuffled-division
  cell is not included. Other overlap cases are included where useful controls.
- `worker.R` loads the original runner's fixture/job definitions verbatim. It
  replays earlier fixture RNG draws without executing earlier scenarios or jobs.
  Each process constructs its selected scenario, executes **one** selected job,
  compares it with its saved full-run expected result and its existing reference,
  then times it. Other inputs from that scenario remain live, but there are no
  retained outputs from preceding workload cases.
- Expected comparison objects are released and an explicit GC is run before
  timing. This is intentionally a quiescent isolated setup, not an exact replay
  of the original full-run heap state. The current case's raw result and decoded
  result remain live, and both versions follow the same procedure.
- The original bench parameters remain fixed: 0.2-second target, minimum five
  iterations, maximum 2,000, check=FALSE, filter_gc=FALSE. Comparisons are serial.
  Cheap cases can hit the iteration cap before the target duration.
- Original full-run slowdowns are retained unchanged alongside these results.
  No numerical acceptance tolerance has been introduced.

From the repository root, using the existing separate exact-version libraries:

```sh
caffeinate -i sh tools/benchmark/isolated-slowdowns/run.sh MAIN_LIBRARY \
  CANDIDATE_LIBRARY DEPENDENCY_LIBRARY tools/benchmark/isolated-slowdowns/raw
Rscript --vanilla tools/benchmark/isolated-slowdowns/summarize.R \
  tools/benchmark/isolated-slowdowns/raw
```

The `caffeinate` prefix is specific to macOS and temporary. This workflow requires
the original full-comparison expected-result RDS in ignored raw storage.

[All 50 comparisons](comparison.csv), [all 200 timing observations](all-runs.csv),
[non-overlapping slower observations](consistent-slowers.csv),
[validation](validation.txt). Raw typed results, errors-sharing records,
per-iteration times/GC and per-process session details remain in ignored `raw/`.

## Next priorities

The clearest isolated overhead is now empty/scalar/small-many-type arithmetic,
plus the smaller medium-eight shuffled-multiplication penalty. Addressing cheap
path selection is more directly supported than a new general probing scheme.
Before treating the large full-run regressions as resolved, investigate their
original retained-state/GC context. Per the user's instruction, another full
benchmark run is deferred; no implementation change was made here.
