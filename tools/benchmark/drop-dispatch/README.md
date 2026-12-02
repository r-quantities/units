# Small drop-dispatch experiment (2026-12-02)

Read-only follow-up: choose a simple N/K gate without optimizing a statistical
probe. Package code and dispatch rules are unchanged.

## Findings

A reasonable first revision is to remove the 256-element prefix screen while
retaining the existing N < 16 bypass and K <= N/2 execution gate. Every tested
eligible fixture with K <= N/2 benefits from grouping, including half-distinct
inputs. Every all-distinct fixture favors element-wise execution. This supports
a conservative first rule, not an optimal or universal crossover.

Median elapsed times across four blocks, milliseconds:

| N | K | Shape | Current public | Element-wise | Full preparation + grouped kernel |
|---:|---:|---|---:|---:|---:|
| 8 | 1 | shuffled | 0.069 | 0.069 | 0.022 |
| 8 | 8 | shuffled | 0.069 | 0.067 | 0.086 |
| 16 | 8 | shuffled | 0.093 | 0.130 | 0.090 |
| 64 | 8 | shuffled | 0.110 | 0.526 | 0.103 |
| 300 | 8 | shuffled | 0.192 | 2.382 | 0.144 |
| 300 | 150 | shuffled | 1.550 | 2.314 | 1.482 |
| 10,000 | 8 | shuffled | 2.065 | 90.368 | 2.099 |
| 10,000 | 2,000 | dominant block last | 85.549 | 85.473 | 23.045 |
| 10,000 | 5,000 | shuffled | 88.588 | 90.286 | 55.963 |
| 10,000 | 5,000 | dominant block last | 87.363 | 86.665 | 54.039 |
| 10,000 | 10,000 | shuffled | 87.731 | 88.347 | 108.744 |

For N=300/K=8, preparation costs 0.051 ms and remaining grouped execution
0.091 ms, versus 2.382 ms element-wise. For N=10,000/K=8 those components
are 1.700 and 0.236 ms, versus 90.368 ms element-wise. At N=10,000/K=5,000,
preparation is 2.368 ms and remaining grouped execution 52.013 ms, versus
90.286 ms element-wise. Independently measured component medians do not
necessarily add to the complete-operation median.

The few-type regime already works very well at large N. The revision mainly
removes redundant probing at medium N and recovers missed reuse at larger K or
unfavorable ordering. The N=8/K=1 opportunity exists, but changing the N<16
bypass is a separate choice; this small experiment does not justify tuning it.

### Cost when classification is discarded

A separate balanced control explicitly times full preparation followed by
sapply(), keeping prepared data alive during fallback. At all-distinct N=10,000,
fallback is 93.296 ms and preparation plus fallback 99.545 ms: +6.248 ms (+6.7%).
All four paired blocks are unfavorable (additional 2.63–6.65 ms). This is a real
tradeoff; removing the prefix screen does not have uniformly negligible cost.
The current public path in the first experiment rejects this input using its
prefix, so those timings must not be mixed into a precise cross-session ratio.
At N=300 the supplemental medians are 2.423 and 2.530 ms (+0.106 ms); blocks
are less consistent. See discarded.csv for all observations.

This supports a simple implementation experiment, conditional on acceptance of
the measured high-diversity penalty. No numerical overhead tolerance has been
agreed. A sophisticated random probe is not warranted by these results alone.

## Method and limitations

- 21 plain-double fixtures: N=8,16,64,300,10,000; K=1,8,N/2,N where distinct;
  plus dominant-last N=10,000/K=8,2,000,5,000. Balanced inputs are shuffled.
- Four sequential balanced stage-order blocks in one fresh R process. Each stage
  uses bench::mark(min_time=.05, min_iterations=5, max_iterations=500,
  filter_gc=FALSE), preceded by explicit GC. This is a small local experiment,
  not independent process replication or a significance test.
- Installed candidate 15979491ccff0a871ba9b6c6035676537bfe63ba from the full
  comparison, R 4.5.2, pinned benchmark dependencies. See session.txt.
- Preparation uses the installed native helper. The grouped kernel mirrors the
  production partitioning, ordinary-method delegation, result guards, warning/
  message/error handling and reconstruction. The prototype complete call
  includes full preparation but omits the public dispatch and outer container
  checks: these timings are not exact predictions of a future public method.
- Each fixture checks exact equality of grouped and current results with sapply.
  The supplemental fallback experiment has five all-distinct fixtures, also
  checked for exact equality. No full package or compatibility suite rerun;
  package implementation is unchanged.
- Unit labels are synthetic structural symbols: ordinary dropping does not parse
  them. Results do not establish invariance to more complex symbolic metadata,
  method overrides, enriched inputs or late eligibility failure. Those retain
  correctness fallbacks and need validation if implementation changes.
- No samples between K=N/2 and K=N: no claim about the best boundary there, or
  about all frequency distributions at the same N/K. Retaining K<=N/2 avoids
  requiring that investigation for an initial conservative revision.
- CSVs retain all measurements, bench-visible allocations and GC counts. They
  are not native/peak-memory measurements. No RDS outputs were generated.

## Reproduction

Run from the repository root, supplying the installed candidate library and
pinned dependency library:

```sh
Rscript --vanilla tools/benchmark/drop-dispatch/run.R LIB DEPS tools/benchmark/drop-dispatch
Rscript --vanilla tools/benchmark/drop-dispatch/fallback.R LIB DEPS tools/benchmark/drop-dispatch
```

[All stages](runs.csv), [summary](summary.csv), [discarded preparation](discarded.csv).

## Integrated implementation and validation

The prefix probe is now removed from `R/mixed.R`. Full classification is followed
by the existing K<=N/2 gate; public N<16 fallback, eligibility checks, ordinary
method delegation and result/diagnostic fallbacks are retained. Regression tests
cover late reuse, both orderings, the exact reuse boundary and short-vector
bypass. The old prefix test used integer scalars (ineligible for batching); its
fixture now uses doubles so it actually exercises the profitability decision.

Four fresh processes in before/after/after/before order compare the frozen
previous candidate with this installed change, using `integrated.R` and the
same dependency library. Only these four fixtures were timed; no full benchmark
was rerun. Checks and other timing jobs finished before these controls started.
Median of the two per-process medians, milliseconds:

| N | K | Shape | Before | After |
|---:|---:|---|---:|---:|
| 300 | 8 | balanced | 0.200 | 0.152 |
| 10,000 | 2,000 | dominant-last | 89.652 | 23.676 |
| 10,000 | 5,000 | balanced | 91.857 | 57.290 |
| 10,000 | 10,000 | balanced | 92.166 | 94.382 |

The all-distinct result is +2.4% in this small installed comparison, with
observed ranges overlapping (before 91.34–92.99, after 91.63–97.13 ms).
Retain the earlier +6.7% discarded-preparation control too; it compares different
paths and is not superseded by this repeat. Two observations per version do
not establish statistical significance. All four fixtures match sapply exactly.
See `integrated-1.csv` through `integrated-4.csv` for allocations/GC and repeats.
Reproduce by invoking integrated.R with LIB DEPS OUTPUT ROLE BLOCK in the above
four-process order. Before library: frozen 1597949; after: current installed source.

Validation after integration:

- Host R 4.5.2 package suite: 1,140 expectations, no failures, warnings or skips.
- R 4.6.2 Linux package check suite: 1,144 expectations, no failures/warnings/skips.
- All 231 compatibility cases match unchanged main on both R versions, including
  diagnostics, attributes and normalized errors identity-sharing, no optional skips.
- Host package check: no errors/notes, three previously recorded warnings
  (Apple compiler warning-option mismatch and two missing-built-vignette warnings).
- Linux package check: no errors/notes, the same two missing-built-vignette warnings.
- Released quantities 0.2.4 check on R 4.6.2: Status OK, 725 test expectations,
  no failures/warnings/skips. errors 0.4.5 remains installed unchanged.
- Broader reverse-dependency validation remains pending before a PR.

Raw logs, installed libraries, build tarball and binary check results are outside
version control at `/tmp/units-drop-dispatch-validation/`. Existing benchmark
sessions were not modified. No full benchmark rerun or broader revdep rerun.
