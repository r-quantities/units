# Full-GC boundary intervention — complete

The authorized eight-process measurement is complete. Production code, existing
heuristics and prior diagnostic results are unchanged. This follows the context-preserving
multiplication study: candidate fallback can stay slow when preparation is bypassed,
while one full collection was followed by near-main iteration times.

Read the [completed findings](#completed-findings) for the outcome. Preparation
and launch notes below are historical. The user agreed to retain the extreme-case
limitation and stop deeper investigation for this PR; no further run is queued.

## Controlled experiment

Eight independent fresh R processes replay the same recorded prefix as the
previous diagnostic (257 workloads; fixed iteration counts per installed version).
Only the target's explicit full-GC condition changes:

| Process | Installed version | Boundary condition |
|---:|---|---|
| 1 | Main | No explicit collection |
| 2 | Candidate | No explicit collection |
| 3 | Candidate | Full collection |
| 4 | Main | Full collection |
| 5 | Main | Full collection |
| 6 | Candidate | Full collection |
| 7 | Candidate | No explicit collection |
| 8 | Main | No explicit collection |

Both versions use their current public multiplication method. There are no direct-
fallback or preparation-only replacements in this experiment. Fixtures, preceding
operations, retained results, target prechecks and dependency versions match the
previous diagnostic. Histories remain version-specific: this controls the GC
intervention within each version, not all differences between main and candidate.

The boundary is after the ordinary target result/reference checks and retained
snapshot, immediately before a new first-call observation. Full condition invokes
`gc(full=TRUE)` once; control invokes no collector. Automatic GC remains enabled
in both. No error registry/cache is cleared and no retained fixture/check is removed.

## Avoid hiding the collection or a warm-up call

The primary observation is one complete multiplication immediately after the
boundary, using proc.time()/gc.time(). No allocation profiling or extra target
warm-up occurs between the explicit collection and that call. The first result
is retained through the secondary block in both conditions. Its exact result is
compared after measurement, avoiding reference allocations at the boundary.

Outputs distinguish:

- Time spent at the boundary, including the explicit collection.
- First-call elapsed/CPU/GC time.
- Combined boundary plus first-call cost.
- A secondary bench::mark block with the original five-minimum-iteration setup,
  allocations, per-iteration elapsed times and GC levels, including GC iterations.

The secondary block intentionally runs later: bench's normal allocation-profile
call and preceding first call can change heap state. Its median is not the first-
call observation, and neither its GC block totals nor the first-call collection
cost should be silently omitted from an end-to-end interpretation. A lower
post-GC median alone is not evidence that forcing collection is a useful production
optimization. No such production change is proposed.

## Implementation and validation

worker.R parses the existing multiplication-context/worker.R and injects three
asserted seams: boundary/first-call observation, result saving, and validation.
Existing prefix, input hashes, power guard, fixture/reference checks and source
assertions remain shared. AST seam counts must equal one; changes fail loudly.
All original scripts and raw diagnostic observations remain unmodified.

self-check.R uses fake clocks/collector to verify collection count/order, exact
result preservation and propagation of a collection error without executing the
job. Validate mode additionally replays the original correctness-only prefix on
each installed version and exercises both boundary conditions on the actual
10,000-element/9,994-pair fixture with the fake collector/clocks. It performs no
bench::mark calls and no experimental forced collection. Ordinary automatic GC
is not disabled. No timings are inferred from these validation runs.

## Ready-to-run inputs

Uses existing frozen installed libraries:

- Main d01bffe2afbb8a3b48ded76963fdc0d463eda0bc:
  /tmp/units-final-benchmark-20261203/main-library
- Candidate 5648f334b07459dc32143ec5c77df68232ebae7b:
  /tmp/units-final-benchmark-20261203/candidate-library
- Pinned dependencies: tools/benchmark/environment/renv/library/macos/R-4.5/aarch64-apple-darwin20
- Shared immutable replay inputs: tools/benchmark/multiplication-context/raw/input

If rebuilding on another machine, restore these revisions/dependencies and use
multiplication-context/prepare.R with the saved full-comparison observations.
Do not substitute a different build silently. RDS inputs/outputs stay ignored.

All commands run from the repository root. Battery-safe preparation checks:

```sh
Rscript --vanilla tools/benchmark/gc-intervention/self-check.R
Rscript --vanilla tools/benchmark/gc-intervention/worker.R \
  LIB DEPS tools/benchmark/multiplication-context/raw/input \
  tools/benchmark/gc-intervention/raw/validate-VERSION SOURCE_REV current validate none
```

Later, after the user confirms stable mains and idleness, check for substantial
background activity. The user has approved temporary mediaanalysisd suspension
and restoration for this diagnostic. supervise.py verifies the supplied PID's
identity, records its CPU/state, pauses it and restores it in cleanup on normal
completion, error or interruption. Cleanup restoration is protected even if
benchmark-process termination itself encounters an error. It changes no permanent
OS settings and runs the same low-overhead telemetry protocol as before.

```sh
python3 tools/benchmark/gc-intervention/supervise.py MEDIAANALYSIS_PID \
  MAIN_LIB CAND_LIB DEPS tools/benchmark/multiplication-context/raw/input \
  tools/benchmark/gc-intervention/raw/measurement-1 MAIN_REV CAND_REV
```

Alternatively run run.sh with those seven arguments when daemon suspension is
unnecessary; use a temporary caffeinate -i assertion. Timing refuses battery power
and an existing STARTED directory. No signal is sent and no daemon is paused
merely by preparing/validating these scripts. At preparation time the real measurement output directory
had not yet been created; the completed attempt is recorded below. Allow roughly half an hour plus margin for prefix replay;
the previous ten-process diagnostic took about 35 minutes. This eight-process
plan has more main-prefix replays, so a shorter duration is not guaranteed.

## Interpretation and limits

Two observations per condition are exploratory, not a significance test. Compare
candidate versus main with and without the boundary collection, retain outliers
and include explicit collection cost. If the candidate-main gap shrinks after
full collection, that supports sensitivity to heap/GC history. It does not isolate
whether reclamation, generation promotion, allocation thresholds, object sharing
or another coupled effect is responsible. If both versions change similarly,
the intervention does not explain the differential slowdown. If no-GC controls
do not reproduce the penalty, do not claim a causal resolution.

The fixed-count prefix is not an exact reproduction of the original adaptive
benchmark or heap. Natural collections may happen before or during either
condition. First-call recording adds small common accounting overhead. Further
profiling or a production optimization remains a separate decision after review.

## Preparation complete

Both installed versions passed the 257-workload correctness prefix. On the exact
target, both no-collection and full-collection branches (fake collector/clocks)
retain the exact ordinary reference and saved main result, with one job call and
respectively zero/one collector calls. [Validation](validation.csv) records these
four checks. The independent helper self-check also verifies exception propagation.
All R files parse, the launcher passes shell syntax validation, and the supervisor
compiles. [Source hashes](source-hashes.csv) identify this prepared implementation.
No experimental full collection, target timing, daemon signal or measurement
process has been executed. No production code or dependency was changed.

## Measurement launched (2026-12-03)

The user authorized the run. AC power was confirmed. Preflight found the current
mediaanalysisd process (PID 88796) at about 173% reported CPU; the supervisor
verified its identity, paused it (state T) and started process one/main/no-GC.
The approved restoration/cleanup policy remains active. All preparation checks
were already complete; no production code or dependency changed.

Outputs: raw/measurement-1; driver: raw/measurement-1-driver.log. The supervisor
PID, STAGE and supervisor.jsonl are inside that output directory. Execution
session 10222. All eight fresh processes, telemetry and automatic summaries are
queued. Do not start overlapping checks or measurements. If stopping is needed,
send SIGTERM to the recorded supervisor PID and verify daemon restoration;
preserve the partial attempt and use a new directory for any repeat.


## Completed findings

All eight processes finished successfully in about 33 minutes, with exact target
results matching the ordinary reference and saved main fixture. The supervisor
restored mediaanalysisd (PID 88796); its CPU time stayed 32:15.43 throughout the
pause. No measurement process remains active.

Primary first-call measurements, milliseconds, medians of two fresh processes:

| Condition | Main | Candidate | Candidate/main overhead |
|---|---:|---:|---:|
| No explicit collection | 485.5 | 813.0 | +67.5% |
| Full collection before call | 475.5 | 494.0 | +3.9% |

Individual first calls are main/no-GC 463/508 ms; candidate/no-GC 809/817 ms;
main/full-GC 479/472 ms; candidate/full-GC 498/490 ms. Both candidate repeats
show the same direction. Two observations per condition are not a significance
test or a universal overhead bound.

The full collection itself costs 2.6125 seconds on candidate and 2.8615 seconds
on main (aggregate medians). Combined collection plus first multiplication costs
3.1065 seconds candidate and 3.3370 seconds main. This is more expensive than
performing the uncollected first call; forcing GC is not proposed for production.

The first candidate/no-GC calls spend only 16/18 ms in GC while taking 809/817 ms.
Their excess elapsed time is therefore not simply a longer collection pause
inside the multiplication. The prior full collection changes a state affecting
subsequent execution. Possible coupled effects include heap/generation state,
allocation behavior, finalization and native resources; this experiment does
not isolate the mechanism. It does support a causal role for the explicit
collection in reducing this particular reproduced penalty, beyond a correlation
with one accidental level-2 GC in the earlier diagnostic.

Secondary repeated-call medians are candidate/no-GC 839.6 ms, candidate/full-GC
497.6 ms, main/no-GC 545.5 ms, main/full-GC 484.3 ms. Retain the individual
observations and GC levels: these follow the first call and allocation-profile
call, and are not interchangeable with the primary measurement.

The remaining roughly 18.5 ms candidate/main difference after full collection
is similar in magnitude to previously measured preparation/partition work, but
those components were measured in another experiment; do not claim an exact
additive decomposition. No production threshold change, forced collection,
additional benchmark or evidence cleanup has been performed following this run.
Further profiling would be needed to identify which accumulated resources cause
the slow fallback and whether the package can avoid that state economically.

[Individual observations](individual-runs.csv), [summary](summary.csv). Detailed
per-iteration GC/time records, replay traces, telemetry and restoration log are
preserved in ignored raw/measurement-1/. All unfavorable observations and the
explicit collection cost remain available.
