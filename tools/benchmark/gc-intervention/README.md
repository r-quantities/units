# Full-GC boundary intervention — prepared, not measured

No measurement run has been launched. Production code, existing heuristics and
prior diagnostic results are unchanged. This follows the context-preserving
multiplication study: candidate fallback can stay slow when preparation is bypassed,
while one full collection was followed by near-main iteration times.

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
merely by preparing/validating these scripts. The real measurement output directory
has not been created. Allow roughly half an hour plus margin for prefix replay;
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
