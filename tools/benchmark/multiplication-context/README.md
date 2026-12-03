# Context-preserving shuffled-multiplication diagnostic

Complete. Preparation and correctness checks ran on battery without timing;
subsequent measurement was explicitly authorized on idle mains power. Timing
modes refuse battery power. Package source and production heuristics are unchanged.

Read the [completed findings](#completed-diagnostic-findings) for results; the
remaining sections preserve design, preparation and launch provenance. The
[full-GC follow-up](../gc-intervention/README.md) is also complete. Deeper work
on the extreme case has been deferred by agreement for this PR.

## Question and primary comparison

The full comparison shows N=10,000/K=2,000-per-operand shuffled multiplication
with 9,994 joint pairs taking roughly 485 ms on main versus 704 ms on the candidate.
The current candidate prepares both operands, allocates pair-index groups, then
rejects grouping and calls the original element-wise path. Isolated controls
previously did not reproduce the whole-workflow penalty.

Eight fresh processes use balanced order:

1. Main/current
2. Candidate/current
3. Candidate/direct fallback
4. Candidate/preparation then fallback
5. Candidate/preparation then fallback
6. Candidate/direct fallback
7. Candidate/current
8. Main/current

Only the target call changes. Every process constructs the original fixtures,
runs the preceding workloads/references in original order and retains the original
checks, latest results, bench objects and other runner state. No explicit GC is
inserted at the target boundary. After the target, execution stops: no expensive
later division or quantities workloads are needed.

Candidate/direct fallback clones the public mixed method and disables only its
grouped branch; the exact legacy switch and output reconstruction remain.
Candidate/preparation uses the original helper through both operand eligibility/
classification and numeric recycling, then returns NULL immediately before
ud_pairs(). It allocates no pair-index groups and executes the original fallback.
Current dispatch remains unchanged. Experimental methods are registered only in
the worker process at the target boundary and are restored on exit. All candidate
workers allocate the same primary prototype set before replaying history.

## Replay design and its limits

prepare.R reads the completed final comparison's main-1/candidate-1 records and
extracts the original target snapshot and each version's preceding workload
iteration counts. It records hashes of mixed.R and the pinned dependency lockfile.
The worker parses the original runner and uses its setup, fixtures, jobs,
references, retained objects and loop body. Assertions fail if the source seams,
hashes, fixture counts or preceding workload order differ.

During future measurement runs, preceding bench::mark calls use those fixed
recorded iteration counts, rather than choosing counts adaptively from elapsed
time. This gives all candidate variants the same measured-iteration workload
history. Prefix order/counts and actual n_itr are checked. The target itself keeps
the original sampling: min_time=.2, min_iterations=5, max_iterations=2000,
filter_gc=FALSE, with ordinary result/reference checks before timing.

This is not a byte-for-byte reconstruction of the earlier process heap. Fixed
iteration selection differs from the original adaptive calibration, GC scheduling
can vary, and experimental objects/GC accounting add a small common footprint.
Do not treat failure to reproduce as proof that the original slowdown was spurious.
First establish whether the current/main controls reproduce a meaningful penalty
before interpreting causal differences between candidate variants. Two process
observations per variant are not a statistical significance test.

## GC and secondary component instrumentation

Primary output includes per-call bench medians, bench-visible allocations,
per-iteration elapsed times and GC levels, plus CPU/elapsed GC time for the whole
bench block via base gc.time(). That block includes bench setup/profiling and
must not be divided into an exact per-call GC contribution. Timer resolution
can underestimate short collection times. GC timing is enabled consistently
before all histories; it does not explicitly trigger a collection.

After the eight primary processes, two separate fresh main/candidate processes
replay their histories and instrument the current target. These record timings
and GC time for native preparation calls, pair partitioning and the literal
fallback switch. Ordinary operations and correctness guards are unchanged.
Instrumentation adds overhead; component records are secondary diagnostics and
must not be added into or substituted for the primary complete-call medians.
Fallback wrapping excludes the final outer mixed-list class assignment. Saved
raw bench objects are not required: per-iteration/phase CSVs retain the relevant
observations, while all original fixtures/results remain checkable.

## Battery-safe validation

Validate mode executes the prefix fixtures and each job/reference once, without
calling bench::mark. Thus it checks the original RNG sequence/target and variant
semantics but does not claim to reproduce the timed heap/history. Each candidate
variant must exactly match the original element-wise result and saved full-run
main target snapshot. Call counters verify:

| Variant | Helper entries | Native preparations | Pair partitions |
|---|---:|---:|---:|
| Current | 1 | 2 | 1 |
| Direct fallback | 0 | 0 | 0 |
| Preparation then fallback | 1 | 2 | 0 |

Instrumentation is also exercised using zero-valued stub clocks, checking exact
results and phase sequence without recording performance measurements. No package
suite/revdep rerun is necessary for these experimental scripts; production code
is unchanged.

## Preparation and commands

Run from the repository root. Existing exact libraries:

- Main d01bffe: /tmp/units-final-benchmark-20261203/main-library
- Candidate 5648f334: /tmp/units-final-benchmark-20261203/candidate-library
- Dependencies: tools/benchmark/environment/renv/library/macos/R-4.5/aarch64-apple-darwin20

Prepare inputs from the completed full comparison (RDS stays ignored):

```sh
Rscript --vanilla tools/benchmark/multiplication-context/prepare.R \
  tools/benchmark/final-comparison-20261203/raw \
  tools/benchmark/multiplication-context/raw/input
```

Validate either library on battery:

```sh
Rscript --vanilla tools/benchmark/multiplication-context/worker.R \
  LIB DEPS tools/benchmark/multiplication-context/raw/input \
  tools/benchmark/multiplication-context/raw/validate-VERSION \
  SOURCE_COMMIT current validate
```

Later, on stable mains and otherwise idle (including checking background CPU):

```sh
caffeinate -i sh tools/benchmark/multiplication-context/run.sh \
  MAIN_LIB CAND_LIB DEPS tools/benchmark/multiplication-context/raw/input \
  tools/benchmark/multiplication-context/raw/measurement-1 MAIN_REV CAND_REV
```

The launcher refuses battery power and existing attempt outputs. It runs the
primary plan and separate component processes sequentially, then summarizes
primary runs. The worker checks power again in each timing process. No measurement
command has been launched during preparation. Do not mix battery results with
the stable-power full comparison, silently resume mid-process, or clear errors
registry state to obtain timings. Interrupted attempts should be preserved and
restarted in fresh processes. Inputs, logs and outputs under raw/ are ignored.

## Preparation validation and launch

Both installed versions passed the full 257-workload correctness prefix with
no benchmark calls. All candidate variants and zero-clock instrumented methods
match the element-wise result and saved full-run target exactly; expected helper/
preparation/partition counts pass. See validation.csv. The battery refusal was
also exercised with a stub power response before any library loading.
Recorded measured prefix iterations: main 255,144; candidate 287,197. Replaying
these histories is expected to take roughly 15–30 minutes for the full diagnostic
plan, but this is an estimate, not a timing result.

The user subsequently confirmed an idle machine on mains and authorized timing.
Preflight found mediaanalysisd still around 180% CPU. With the user's explicit
permission, supervise.py paused that specific process (PID 1100, verified identity)
and started measurement-1. It records process identity/state/CPU time and resumes
the original process in cleanup on normal completion, failure or interruption.
The benchmark process group is terminated on supervisor interruption and the
telemetry monitor is stopped. No permanent OS service or power setting changed.

Ignored measurement outputs, STAGE and supervisor.jsonl are under
raw/measurement-1; driver log raw/measurement-1-driver.log. Execution session
70438. Eight primary processes precede two separate instrumented processes.
A lightweight system-telemetry monitor runs throughout; ps CPU percentages for
a stopped process can reflect prior activity and do not imply it is still running.
To stop, send SIGTERM to the PID in raw/measurement-1/supervisor.pid and verify
the original daemon is resumed. Preserve interrupted outputs and use a new
attempt directory for another run. No production package code was changed.


## Completed diagnostic findings

All eight primary and two instrumented sessions completed successfully in about
35 minutes. Every target result matches its ordinary element-wise reference and
the saved full-run main target snapshot. The user-approved mediaanalysisd pause
lasted from 15:31:37 to 16:06:25 CET. Its CPU time was unchanged (2379:48.14)
between confirmed pause and restoration. Supervisor exit code is zero and the
original process was restored to running state. Nothing remains running.

Primary complete-call medians, milliseconds (two processes per row):

| Version/path | First process | Second process | Aggregate median | Allocated bytes |
|---|---:|---:|---:|---:|
| Main/current | 475.4 | 515.9 | 495.7 | 6,610,488 |
| Candidate/current | 708.2 | 511.9 | 610.1 | 9,202,704 |
| Candidate/direct fallback | 788.8 | 782.9 | 785.9 | 6,699,640 |
| Candidate/preparation only | 727.8 | 887.5 | 807.6 | 7,655,440 |

Removing partitioning or bypassing preparation does not remove the whole-call
penalty in this experiment. Do not interpret aggregate medians as a stable new
performance boundary: the two current-candidate processes differ substantially.
The direct-fallback allocation is slightly above main because it is an
experimental public-method clone in a candidate process, not unchanged main.

Secondary instrumented calls put each native preparation near 7 ms (14 calls),
pair partitioning near 2 ms (seven calls), and fallback near 648 ms in candidate
versus 487 ms on main (seven calls each). These are phase medians across
instrumented calls including prechecks/profiling/repeats, not addends of the
primary call median. Instrumentation has its own allocation/time footprint.
Nevertheless they locate most of the excess in fallback execution, not the
approximately 16 ms of classification/partitioning. Eliminating a 2 ms partition
cannot by itself explain away the earlier 219 ms complete-operation penalty.

A particularly useful observation comes from candidate/current process seven:
its five timed iterations are 3,226.8, 546.0, 503.8, 499.1 and 511.9 ms. The
first contains a level-2 GC; subsequent iterations run close to main. Process
two has no level-2 GC and stays around 704–712 ms for all five iterations.
This supports a heap/GC-history hypothesis; it does not prove GC is the only
cause, or that its cost can be ignored. The 3.2-second iteration is retained
with filter_gc=FALSE. Whole-bench-block GC time cannot be treated as exact
per-call attribution.

The next informative intervention would be paired fresh-process controls with
and without an explicit full collection at the target boundary, recording the
collection cost separately. This is diagnostic only: production code must not
add forced GC merely to improve benchmark medians. Such controls have not been
run or authorized as part of this completed diagnostic. Pair counting before
partition allocation remains a possible small optimization, but these results
do not justify it as a solution to the large regression.

[Primary individual runs](primary-runs.csv), [primary aggregate](primary-summary.csv),
[main phases](components-main-phases.csv), [candidate phases](components-candidate-phases.csv).
Raw per-iteration/GC records, fixed-prefix traces, telemetry and supervisor log
remain ignored under raw/measurement-1/. No evidence cleanup or new production
implementation followed from this diagnostic.
