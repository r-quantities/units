# Extreme shuffled multiplication: retained diagnostic evidence

This is a documented limitation of the current PR, not unfinished production work.
For N=10,000 with 2,000 types per operand, shuffled labels yield 9,994 joint pairs.
The candidate classifies/partitions then rejects grouping and uses the existing
fallback. The full comparison measures 485->704 ms (+45%).

Context-preserving controls replay the 257 preceding workloads in fresh processes,
using fixed iteration counts from the full run and retaining results/fixtures.
The user-approved background daemon was paused/restored for these diagnostics.
All target results match the ordinary reference and saved main fixture.

| Complete-call path | Two process medians, ms |
|---|---:|
| Main/current | 475 / 516 |
| Candidate/current | 708 / 512 |
| Candidate/direct fallback | 789 / 783 |
| Candidate/preparation only | 728 / 888 |

[Individual controls](context-runs.csv) and [aggregate](context-summary.csv) retain
allocations and whole-block GC time. Bypassing preparation did not remove the
penalty. Separate instrumented phases put each preparation near 7 ms, partitioning
near 2 ms and fallback near 648 ms candidate versus 487 ms main. [Main phases](main-phases.csv)
and [candidate phases](candidate-phases.csv) are secondary measurements with
instrumentation overhead; they are not exact addends of complete-call medians.

One current-candidate session had a 3,227 ms full-GC iteration followed by
approximately 499–546 ms iterations. A separate controlled intervention compared
main/candidate with and without a full collection immediately before a first call:

| First call | Main ms | Candidate ms |
|---|---:|---:|
| No explicit GC | 485.5 | 813.0 |
| After full GC | 475.5 | 494.0 |

[Individual observations](gc-runs.csv) and [summary](gc-summary.csv) retain both
collection and multiplication costs. Full collection itself costs about 2.6–2.9 s;
collection plus first call is over 3 s. Forcing GC is not a production fix.
Candidate uncollected first calls spend only 16–18 ms collecting while taking
809–817 ms, so the excess is not simply a GC pause during multiplication.

The intervention supports sensitivity to accumulated heap/GC/resource state,
without isolating generation state, allocation behavior, finalization or native
resources. Two observations per condition are exploratory. Fixed replay differs
from the original adaptive calibration and cannot reproduce an identical heap.
Later benchmark repetitions follow a profiling call and are separate from the
first-call intervention. No uniform-overhead bound or exact causal decomposition
is inferred. The user agreed not to extend this extreme-case investigation for
this PR; no forced GC or further fallback heuristic was implemented.

Exact protocols, validation, per-iteration traces and experimental runners remain
in the archive: [context study](https://github.com/niklhart/units/tree/mixed-units-list-investigation-2026-12-03/tools/benchmark/multiplication-context)
and [GC intervention](https://github.com/niklhart/units/tree/mixed-units-list-investigation-2026-12-03/tools/benchmark/gc-intervention).
Those archived runners use the same pinned environment and workload runner;
retain their raw inputs externally/ignored when reproducing. Local ignored raw
observations remain preserved. The current benchmark toolkit does not depend on
the archived diagnostic scripts.
