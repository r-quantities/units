# Final-candidate reverse-dependency validation (2026-12-03)

**Complete:** 165 bulk comparisons plus EmissV, with isolated main/candidate
follow-ups for both candidate-only flags and the four named compatibility
packages. No new failure was traced to the optimization. This is not a claim
that every reverse dependency passes or that skipped functionality is covered.

## Final findings

| Follow-up | Unchanged main | Candidate | Conclusion |
|---|---|---|---|
| PKbioanalysis 0.5.0 | No errors/warnings; one NOTE | Same | Bulk database-lock failure disappears with isolated HOME/XDG directories |
| WISP.data 1.0.0 | Installation fails | Same registration failure | Reproduces on main: Nephelometric Turbidity Unit cannot be installed |
| quantities 0.2.4 | Clean | Clean | 725 expectations, no skips on each |
| constructive 1.4.0 | Test failure | Identical diagnostics | Four failing expectations, 503 passing, 26 skips on each |
| hydraulics 0.7.2 | Clean | Clean | Full paired checks complete |
| ECOTOXr 1.2.5 | Test and vignette errors | Identical diagnostics | External-site UTF-8 test failure and missing vignette SVGs; 15 database-dependent skips on each |
| EmissV 0.666.0.0 | Clean | Clean | 18 expectations, no skips on each |

PKbioanalysis's isolated repeats pass 155 expectations and skip 25 on each side;
its NOTE is the same unused htmlwidgets import. Those skips remain coverage gaps.
Constructive's captured diagnostics are identical between main and candidate;
its ggplot2-related failures do not establish an optimization regression.
All captured errors/warnings/notes in the seven follow-ups agree byte-for-byte,
except WISP.data's installation-log path. Its actual load/registration error is
the same on both versions. Existing failures are retained, not counted as passes.

The 165-package bulk has 18 shared-error packages with identical captured error
texts. PKbioanalysis and WISP.data were the two candidate-only flags resolved
above. AISanalyze and tinyVAST fail on the released baseline only; tinyVAST's
compiler was killed by memory pressure. No candidate speedup/fix is inferred
from those favorable differences. Bulk comparison uses released CRAN units;
the seven follow-ups explicitly use unchanged main d01bffe.

[Bulk statuses](bulk-summary.csv), [bulk diagnostic comparison](diagnostic-comparison.csv),
[bulk test skips](bulk-test-skips.csv), [paired follow-up statuses](targeted-summary.csv),
[follow-up test counts](targeted-tests.csv), [verified source metadata](targeted-tarballs.csv),
[follow-up session](targeted-session.txt).

Raw logs, RDS objects and installed libraries remain in the ignored scratch
output described below. No validation containers are running. The subsequent
full benchmark and focused diagnostics are also complete; see the
[benchmark guide](../../../tools/benchmark/README.md) for results and caveats.
The next agreed steps are consolidation/tagging and then PR cleanup.

## Run record

The following sections preserve intermediate progress and interruption records;
the final findings above supersede their pending-status statements.

Candidate snapshot: 742f045f6d320b613892cb697e857beef3b0bf43,
including the patch-review fixes and base-R test binding helper. The source
archive is frozen; later repository changes do not enter this run.

Uses the existing units-list-revdep:retry image (Rust-enabled), pinned revdepcheck
runner and four workers. This is a new run, not a resumption of the older
arithmetic-only database. The bulk comparison uses released CRAN units versus
the final candidate, as before. New flags require paired follow-up against
unchanged main before attribution. Missing dependencies and skipped tests remain
coverage limitations, not passing validation.

Ignored outputs and resumable SQLite database:
`revdep/checks/list-optimization/final-20261203/`. Input scripts and frozen source
archive are under its input/ directory. Full runner logs remain outside Git.
No RDS files are committed. Earlier reports remain intact.

The local runner adds only a stop-file scheduler hook: creating output/STOP
prevents new tasks and drains active processes. Completed checks are persisted
in SQLite. The outer runner catches a dedicated pause condition, leaving the
run phase resumable by the same revdepcheck call. If interrupted before draining,
incomplete checks must be retried. Remove STOP before resuming the same snapshot.

The user will announce departure; no automatic stop time has been assumed.

Initialization selected 165 bulk targets, exactly matching the earlier bulk
list. EmissV is absent from that automatic selection and needs a separate paired
check again to cover the same 166-package scope as the earlier investigation.
The selected list is recorded in targets.csv. Both units versions installed and
package checks are running. No final validation result is available yet.

Container name: units-final-revdep-20261203. To request graceful draining, create
`revdep/checks/list-optimization/final-20261203/STOP`; PAUSED confirms completion
of the drain. The initial launch is attached to execution session 2330, with
output redirected to run.log inside that directory. If immediate interruption
is necessary, send SIGINT to the container's R process and preserve the database;
active incomplete checks are not passing results. Do not reuse this database
for a different candidate snapshot.

## Stopped for commute

At the user's request, STOP was created and the scheduler drained active work.
The runner exited normally (exit 0) with its dedicated pause message and PAUSED
marker; no forceful termination was needed. The container is no longer running.
SQLite integrity_check returns ok. There are 92 completed package comparisons
(184 saved individual checks), with 73 of the 165 bulk targets still queued.
EmissV remains a separate paired follow-up. partial-summary.csv records the
saved observations, not final triaged results. Candidate results currently include
78 OK, 12 ERROR, one WARNING and one NOTE; released results include 77 OK,
13 ERROR, one WARNING and one NOTE. These counts do not establish attribution.

To resume on user instruction, remove STOP and PAUSED from the ignored output
directory and relaunch the same run.R with the same frozen input and container
image. Completed database entries must not be reset or reused for another source
snapshot. The next queued packages include PKNCA, PKbioanalysis and RCzechia.

## Resumed on user instruction

The saved database passed integrity_check before resumption (92 completed,
73 queued). STOP/PAUSED were removed and the same frozen source, image and
runner relaunched as container units-final-revdep-20261203. New output is in
resume.log; the original run.log is retained. The resume starts at the run stage
with 73 packages, preserving completed checks. No full benchmark is running.

## Second commute stop

The user requested another stop. No container was still running: the resumed
runner had already exited with an infrastructure error, `untar2: incomplete block
on file`, rather than the graceful pause condition. STOP is present to prevent
accidental scheduling. All saved comparisons are intact: integrity_check is ok,
101 bulk packages complete (202 individual results), 64 queued. The partial
summary has been refreshed; attribution/triage remains pending.

Read-only inspection found incomplete compressed archives for prioritizr 9.0.1
and qatarcars 1.1.0 in the scratch checks cache. Before the next authorized resume,
preserve/quarantine those incomplete downloads and obtain verified replacements;
do not treat this download/extraction failure as a candidate package regression.
EmissV remains a separate paired follow-up. No validation or benchmark jobs are
running. Do not restart during the commute without user instruction.

## Resumed after restoring connection

On the user's return to power/internet, integrity_check remained ok (101 complete,
64 queued). All cached package archives were inspected; only prioritizr 9.0.1 and
qatarcars 1.1.0 were incomplete. Originals were preserved under the ignored
incomplete-downloads/ directory. Fresh CRAN downloads passed complete tar reads
and matched the saved PACKAGES metadata MD5 sums:
prioritizr 062df89aca620b6c77293e6c65aef6fb;
qatarcars ef7c3271700a49e64a0e0f8dcb35d91f.
They replaced only the incomplete cached files. STOP/PAUSED were removed and
the same candidate/database/image resumed, logging to resume-2.log. Earlier logs
and all completed comparisons remain intact. No full benchmark is running.

## Bulk run complete; follow-ups running

All 165 bulk comparisons completed after download repair; the runner exited and
wrote its reports. Candidate: 142 OK, 20 ERROR, two NOTE, one WARNING. Released:
141 OK, 20 ERROR, three NOTE, one WARNING. These are check statuses, not a count
of optimization regressions. All paired error/warning/note texts agree except
PKbioanalysis, WISP.data, AISanalyze and tinyVAST. AISanalyze and tinyVAST fail
only on the released baseline; tinyVAST's compiler was killed by memory pressure.
PKbioanalysis's candidate-only test failure is the shared DuckDB samples.db lock;
WISP.data's candidate-only failure is installation-time namespace registration.
Both require isolated verification against unchanged main before attribution.

Fresh sequential follow-ups compare unchanged main d01bffe with frozen candidate
742f045 for PKbioanalysis, WISP.data, quantities, constructive, hydraulics, ECOTOXr
and EmissV. Source tarballs are reused from the bulk run (EmissV from the earlier
extra check), verified against the saved CRAN metadata MD5 sums. Both units
versions are freshly installed into separate libraries and verified in each
check subprocess. HOME/XDG directories are isolated per package/version.
Flag repeats use CRAN check settings; the named compatibility checks and EmissV
use NOT_CRAN=true and require suggested dependencies. Individual result files
provide checkpoints. No full benchmark is running.

Container: units-final-followups-20261203; output followups.log; ignored results
under targeted/. The STOP sentinel is checked between individual follow-up checks.
