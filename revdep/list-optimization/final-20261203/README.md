# Final-candidate reverse-dependency validation (2026-12-03)

In progress. Candidate snapshot: 742f045f6d320b613892cb697e857beef3b0bf43,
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
