# List-based mixed_units reverse-dependency validation

## Current validation: final candidate

The [final-candidate report](final-20261203/README.md) is the authoritative outcome
for the submitted implementation: 165 bulk comparisons plus EmissV, with isolated
follow-ups against unchanged main. No new failure was traced to the optimization;
existing failures and skipped tests remain explicit coverage limitations.
It covers conversion, dropping, construction and review fixes as well as arithmetic.

Use [the benchmark/investigation guide](../../tools/benchmark/README.md) for final
performance evidence and its caveats. Package code/tests in final revdep snapshot
742f045 match benchmark candidate 5648f334. All checks and diagnostics have finished;
no validation container is running. The agreed next work is consolidation/tagging,
then PR cleanup, without more experiments on the extreme shuffled-pair case.

## Earlier arithmetic-stage validation and workflow

The records below describe the earlier arithmetic candidate and preserve the
original results/environment/workflow. They are historical evidence, not the
validation status of the final candidate. The existing generated reports at the
parent revdep/ level are separate older records and have not been overwritten.


This validation pairs unchanged main (`d01bffe`) with the arithmetic candidate
(`bed35e9` plus the working-tree R 4.6 attribute API fix), and compares the candidate
with released CRAN units across the broader reverse-dependency set. It leaves the earlier
reports in `revdep/` untouched. Raw check directories and RDS objects are written
under ignored `revdep/checks/list-optimization/`.

## Outcome

All 166 direct CRAN reverse dependencies were attempted. After investigating the
flagged differences, no new failure was attributable to the list-based arithmetic
or reconstruction changes. This is a finite check result, not a claim that all
packages or all optional tests passed.

The original broad run records one new test problem (PKbioanalysis) and four
installation failures (a5R, osmnxr, tinyVAST, WISP.data). Preserve that original
report in `broad-original/`. Controlled repeats resolve the first three installation
failures and PKbioanalysis's database lock. WISP.data still fails with unchanged
main as well as the candidate. A5R's tests run, but both versions have the same
vignette plotting error after Rust is supplied.

`reviewed-summary.csv` covers all 166 packages, with an explicit reference column:
the broad comparison uses released units, while the documented repeats use main.
It combines those observations; it is not another uniform 166-package run.
`broad-summary.csv` preserves the unmodified bulk counts. `broad-test-skips.csv`
records reported testthat skips and their reasons where available; absence from
that file does not establish complete test coverage. Full logs and RDS results
remain under ignored `revdep/checks/list-optimization/`.

The environment uses native Linux arm64, the digest-pinned `rocker/r2u` image in
`Dockerfile`, and revdepcheck commit
`fe363843c340191f56aaf03514af4301f2ccf5c1`. R and dependency versions are recorded
by the scripts. CRAN metadata was downloaded on 2026-11-30; its direct reverse
Dependencies/Imports/Suggests/LinkingTo/Enhances set contains 166 packages.

`setup.R` installs dependencies and system requirements inside Docker only.
Build a scratch context containing `Dockerfile`, `setup.R`, and CRAN's
`src/contrib/PACKAGES.rds`, then build `units-list-revdep:targeted`. Build
`Dockerfile.broad` afterward for the full dependency set.

Mount an input directory read-only at `/input`, containing `main.tar` and
`candidate.tar` (package source trees without an enclosing directory), the frozen
`PACKAGES.rds`, and the runner scripts. Archive working-tree modifications explicitly
and retain the patch alongside the archives. Avoid macOS AppleDouble entries when
creating archives (`COPYFILE_DISABLE=1 tar --no-xattrs ...`). Mount an ignored output
directory at `/output`; no host R library or home directory is needed.

Run `Rscript /input/targeted.R` in the targeted image. This downloads and verifies
source tarballs for quantities, constructive, hydraulics and ECOTOXr, installs each
units version into its own library, verifies which version is loaded, and runs
paired R CMD checks. `summary.csv` records errors, warnings, notes and infrastructure
failures; full check logs and serialized results remain in the output directory.

Run `Rscript /input/broad.R` in the broad image with a separate output directory.
This runs revdepcheck's released-CRAN-versus-candidate comparison, four workers,
two-hour timeout per check, CRAN only. The system-library symlink hook is the
existing repository's r2u approach, adapted to the pinned runner. Subsequent runs
resume its database. New failures must also be checked against unchanged main
before attributing them to this optimization. Missing dependencies and timeouts
remain inconclusive, never passing checks.

## Initial finding

The original candidate failed to compile on R 4.6.2 because `ATTRIB()` is no longer
exposed to package code. Main compiled successfully. The working-tree fix uses
R 4.6 attribute count/presence APIs while retaining the older API for older R.
The host R 4.5 test suite passes and all 163 compatibility cases match main after
this change. The full clean-session suite also passes on R 4.6 with NOT_CRAN=true.
All 163 compatibility cases match unchanged main on R 4.6 as well, without skips
(`compatibility-linux.txt`).
The host package check has no errors or notes and the same three known warnings
(compiler warning flag and two unbuilt-vignette warnings); NISTunits and measurements
are unavailable in that host check.

## Targeted results

| Package | Version | Main | Candidate |
| --- | --- | --- | --- |
| quantities | 0.2.4 | clean | clean |
| constructive | 1.4.0 | 1 error | same error |
| hydraulics | 0.7.2 | clean | clean |
| ECOTOXr | 1.2.5 | 2 errors | same errors |

The checks use released quantities 0.2.4 and errors 0.4.5.
All four pairs have zero warnings and zero notes. Constructive has four failures
in ggplot2 FacetGrid/GuideBins/GuideLegend tests; its complete failed-test logs are
byte-identical between versions. Its unit-specific tests run successfully, but
26 tests are skipped by the package for version/platform conditions, including
the two expected legacy units < 1.0-1 cases; the current units cases run.
ECOTOXr has a UTF-8 error while fetching Google in a test, and missing SVG files
when sourcing two vignettes. Its failed-test logs are also byte-identical.
Fifteen ECOTOXr tests skip because the external ECOTOX database is absent; coverage
of those tests remains outstanding. Neither result is a clean package check.

See `targeted-summary.csv`, `targeted-tarballs.csv`, and `targeted-session.txt`.
The broad runner's cached index schedules 165 packages. EmissV, the remaining
package in `cran-targets.csv`, was checked separately with the same paired runner
(`Rscript /input/targeted.R EmissV` in the broad image). Both checks are clean;
see `extra-summary.csv` and `extra-tarballs.csv`. The broader run has completed.

## PKbioanalysis triage

The parallel CRAN comparison flagged PKbioanalysis 0.5.0: the candidate check
could not acquire a lock on `/root/.local/share/R/PKbioanalysis/samples.db`, held
by the concurrent baseline process. The original failure remains in the raw broad
report; it is not removed from the database or counted as a clean first run.

A sequential rerun using `triage-cran.R`, the broad runner's CRAN settings, and
separate HOME/XDG directories passes with unchanged main and the candidate:
zero errors, zero warnings, one note each (`triage-cran-summary.csv`). This resolves
the candidate-only flag as shared test state rather than an arithmetic regression.
The note concerns a declared but unused htmlwidgets import.

An additional NOT_CRAN=true rerun is retained in `triage-strict-summary.csv`.
Main fails a Shiny test when an empty plates result reaches `arrange(NULL)`;
the candidate passes, but the shared database state means this difference must
not be attributed to the optimization. The isolated CRAN comparison above is
the controlled repeat. The CRAN run skips 25 tests: 11 On CRAN, eight empty tests, four requiring an
unavailable Python module, and two explicitly skipped by the package.
Future targeted runs now isolate home/cache/data directories for each version.

## WISP.data triage

WISP.data 1.0.0 installs with released units but fails with both unchanged main
and the candidate. Its `.onLoad()` cannot install the name "Nephelometric
Turbidity Unit". The exact main-versus-candidate paired checks reproduce the
same diagnostic (`wisp-summary.csv`), also present in the repository's earlier
`revdep/failures.md`. This is an inherited main regression relative to CRAN,
not a new failure from grouped arithmetic or reconstruction. Its tests cannot
run because installation fails. The separate rerun uses isolated HOME/XDG paths.

## Environment retries

The original broad run could not check a5R and osmnxr because Rust was missing,
and tinyVAST's two concurrent compilers were killed under memory pressure.
These are coverage gaps, not passing checks. The original reports remain in
`broad-original/`; `broad-summary.csv` preserves their counts.

TinyVAST 1.6.4 passes cleanly with both main and the candidate when checked
sequentially (`environment-first-retry-summary.csv`). The same first retry found
that Rustup's default toolchain was hidden by isolated HOME paths. The retry
Dockerfile now sets CARGO_HOME and RUSTUP_HOME explicitly. Those failed setup
attempts remain visible. With the corrected toolchain environment, osmnxr 0.1.2
passes cleanly against main and the candidate (`rust-retry-summary.csv`). A5R 1.0.0
installs and passes its tests with both; both fail only when sourcing
`traversal-and-distance.Rmd` ("figure margins too large"). Thus its broader check
is still not clean, but its runtime tests are no longer blocked by setup.

`Dockerfile.retry` documents the added Rust toolchain; `images.txt` records its
exact version and both retry images. Reruns are sequential. A Rust container was
held while tinyVAST compiled to preserve memory headroom. No dependency package
source or compiler optimization flags were changed.
