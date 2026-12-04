# Final list-based mixed_units reverse-dependency validation

[Final results](final-20261203/README.md): 165 bulk comparisons plus EmissV cover
166 packages. Isolated main/candidate checks resolve both candidate-only bulk
flags and cover quantities, constructive, hydraulics and ECOTOXr. No new failure
was traced to the optimization. Existing errors, infrastructure issues and skipped
tests remain coverage limitations; this is not a clean-pass claim for every package.

The final report retains bulk statuses/diagnostics, test skips, paired follow-up
results, package versions/source MD5s and session information. Candidate 742f045
has the same production code/tests as benchmark candidate 5648f334. See the
[benchmark guide](../../tools/benchmark/README.md) for performance caveats.

## Workflow

Runners use native Linux arm64, the digest-pinned rocker/r2u base and pinned
revdepcheck commit in the Dockerfiles/setup.R. [Image metadata](images.txt)
records the actual historical image IDs and Rust versions. Building the same
Dockerfiles later can install different apt/CRAN dependencies: exact historical
reproduction requires the retained image and frozen dependency metadata. Record
new versions explicitly; do not silently present a newer environment as the old run.
No host R library/home directory needs to be mounted into Docker.

1. Prepare source archives and verified paired-check tarballs from repository root:

   ```sh
   Rscript --vanilla revdep/list-optimization/prepare-inputs.R \
     /tmp/units-revdep-input MAIN_COMMIT CANDIDATE_COMMIT
   ```

   Use hexadecimal commit IDs. Optional fourth argument supplies a tarball cache;
   otherwise sources are downloaded from CRAN or its archive and checked against
   the retained MD5 metadata. Use a fresh input directory. Changing tested package
   versions requires an explicit metadata update, not silently replacing tarballs.

2. Use the existing units-list-revdep:retry image, or build the supplied Dockerfile,
   Dockerfile.broad and Dockerfile.retry in that order. A fresh build context must
   contain those files, setup.R and the intended frozen CRAN PACKAGES.rds file;
   setup.R uses its reverse-dependency metadata. PACKAGES.rds belongs outside Git.
   Set REVDEP_SCOPE=broad for the broad dependency image, as Dockerfile.broad does.
   Do not claim exact environment reproduction from a fresh current-metadata build.

3. Run the bulk comparison into a fresh output directory (create it first):

   ```sh
   docker run --rm \
     -v /tmp/units-revdep-input:/input:ro \
     -v /tmp/units-revdep-bulk:/output \
     -v "$PWD/revdep/list-optimization:/runner:ro" \
     units-list-revdep:retry Rscript --vanilla /runner/broad.R
   ```

   broad.R unpacks candidate.tar, installs released/candidate units separately,
   and uses revdepcheck with four workers, CRAN scope and a two-hour per-check
   timeout. Rerunning against the same candidate and output resumes the database;
   never substitute a different snapshot into that database. Interruptions can
   leave incomplete downloads/checks: preserve and repair them before resuming.
   New candidate flags need paired checks against unchanged main before attribution.

4. Run paired follow-ups using the prepared archives/metadata and isolated homes:

   ```sh
   docker run --rm \
     -v /tmp/units-revdep-input:/input:ro \
     -v /tmp/units-revdep-followups:/output \
     -v /tmp/units-revdep-control:/control:ro \
     -v "$PWD/revdep/list-optimization:/runner:ro" \
     units-list-revdep:retry Rscript --vanilla /runner/followups.R
   ```

   Create output/control directories first. followups.R checks the seven retained
   packages with source MD5/library probes and separate HOME/XDG directories.
   PKbioanalysis/WISP.data repeats use CRAN settings; named compatibility packages
   and EmissV use NOT_CRAN=true and require suggested dependencies. Individual RDS
   results checkpoint completed checks. Reuse an output only for the same snapshots.
   Creating control/STOP stops scheduling at the next individual-check boundary.
   Incomplete attempts remain inspectable and receive a new attempt directory.

5. Summarize bulk results into a separate report directory:

   ```sh
   python3 revdep/list-optimization/final-20261203/summarize.py \
     /tmp/units-revdep-bulk/candidate/revdep /tmp/units-revdep-report
   ```

   It reads SQLite without modification and reports all statuses, diagnostic
   equality and observed testthat skips. Paired follow-ups produce summary.csv
   directly. Keep full check logs and failed observations outside version control.

The full exploratory workflow, earlier validation and resolved setup failures are
preserved at the [archive tag](https://github.com/niklhart/units/tree/mixed-units-list-investigation-2026-12-03/revdep/list-optimization).
Older generated reports at the parent revdep/ level are unrelated historical records
and remain untouched. No benchmark or check RDS results are committed.
