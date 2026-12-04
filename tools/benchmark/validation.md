# Package and compatibility validation

The final implementation was validated on host R 4.5.2/macOS arm64 and
R 4.6.2/Linux arm64. Subsequent benchmark/diagnostic/documentation commits did
not change production code or regression tests. Cleanup preserves those files
exactly against archive commit 9956fd2362e7e67c35f006071d92fdc5ddcc6281.

| Check | Result |
|---|---|
| Host package suite | 1,155 expectations; no failures/warnings/skips |
| Linux package suite | 1,159 expectations; no failures/warnings/skips |
| Compatibility against main | All 231 cases agree on both R versions; no optional skips |
| Latest full workload comparison | All 306 decoded results agree across four sessions |
| Host package check | No errors/notes; three known warnings |
| Linux package check | No errors/notes; two known warnings |
| Released quantities 0.2.4 check on Linux | Clean; 725 expectations, no skips |

Known host compiler warning: Apple clang does not recognize R's
-Wfixed-enum-extension warning group. The other two warnings on both platforms
concern missing built vignette outputs in the no-build-vignettes archive.
They are documented warnings, not clean-check claims. Released errors 0.4.5
remains unchanged. The compatibility runner separately preserves recognized
errors identity-sharing and captured diagnostics; decoded workload equality alone
is not an overall compatibility claim.

Testthat >=3.0.0 remains declared. The six affected files (254 expectations) also
passed against that release's R APIs. Its archived bundled Catch C++ code needed
isolated modern-compiler compatibility adjustments; those are not changes to
units or its dependencies. The [archive report](https://github.com/niklhart/units/blob/mixed-units-list-investigation-2026-12-03/tools/benchmark/review-fixes/README.md)
details those build limitations and the ordinary-method/constructor delegation
regressions covered by tests. No deprecated mocking API or skipped override test
was substituted; the test helper uses scoped base-R binding replacement.

Raw final package checks, compatibility RDS and test results remain outside Git
under /tmp/units-review-final/. The latest full comparison retains source hashes
and session metadata. Reverse-dependency coverage and its failures/skips are
reported [separately](../../revdep/list-optimization/final-20261203/README.md).
Cleanup repeats the host suite and correctness-only workload runner, verifies
protected-file identity and regenerates summaries; it does not rerun or claim
new Linux, reverse-dependency or performance measurements.

## Cleanup verification

Cleanup preserved all 92 protected production/configuration/test files against
the archive tag. The host suite again passes 1,155 expectations with no warnings,
failures or skips. The retained workload runner checked all 306 observations
without timing, exactly matching the saved full-run main results. The generalized
benchmark/revdep summarizers reproduce the stored tables, and verified paired
inputs can be prepared from the preserved cache. Launcher smoke checks cover
balanced order, paths with spaces, overwrite refusal and failure propagation
using a stub Rscript (no performance measurement). Script syntax and 33 local
links pass; no generated binaries are exposed or present in branch history.
Detailed cleanup logs are outside Git under /tmp/units-cleanup-20261203/.
