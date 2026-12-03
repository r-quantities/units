# Patch-review fixes and validation (2026-12-03)

The review found two policy-delegation mismatches and a newer-testthat API used
without a matching declared minimum. All three are addressed:

- Grouped arithmetic reconstructs the already-computed numeric data and units
  attribute directly after result-shape validation. It no longer calls an extra
  drop_units() method on the result. A transforming drop override now leaves
  grouped addition identical to element-wise addition (2 rather than 102).
- Grouped conversion calls public mixed_units(converted), sharing its optimized
  constructor rather than duplicating normalization. A public numeric-constructor
  override now affects grouped and legacy conversion equally (200 rather than 100
  in the doubling regression). Unsupported outer constructor shapes/attributes
  replay legacy conversion.
- The original testthat >=3.0.0 minimum is retained. All 13 local_mocked_bindings()
  calls in the new tests use a small base-R with_units_bindings() helper instead.
  This helper scopes replacements with on.exit(), restoring original functions
  and binding locks after normal return, errors and nested replacements. Existing
  tests continue to register/restore S3 methods explicitly. There are no new
  dependencies, skipped delegation tests or deprecated mocking API calls.

## Validation

Final installed package and source tests:

- R 4.5.2 host: 1,155 package expectations pass, zero failures/warnings/skips.
- R 4.6.2 Linux: 1,159 package expectations pass, zero failures/warnings/skips.
- All 231 compatibility cases match unchanged main d01bffe on both R versions,
  including diagnostics, attributes and normalized errors identity-sharing;
  optional dependencies are required, with no skips.
- Host package check: no errors/notes; three known warnings (Apple compiler
  warning-option mismatch and two missing-built-vignette warnings).
- Linux package check: no errors/notes; the two known missing-vignette warnings.
- Released quantities 0.2.4 check on R 4.6.2: Status OK, 725 expectations, no
  failures/warnings/skips; released errors 0.4.5 is unchanged.
- Six affected test files also pass with testthat 3.0.0 on host R 4.5.2: 254
  expectations, no failures/warnings/skips, including binding restoration and
  both new delegation regressions. This is a minimum-API check, not a claim that
  the archived framework builds unmodified on modern systems (see below).

### Archived testthat build limitation

Unmodified testthat 3.0.0 fails to build on Apple Silicon because its bundled
Catch debugger uses x86 assembly. Linux attempts additionally encounter obsolete
SIGSTKSZ handling and R C APIs removed in R 4.6 (SET_FORMALS and related APIs).
Those failed attempts are retained outside Git.

The successful minimum-version test uses an isolated R 4.5.2 host installation.
Only its bundled Catch debugger instruction was replaced by __builtin_trap();
temporary compiler flags CATCH_CONFIG_CPP11_NO_SHUFFLE and
_LIBCPP_ENABLE_CXX17_REMOVED_RANDOM_SHUFFLE select its old compatible shuffle
implementation. Testthat's R source/APIs are unchanged. None of these adjustments
is included in this repository or required by units, and newer testthat needs no
such adjustments. This supports retaining the declared minimum without adding
framework-build compatibility changes to the package.

## Focused conversion cost of restored public delegation

Existing conversion-controls.R runs the previous installed candidate and the
fixed installed package in four fresh sequential before/after/after/before
processes, with the same pinned dependencies, seed, fixtures and bench settings.
All checks/builds finished before timing began. This is a focused five-scenario
control, not a full benchmark rerun. Median of two per-process medians, ms:

| Scenario | Before review fixes | After | Change |
|---|---:|---:|---:|
| Scalar | 0.210 | 0.219 | +4.4% |
| 10 elements / eight pairs | 1.552 | 1.619 | +4.3% |
| 10,000 elements / eight pairs | 4.538 | 4.901 | +8.0% |
| 10,000 elements / 2,000 pairs | 742.943 | 797.296 | +7.3% |
| 100 quantities elements / two pairs | 1.696 | 0.980 | -42.2% |

Retain the unfavorable conversion costs: public-constructor delegation adds
approximately 0.009 ms scalar, 0.067 ms small, 0.362 ms large/few-pair and
54.352 ms many-pair in these controls. Preserving one constructor policy is the
reason for this correctness fix. No speedup against unchanged main is inferred
by multiplying these observations with historical ratios.

The quantities fallback implementation is unchanged: its favorable timing is
not evidence of an optimization. Its before observations are 1.452/1.940 ms
versus after 0.981/0.978 ms; retained process/measurement context matters. These
two-observation comparisons are not statistical significance tests.

All five saved conversion results match across four processes, including
structure and recognized errors identity-sharing. [Raw timing rows](conversion-runs.csv)
retain bench-visible allocation and GC counts; [summary](conversion-summary.csv).
The test helper itself has no effect on production performance.

## Evidence and remaining work

Sources are recorded in [source-hashes.csv](source-hashes.csv). Final build,
installed libraries, compatibility RDS files, test results, session metadata,
package-check logs and archived-framework build attempts remain outside Git at
`/tmp/units-review-final/` (old host framework at
`/tmp/units-review-fixes/old-testthat`). Conversion RDS files are not committed.

Reproduce focused conversion timings with tools/benchmark/conversion-controls.R,
using separate before/after libraries and the pinned dependency library in the
four-process order above. Each call writes its own PREFIX files.

Broader reverse-dependency validation remains necessary before a PR. No full
benchmark or broad reverse-dependency rerun was undertaken here. The testthat
minimum is identical to unchanged main; the temporary bump during review was
reverted at the user's request.
