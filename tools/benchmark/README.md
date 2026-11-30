# Mixed-units compatibility experiment

`mixed-compatibility.R` records public behavior without changing package code.
Run the **same runner** in separate R sessions against installations of unchanged
`main` and the candidate. Its first argument must be the library containing the
intended `units` installation; it verifies that this installation was loaded.

Restore the dedicated dependency environment, then select its library explicitly.
Run these commands from the repository root (with `renv` installed):

```sh
Rscript --vanilla tools/benchmark/environment/restore.R
dependency_library="$(Rscript --vanilla -e 'cat(renv::paths$library(project="tools/benchmark/environment"))')"
Rscript --vanilla tools/benchmark/mixed-compatibility.R /tmp/lib-main /tmp/main-compatibility.rds \
  "--deps=$dependency_library" --require-optional
Rscript --vanilla tools/benchmark/mixed-compatibility.R /tmp/lib-candidate /tmp/candidate-compatibility.rds \
  /tmp/main-compatibility.rds "--deps=$dependency_library" --require-optional
```

Install the baseline and candidate builds of `units` into `/tmp/lib-main` and
`/tmp/lib-candidate` first. Both runs use the same released quantities/errors and
other dependencies pinned in `environment/renv.lock`. The selected build library
precedes the dependency library, whose released `units` is only a dependency
installation and is never the version under test. Package versions and paths are
recorded in each report. Use the same R version and dependency library for both runs.

The nested environment has its own activation file; the package root is not
activated. Its installed library is ignored by Git. `renv::restore()` reproduces
the lockfile; to deliberately update dependencies, load this environment, install
the desired releases, and call `renv::snapshot(type = "all")`. Review and commit
the lockfile change. This environment also includes `bench` and `lobstr` for the
subsequent timing benchmark.

The candidate run exits with status 1 on any difference. It saves its report
before comparing, so failures remain inspectable. Different runner cases or
schema versions require a new baseline. Use distinct baseline and output files.

Each case starts with fresh fixtures. The report retains the returned R object,
including its classes, attributes, names and underlying type. Warnings, messages
and errors retain their condition classes and text. Comparisons use `identical()`;
they do not normalize away storage, diagnostics or numeric differences. The one
exception is errors-package identity tokens: ID environments are replaced
with traversal-order identifiers and their finalizer flags for comparison, retaining sharing relationships
within each case. Raw objects remain unchanged in the saved reports. Expected
baseline errors are observations, not runner failures. Printed differences show
both object structures; the saved reports retain the complete objects.

Coverage includes construction and conversion, list access and iteration,
replacement with numbers/NA/NULL, concatenation, recycling, arithmetic in both
operand orders, matrix and ordinary-units operands, missing elements, summaries,
equality, data-frame integration, and quantities with per-element errors.
Persistence cases operate on baseline objects deserialized in the candidate
process. Session information and the loaded package path accompany each report.

`dplyr`, `quantities` and `errors` are optional runner dependencies. Missing
dependencies produce explicit `skip` records and an incomplete-coverage message.
Matching skips do not constitute successful integration validation. Install the
same dependency versions in both environments before claiming complete coverage.
`--require-optional` exits with status 2 if any cases were skipped (status 1 takes
precedence when comparison differences are found).
No tidyr cases are currently included. The runner is not a reverse-dependency
check, and the finite case list is not a claim of overall compatibility.

Generated RDS reports belong outside the repository; local RDS files and the
`results/` directory are ignored. Performance measurements will be added
separately, before optimizing arithmetic.
