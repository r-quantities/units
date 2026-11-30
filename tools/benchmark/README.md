# Mixed-units compatibility experiment

`mixed-compatibility.R` records public behavior without changing package code.
Run the **same runner** in separate R sessions against installations of unchanged
`main` and the candidate. Its first argument must be the library containing the
intended `units` installation; it verifies that this installation was loaded.

```sh
Rscript tools/benchmark/mixed-compatibility.R /tmp/lib-main /tmp/main-compatibility.rds
Rscript tools/benchmark/mixed-compatibility.R /tmp/lib-candidate /tmp/candidate-compatibility.rds /tmp/main-compatibility.rds
```

The candidate run exits with status 1 on any difference. It saves its report
before comparing, so failures remain inspectable. Different runner cases or
schema versions require a new baseline. Use distinct baseline and output files.

Each case starts with fresh fixtures. The report retains the returned R object,
including its classes, attributes, names and underlying type. Warnings, messages
and errors retain their condition classes and text. Comparisons use `identical()`;
they do not normalize away storage, diagnostics or numeric differences. Expected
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
No tidyr cases are currently included. The runner is not a reverse-dependency
check, and the finite case list is not a claim of overall compatibility.

Generated RDS reports belong outside the repository; local RDS files and the
`results/` directory are ignored. Performance measurements will be added
separately, before optimizing arithmetic.
