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
The complete investigative history is preserved by the
[archive tag](https://github.com/niklhart/units/tree/mixed-units-list-investigation-2026-12-03).

## Provenance and reproduction

Frozen candidate 742f045f6d320b613892cb697e857beef3b0bf43; unchanged main
d01bffe2afbb8a3b48ded76963fdc0d463eda0bc. Production code/tests match the final
benchmark candidate 5648f334. Bulk checks use released CRAN units as reference;
seven isolated follow-ups use unchanged main. Tarball versions/MD5s, selected
bulk targets and session metadata are retained here. The original bulk was
resumed across commute stops; two incomplete downloads were preserved and
replaced with matching verified archives before resumption. All 165 comparisons
finished; EmissV was checked separately.

Use the [workflow](../README.md) to prepare verified sources and run fresh checks.
Raw SQLite/check directories, RDS objects and logs remain ignored under
revdep/checks/list-optimization/final-20261203/. No binary check objects are committed.
The archive preserves detailed progress records and earlier checks; they are not
additional final-candidate passes. No new tests or timings were run to consolidate
these reports. The general final-snapshot summarizer accepts an explicit database
directory and report destination, and opens the database read-only.
