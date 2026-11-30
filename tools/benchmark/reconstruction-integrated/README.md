# Integrated native scalar reconstruction

`mixed_reconstruct()` is now an internal package routine in `src/mixed.cpp`,
registered through generated Rcpp wrappers. Grouped arithmetic calls it in place
of the per-scalar R `lapply()` reconstruction. The existing eligibility and result
checks, sparse-group guard, diagnostic replay and element-wise fallback remain.
`drop_units(result)` and `units(result)` still run through R's ordinary methods.

No representation change, persistent cache, new dependency or vctrs integration
is introduced. The output remains a list of independent scalar units objects.
The helper preserves payload types, NA/NaN/Inf, names and supplied unit metadata.
It does no arithmetic, conversion or simplification.

## Installed before/after controls

The before version was built from an archive of parent commit `23cd746`; the
integrated version was installed from this working tree into a separate library.
Four fresh R sessions ran sequentially in before/integrated/integrated/before
order with the same pinned dependencies, fixtures and runner. Unlike the original
prototype experiment, no namespace replacement or sourceCpp helper was involved.
The table shows medians of the two session medians, in milliseconds.

| 10,000 elements, 8 unit types | Before | Integrated | Further speedup |
| --- | ---: | ---: | ---: |
| Scale | 25.280 | 3.696 | 6.84x |
| Add | 33.863 | 6.202 | 5.46x |
| Multiply shuffled pairs | 27.636 | 10.521 | 2.63x |
| Equality, no reconstruction | 5.817 | 5.499 | 1.06x |

These are gains over the already-grouped arithmetic implementation, not main's
original element-wise arithmetic. Equality and slicing do not use reconstruction;
their timing changes are controls for session/allocation variation.

| 10,000 elements, 2,000 unit types | Before | Integrated | Further speedup |
| --- | ---: | ---: | ---: |
| Scale | 184.059 | 211.559 | 0.87x (15% slower) |
| Add | 250.210 | 214.415 | 1.17x |
| Multiply almost-unique pairs, fallback | 530.490 | 526.513 | 1.01x |
| Equality, no reconstruction | 156.552 | 152.634 | 1.03x |

The unfavorable many-unit scaling result is retained. The targeted same-session
repeat from the prototype study was also rerun against the installed helper.
It uses separately generated operands with seed 42, direct grouped functions,
R/native/native/R blocks of ten iterations, and GC before each block while
retaining GC during timing. It measured scaling at 196.046 ms with R reconstruction
versus 163.124 ms native (1.20x), and addition at 242.103 versus 221.342 ms (1.09x).
This does not establish a reliable many-unit speedup or explain away the fresh-
session regression: fixture, execution context and GC differ. The few-unit gains
are clear; high-diversity scaling remains worth profiling.

Ten-element/eight-type arithmetic remained within 0.5% of the before timings in
the fresh sessions. Those cases use the same sparse-group fallback. All 15 saved
control results match across all four sessions, including values, unit metadata,
names and class. Allocation figures are profiler estimates and undercount small
R allocations; they are not retained or peak memory.

## Validation

- Full installed-package suite: 1,049 passing expectations, no failures or skips.
- All 163 compatibility records match the saved main baseline, including warning
  and error text, quantities errors/identity sharing, and main-saved objects.
- The expanded runner completed all 306 workloads in `--check-only` mode. Its
  saved diagnostic results match the main baseline exactly. No full-matrix timing
  rerun is claimed here; fresh timings come from the focused controls above.
- New regression tests compare the installed native constructor directly with
  `lapply(values, .as.units, value=unit)` for doubles, integers, logicals, complex
  values, names, missing values, empty vectors and opaque unit metadata.
- Tests cover input immutability, mutation independence between output scalars,
  rejected rich/matrix inputs, forced garbage collection, and one native packing
  call per unit pair in actual grouped arithmetic.
- `R CMD check --no-manual --no-build-vignettes` has no errors or notes. Three
  warnings remain: the previously documented R-header compiler warning for
  `-Wfixed-enum-extension`, and two warnings about unbuilt vignettes. Examples,
  compiled-code checks, tests and vignette R code pass.

The existing benchmark setup also recognizes the installed helper for future
R-versus-native construction comparisons, retaining the historical sourceCpp
prototype for older installed versions. The new regression tests are in
`tests/testthat/test_mixed_reconstruction.R`.

Full reverse-dependency validation is still outstanding before a PR/release;
quantities is explicitly covered by the installed tests and compatibility runner.

## Reproduction and artifacts

Build parent `23cd746` and the working tree into separate package libraries, using
the pinned benchmark dependency library. Run sequentially in the order above:

```sh
Rscript --vanilla tools/benchmark/arithmetic-controls.R "$selected_library" \
  "$dependency_library" "$output_prefix"
```

The targeted repeat uses `reconstruction-repeat.R LIBRARY DEPS PREFIX`; its setup
automatically uses `units:::mixed_reconstruct()` when available. Raw RDS records
remain under ignored `../results/` paths. No RDS files are added to version control.

- [All installed control timings](timings.csv)
- [Aggregate comparison](summary.csv) and [sessions](sessions.txt)
- [Targeted repeat timings](repeat-timings.csv) and [session](repeat-session.txt)
- [Package check](package-check.txt)
- [Compatibility validation](compatibility.txt) and [package tests](tests.txt)
- [Integrated source hashes](source-hashes.csv)
