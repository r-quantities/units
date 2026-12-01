# Grouped mixed-unit conversion

Baseline: `0d44d09047221258035febad1d2d91d149db6a82`, before this conversion
rewrite. All variants retain list storage. Ordinary conversions still call the
registered `set_units.numeric` and `set_units.units` methods. No C++ changes or
new dependencies are needed.

## Implementation

The supported fast path preallocates a list and assigns each converted group to
its original positions. It avoids the data frame, `by()`, `rbind()` and sorting.
`mixed_prepare()` extracts ordinary scalar values and a structural unit dictionary;
source units are encoded once per dictionary entry. Source/target pairs retain
first-occurrence order and the legacy source-key equivalence. Ambiguous pasted
keys fall back rather than changing existing behavior.

Conversion still performs the ordinary source assignment, target conversion and
constructor normalization. The last assignment is necessary: the old constructor
reparses printable units, and overriding the ordinary numeric method must also
affect this step. `mixed_reconstruct()` only assembles the computed scalar results.
Unexpected result metadata, enriched inputs, subclasses, invalid names, empty
inputs and unusual recycling use the unchanged legacy conversion body.

The old method drops outer names and can reject missing names as invalid data-frame
row names. These behaviors are retained. Duplicate and blank names are supported.
Quantities/errors inputs retain the old conversion behavior through fallback;
this change does not repair any metadata loss in that old implementation.

## Measurement

`conversion-controls.R` runs installed builds with the pinned benchmark dependencies.
The order was baseline/bookkeeping/native/native/bookkeeping/baseline, with each
build in a fresh R session. The final run was otherwise idle. Values below are the
mean of two session medians; inspect `timings.csv` for individual medians, allocation,
iteration counts and GC. The intermediate preallocation implementation is saved
in `bookkeeping-method.R`; replace the corresponding conversion-method block in
`R/mixed.R` with it before installing that comparison build.

| Workload | Baseline ms | Bookkeeping ms | Native ms | Baseline/native |
| --- | ---: | ---: | ---: | ---: |
| One element | 0.411 | 0.244 | 0.227 | 1.81x |
| 10 elements, 8 unit pairs | 2.359 | 1.831 | 1.652 | 1.43x |
| 10,000 elements, 8 unit pairs | 63.677 | 61.847 | 5.360 | 11.88x |
| 10,000 elements, 2,000 unit pairs | 1403.183 | 1081.464 | 962.857 | 1.46x |
| 100 quantities elements, 2 pairs, after preceding workloads | 1.315 | 1.287 | 3.062 | 0.43x |

For 10,000 elements, measured allocation drops from 5.59 MB to 1.97 MB with eight
pairs, and from 577.55 MB to 2.66 MB with 2,000 pairs. Small-workload zero allocation
records reflect the profiler's observations, not proof of zero allocation.
All captured benchmark results are identical across variants.

The unfavorable quantities result is retained. An isolated balanced fresh-session
repeat (`quantities-repeat.csv`) measures 1.201 ms baseline and 1.228 ms native:
about 0.026 ms / 2.2% overhead. A same-process comparison after the mixed workload
(`context-repeat.txt`) measures the original method at 1.17 ms, the preserved
private method at 1.19 ms and current dispatch at 1.23 ms. Thus the short-window
slowdown is sensitive to preceding work/measurement state; its cause has not been
established, and the isolated result must not be used to erase it. These results
are not a claim of uniformly negligible quantities overhead in every workload.

The first guard unnecessarily rejected duplicate target names, sending the many-unit
case to fallback. `initial-guard-*.csv` retains those results, including a slowdown.
`overlapping-validation-*.csv` retains an earlier run overlapping validation.
A rejected first-element guard prototype (`early-guard-timings.csv`) did not remove
the quantities timing effect; it is not part of the package implementation.

Reproduce from the repository root, using separately installed variant libraries:

```sh
Rscript --vanilla tools/benchmark/conversion-controls.R LIBRARY DEPS OUTPUT_PREFIX
Rscript --vanilla tools/benchmark/conversion-controls.R LIBRARY DEPS OUTPUT_PREFIX quantities
```

Run variants sequentially in balanced order, without concurrent checks or builds.
RDS observations remain outside Git, currently under `/tmp/units-conversion/`.
`sessions.txt` and `source-hashes.csv` record versions, installations and inputs.

## Validation and limits

- All 196 compatibility cases match the baseline on R 4.5 and R 4.6, without skips.
  The expanded runner includes conversion names, recycling, NULL/NA values,
  quantities, aliases, scaled/compound/offset units and diagnostics.
- The full package suite passes on both versions. New tests exercise ordinary
  method overrides, normalization, grouping equivalence, fallback and diagnostics.
- Package checks have no errors or notes. The host has the same three warnings
  (compiler warning flag and two unbuilt-vignette warnings); Linux has the same
  two unbuilt-vignette warnings. NISTunits and measurements are unavailable in the
  host check, as before.
- Released quantities 0.2.4 passes a full reverse-dependency check on R 4.6 with
  zero errors, warnings or notes. The Linux compatibility baseline's conversion
  body was verified against the original saved method before that check.
- The previous 166-package reverse-dependency study predates this conversion
  change. It is not validation of this new code; rerun the broader check before
  a PR once the planned follow-up changes are ready.
