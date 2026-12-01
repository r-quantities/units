# as_units investigation — no production changes

**Follow-up for a separate PR (agreed 2026-12-01).** Substantive `c.units`
optimization is out of scope for the current list-based mixed-units PR. Keep
`as_units.mixed_units()` and ordinary concatenation unchanged there. This report
is the starting evidence for a later shared-concatenation optimization, which
requires its own compatibility review and validation; the prototype is not a
ready-to-merge implementation. The follow-up is also recorded in
[AGENTS.md](../../../AGENTS.md#separate-pr-follow-up-ordinary-concatenation).

Investigated revision `6cbd521e5aaa3198115a356ac652affb8578e9ef`, including all
previous arithmetic, conversion, dropping and constructor optimizations. This is
not a comparison with unchanged main. Neither R package code nor C++ is changed
by this investigation; only experiment scripts, observations and documentation
are added.

## Existing path and remaining cost

`as_units.mixed_units()` calls `do.call(c, x)`, then ordinary `set_units()` targeting
`units(x[[1]])`. On compatible input, `c.units`:

1. Removes NULL arguments and takes the first remaining argument's unit.
2. Checks each argument's metadata against that unit.
3. Checks convertibility of nonmatching arguments, then converts them individually
   through ordinary methods.
4. Calls `drop_units()` on each argument and concatenates the numeric results.

The final assignment is only about 0.007–0.009 ms on the timed fixtures. It should
remain delegated, even though it is normally a no-op here. The substantive cost
is inside `c.units`, where a mixed scalar list produces thousands of method calls.
Recent constructor improvements do not accelerate this compatible-input branch:
it does not call the mixed constructor. They do help its incompatible/allow_mixed
construction branch, which is not the successful as_units path studied here.

For 10,000 elements and eight compatible unit types, separate diagnostic medians
are approximately 12 ms for metadata classification, 170 ms for convertibility,
327 ms for conversion and 102 ms for dropping units/concatenation. They were timed
separately, with conversion inputs prepared in advance for the last component;
**do not add them into an exact decomposition**. A sampled call profile puts about
99% of cumulative sampled time under `c.units`; cumulative percentages overlap.

## Exploratory opportunity, not a proposed package implementation

`study.R` contains an intentionally limited, unnamed/plain-double prototype:
prepare the full vector, coalesce each unit type into one ordinary vector, delegate
to `c.units` and ordinary final assignment, then restore element order. It does
not implement conversion rules or use a sampling/reuse heuristic.

The table averages session medians from two fresh sessions, with public/prototype
job order reversed between sessions (prototype/public/public/prototype overall).
The same final runner, fixtures and pinned dependencies were used. The earlier
initial run is retained separately in `exploratory-first-run.csv`. Components and
profiling ran separately; no concurrent build/check ran during these timings.
`timings.csv` retains allocation, iteration and GC records.

| Fixture | Elements | Unit types | Current as_units ms | Grouped prototype ms |
| --- | ---: | ---: | ---: | ---: |
| Scalar | 1 | 1 | 0.0161 | 0.0292 |
| Small | 10 | 2 | 0.3228 | 0.1079 |
| Same unit | 10,000 | 1 | 91.044 | 1.772 |
| Two compatible types | 10,000 | 2 | 359.058 | 1.919 |
| Eight, shuffled | 10,000 | 8 | 589.288 | 2.368 |
| Eight, blocked | 10,000 | 8 | 567.527 | 2.532 |
| Many, five elements per type | 10,000 | 2,000 | 1869.500 | 388.405 |
| Every type distinct | 2,000 | 2,000 | 453.661 | 497.974 |

All prototype values, types, names and attributes match the public method on
these fixtures, as do the observations across the two sessions. This is **not**
a compatibility claim for a production optimization. The scalar and all-distinct
regressions are retained. For the homogeneous case, measured allocation increases
from 651,560 to 851,744 bytes; for eight types it decreases from 1,207,160 to
923,088 bytes. Zero-byte small-case observations do not establish zero allocation.

Full preparation takes about 1.5–1.6 ms for the 10,000-element few-type fixtures,
and 2.3 ms for the 2,000-element distinct fixture (initial run; raw data retained).
It is small relative to the existing scalar concatenation cost. We should not
import the drop-units prefix probe or cutoff into this operation by analogy.
The cost study should compare complete alternatives before selecting any gate.

These are profiling fixtures, not a controlled factorial distribution experiment.
The first unit is the existing output-unit policy, so different orderings can
change the reference unit and conversion workload. A future controlled ordering
study must hold that reference fixed. Many-type fixtures use distinct symbolic
products of metre prefixes, all convertible to length; this also varies metadata
complexity, not only the number of types.

## Why the implementation belongs in shared c.units

Even though the prototype calls `c.units`, it changes that call's argument shape.
A registered method may inspect arity, names or individual arguments. A runtime
characterization override confirms that existing as_units forwards the original
two or 100 scalar arguments and respects its returned values and names. Coalescing
before dispatch would send fewer arguments. Therefore retaining a generic call
alone is not sufficient to guarantee the current delegation contract.

A production approach should leave the as_units wrapper and public concatenation
call shape intact, and investigate a guarded optimization **inside the ordinary
shared `c.units` method**. That method already receives lists of ordinary units
arguments; it need not know mixed storage. Preserve its convertibility policy,
ordinary conversion/drop method delegation, naming, types and diagnostics. Do not
copy those rules into an independent as_units path or discard uncertainty metadata.
This remains a design recommendation, not implemented code.

Further benchmarks should distinguish argument count from total measurement count:
10,000 scalars and eight vectors containing 10,000 values already give c.units very
different dispatch costs. Also vary the fraction already in the first unit, since
those arguments skip conversion. Joint unit counts/frequencies and reference-unit
selection matter in addition to vector length.

## Existing behavior that must be preserved or explicitly reconsidered

`characterize.R` records 19 cases in `behavior.csv`, with raw values/conditions in
ignored `raw/`. The public c.units override is installed only in the isolated R
process and restored after the characterization.

- Names come from ordinary concatenation, including inner/outer name composition.
  A missing outer name becomes the literal string "NA" on the tested path. Blindly
  restoring `names(x)` would change that behavior.
- A later NULL is omitted by concatenation; a NULL first element still causes the
  final original-first-element unit lookup to fail. Known-unit NA remains NA.
- Empty input errors through `set_units(NULL, ...)`.
- Nonconvertible input errors. Setting allow_mixed=TRUE does not make successful
  homogeneous coercion possible; this path eventually errors on the mixed setter.
- A `value="cm"` argument in `...` is currently ignored by this method.
- Integer payloads can remain integer, and nonscalar elements can flatten into a
  longer result with composed names.
- Released quantities retains quantities/errors classes and converted uncertainty
  values. Raw paired input/output observations retain identity objects; a future
  optimization needs explicit uncertainty and identity-sharing regression coverage.

These results characterize existing behavior, including awkward cases; they do
not propose silent fixes. No package implementation changed, so the existing
231-case suite and broader reverse-dependency reports were not rerun or claimed
as validation of the prototype. Any implementation needs expanded compatibility,
method-override tests and appropriate package/reverse-dependency checks.

## Reproduction

Use a separate installed build and the pinned dependency library, from repo root:

```sh
Rscript --vanilla tools/benchmark/as-units-investigation/study.R LIB DEPS PREFIX reverse
Rscript --vanilla tools/benchmark/as-units-investigation/study.R LIB DEPS PREFIX whole
Rscript --vanilla tools/benchmark/as-units-investigation/study.R LIB DEPS PREFIX components
Rscript --vanilla tools/benchmark/as-units-investigation/characterize.R LIB DEPS PREFIX
```

Run sequentially in fresh sessions. `sessions.txt`, `behavior-session.txt` and
`source-hashes.csv` identify the environment and sources. RDS files are ignored by
the existing benchmark ignore rules and also retained under `/tmp/units-asunits/`.
