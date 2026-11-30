# Discovering units in list-based mixed_units

The distinct-unit set is inexpensive to obtain. The more important question for
grouped arithmetic is obtaining an ID for **every element**, then grouping indices
by those IDs. In pure R, repeated unit extraction and key construction/list matching
dominate; matching precomputed character keys is already cheap.

These are experimental helpers under `tools/benchmark/`, not package changes.
The input remains the unchanged list representation from main `d01bffe`.

## Distinct-unit dictionary only

Medians in milliseconds, 10,000 elements. Results preserve first-occurrence order.

| Method | 8 units | 2,000 units | 8 units, independently allocated objects |
| --- | ---: | ---: | ---: |
| `unique(unclass(units(x)))` | 10.602 | 11.646 | 12.221 |
| Direct attributes, then `unique()` | 1.903 | 2.466 | 2.814 |
| `unique()` on pre-extracted attributes only | 0.357 | 0.849 | 0.985 |
| Native IDs, then extract representative units | 0.263 | 2.026 | 2.913 |

The pre-extracted row is a component measurement, not an end-to-end alternative.
Pure R is sufficient if only the distinct units are needed. Independently allocated
unit objects are produced by serializing/deserializing each scalar's unit metadata
separately, so equal units have different list addresses.

## IDs for every element

Each method returns integer group IDs in first-occurrence order. Medians in
milliseconds, including extraction and matching, for 10,000 elements:

| Method | 8 units | 2,000 units | Independently allocated, 8 units |
| --- | ---: | ---: | ---: |
| Public `units()`, pretty string keys | 176.052 | 219.635 | 177.584 |
| Public `units()`, `ud_char()` keys | 33.600 | 38.375 | 34.509 |
| Direct attributes, `ud_char()` keys | 22.325 | 28.084 | 23.274 |
| Public `units()`, list `unique()`/`match()` | 38.574 | 73.978 | 41.902 |
| Direct attributes, list `unique()`/`match()` | 30.561 | 66.446 | 33.507 |
| Native structural string hashing | 1.664 | 5.638 | 2.077 |
| Native hashing with a local unit-pointer cache | 0.236 | 1.648 | 2.861 |

The pure-R list approach avoids formatting, but `match()` on lists is expensive.
It also needs restrictions on metadata, described below. Pretty printing is
particularly unsuitable for a grouping key. `ud_char()` is faster but not an exact
structural encoding for every symbolic representation.

The native prototype encodes numerator and denominator sequences with token counts,
length-prefixed UTF-8 strings, and a separate NA marker. `std::unordered_map` compares
complete keys, so hash collisions do not merge unequal encodings. The optional cache
maps a previously seen unit-object address to its already established structural ID.
On a new address it still performs structural lookup; equal units at different
addresses merge correctly. The cache exists only for one function call.

Most constructor-produced elements share their unit objects, which makes this cache
effective. With no sharing, its bookkeeping costs more than structural hashing alone,
but it remains fast in absolute terms. Object sharing is an optimization opportunity,
not a representation invariant or a correctness requirement.

## Where the R time goes

Component measurements for 10,000 elements and eight types:

| Component | Median ms |
| --- | ---: |
| Public unit extraction | 10.080 |
| Direct attribute extraction | 1.508 |
| Pretty keys from pre-extracted units | 160.701 |
| `ud_char()` keys from pre-extracted units | 20.338 |
| `unique()`/`match()` on precomputed character keys | 0.109 |
| `unique()`/`match()` on pre-extracted unit lists | 27.208 |

These separately timed components need not add exactly to the end-to-end medians.
In particular, changing only `unique()` on character keys will not address the
dominant cost of extracting and constructing those keys.

## Group and unit-pair construction

Adding index groups with `split()` costs relatively little once IDs are available.
The paired benchmark discovers units independently on both operands, combines
their IDs, and constructs groups. Both operands have equal lengths here; recycling
and other arithmetic behavior are outside this experiment.

| Native cached route, 10,000 elements | 8 units | 2,000 units |
| --- | ---: | ---: |
| IDs | 0.236 ms | 1.648 ms |
| IDs plus index groups | 0.365 ms | 1.926 ms |
| Both operands plus pair groups | 0.876 ms | 4.802 ms |

The many-unit paired fixture has 9,994 observed pairs. The CSV records the actual
count for each scenario; this fixture uses a different random stream from the
whole-operation baseline. The pointer-cache route also took 0.0013 ms for ten
elements and 4.412 ms for 100,000 elements with eight unit types. Small-vector and
many-unit results are included in the complete CSV, not just the favorable case.

## Correctness boundaries

Discovery uses exact standard symbolic representations, not physical convertibility:
metres and centimetres must remain separate groups. The experiment checks all
candidates against expected partitions on every timed fixture, plus a separate
small `identical()`-based oracle for adversarial cases.

- Unitless metadata with an empty numerator and metadata containing the literal
  term `"1"` have the same `ud_char()` string. Likewise, a single term `"m*s"`
  and the two terms `c("m", "s")` collide. Some fixtures deliberately construct
  such representations directly; these are not claims about the parser's output.
- A pointer-only control produced 30 groups for 30 independent objects containing
  only three distinct units. It must not be used as the equality criterion.
- Extra attributes on symbolic-unit objects are ignored by the tested list
  `match()` route, even though `unique()` itself retains the distinction. The
  native prototype explicitly rejects extra attributes/subclasses or decorated
  term vectors instead of silently discarding their distinctions.
- NULL elements are distinguished from known dimensionless units. Missing numeric
  values retain their known unit groups. The timed missing-element fixture tests
  NULL elements; adversarial tests cover symbolic NA terms separately.
- The quantities fixture tests unit discovery only. Discovering its units correctly
  does **not** authorize batching its arithmetic or dropping per-element errors.

All native and list-matching variants matched the ordinary/adversarial standard
unit representations tested. The extra-attribute case is recorded separately:
native rejection is intentional and requires a fallback in production. None of
these prototypes implements the complete scalar-class/attribute eligibility check
that grouped arithmetic will need. Direct attribute access must likewise be
restricted to eligible ordinary objects so subclass unit methods remain respected.

## Implementation implication

Unit discovery need not be the bottleneck. If we pursue native support, a small
per-call helper can return IDs and representative indices while combining unit
discovery with eligibility checks and, potentially, numeric extraction. It can
preserve list storage and continue delegating each homogeneous operation to the
ordinary units methods. No persistent dictionary or invalidation mechanism is
needed. Values carrying errors or unsupported metadata should retain the existing
element-wise arithmetic path.

For a pure-R arithmetic prototype, direct extraction is worthwhile, but neither
pretty strings nor unguarded `ud_char()`/list matching is a universal equality
solution. A representative-only `unique()` result also does not solve element
assignment cheaply. Whole-operation benchmarks must determine whether the extra
native code is worthwhile once scalar-result reconstruction is included.

## Reproduction and artifacts

From the repository root, with the dependency environment restored:

```sh
Rscript --vanilla tools/benchmark/unit-discovery.R "$selected_library" \
  "$dependency_library" tools/benchmark/results/unit-discovery
Rscript --vanilla tools/benchmark/unit-discovery-dictionary.R "$selected_library" \
  "$dependency_library" tools/benchmark/results/unit-discovery-dictionary
```

The native prototypes are compiled with `Rcpp::sourceCpp()` into a temporary cache;
Rcpp is already a dependency. Run sequentially. The scripts use a fixed seed, include
GC iterations, and target 0.15 seconds with at least five and at most 1,000 iterations.
The main experiment records 297 measurements across 11 scenarios; the dictionary
experiment adds 16 measurements. These are exploratory medians from one session
per experiment, not whole-operation speedups or performance guarantees. Allocations
from C++ standard containers are not captured by R's allocation profiler, so native
allocation figures are incomplete.

- [All stage timings](timings.csv)
- [Correctness cases, including rejected/unsafe routes](correctness.csv)
- [Main experiment session and source hashes](session.txt)
- [Distinct-unit dictionary timings](dictionary-timings.csv)
- [Dictionary experiment session and source hashes](dictionary-session.txt)
