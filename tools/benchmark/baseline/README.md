# List-based mixed_units baseline

For an isolated comparison of the four commits since the previous benchmark, see
the [controlled commit comparison](commit-comparison/README.md).

Recorded on 2026-11-30 using unchanged main `d01bffe2afbb8a3b48ded76963fdc0d463eda0bc`,
installed from a Git archive into a separate library. Dependencies come from the
benchmark renv lockfile (including quantities 0.2.4 and errors 0.4.5). R 4.5.2, arm64 macOS.

All 306 workloads completed across 11 scenarios. Arithmetic, construction and
ordinary mixed conversion matched their element-wise references before timing.
These checks cover workload results, not overall API compatibility.
The separate compatibility runner also recorded its 163 baseline cases: 125 values,
38 captured errors and zero dependency skips. Its RDS report remains in the ignored
`../results/main-compatibility.rds` file for comparison with the candidate.

## Whole-vector operations

Medians in milliseconds; each large fixture has 10,000 elements.

| Scenario | Scale | Add | Multiply matched | Multiply shuffled | Divide shuffled | Convert | Drop units | As units |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| large-1 | 584.860 | 401.886 | 941.769 | 467.008 | 378.942 | 52.846 | 90.503 | 347.959 |
| large-2 | 607.071 | 518.089 | 439.485 | 449.109 | 581.620 | 51.846 | 221.007 | 343.319 |
| large-8 | 518.986 | 689.775 | 457.676 | 565.461 | 2226.515 | 66.312 | 194.691 | 753.115 |
| large-2000 | 626.794 | 990.664 | 488.908 | 492.336 | 24336.426 | 1465.177 | 87.720 | 479.839 |

The 2,000-unit fixture has 2,000 matched pairs and 9,994 shuffled pairs. Its units
are compound products with bounded exponents, so unit complexity also contributes
to the cost, especially scalar division/simplification. `as_units()` uses a
separate m/cm fixture for every scenario, not the heterogeneous main fixture.

## Small vectors and uncertainty

Medians in milliseconds.

| Scenario | Scale | Add | Multiply shuffled | Convert |
| --- | ---: | ---: | ---: | ---: |
| scalar | 0.053 | 0.044 | 0.047 | 0.391 |
| small-2 | 0.470 | 0.385 | 0.415 | 0.711 |
| small-8 | 0.500 | 0.419 | 0.436 | 2.150 |
| medium-2 | 4.673 | 4.037 | 4.331 | 1.096 |
| medium-8 | 4.761 | 4.168 | 4.322 | 2.666 |
| quantities-2 | 1316.565 | 3629.285 | 9096.794 | 1.197 |

The quantities fixture contains 100 elements with per-element errors. Those
timings are a separate baseline for the uncertainty-preserving path. They are
sensitive to errors/covariance bookkeeping and garbage collection; compare runs
in fresh sessions using the same scenario order and pinned dependencies.

## Element-wise access and replacement

Microseconds per operation. Loops perform 100 operations; their CSV median_ms
is total loop time. Assignment costs include copying the shared input as needed.

| Scenario | Scalar [ | Scalar [[ | Loop [ | Loop [[ | Loop [[ replacement |
| --- | ---: | ---: | ---: | ---: | ---: |
| scalar | 3.321 | 0.369 | 2.814 | 0.315 | 0.318 |
| medium-2 | 3.444 | 0.369 | 2.935 | 0.326 | 0.351 |
| large-2 | 4.592 | 0.410 | 3.280 | 0.327 | 0.686 |
| large-2000 | 3.977 | 1.394 | 12.256 | 0.340 | 0.734 |

## Recorded artifacts

- [All timings and allocation estimates](main-timings.csv)
- [Retained sizes](main-sizes.csv)
- [Session, timestamps, source commit and runner/lockfile hashes](main-session.txt)

Medians include GC iterations, with at least five iterations and adaptive sampling
for cheap operations. These are exploratory local measurements, not performance
guarantees. Allocation estimates can undercount small allocations and are not peak
memory. Raw diagnostic RDS results remain in the ignored `../results/` directory.
See the [benchmark instructions](../README.md) for reproduction and limitations.
