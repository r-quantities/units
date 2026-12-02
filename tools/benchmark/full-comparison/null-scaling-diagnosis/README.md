# Unknown-NULL scaling: first diagnostic controls

This workload starts from 10,000 mixed measurements, with 2,000 compound symbolic
unit types occurring five times each before missing elements are introduced.
NA list indices at positions 1, 101, ..., 9901 create 100 NULL entries, without
shortening the list. The operation is multiplication of that list by bare numeric
2, using the existing mixed arithmetic method. These are unknown-unit entries,
not known-unit measurements whose numeric value is NA. NULL * 2 follows main's
existing numeric(0) result behavior.

## Established path

The candidate calls mixed_prepare() on the left operand. It allocates a double
values vector and integer ID vector of length 10,000, then rejects the very first
NULL. It does not discover all units, prepare the right operand, build groups,
run grouped multiplication or reconstruct scalar results. It then uses the
original literal mapply multiplication. The extra profiled allocation is
120,096 bytes, matching the two unused preparation vectors and their headers.

The full comparison records 535–673 ms on main versus 1,120–1,133 ms on the
candidate. Those observations remain unchanged and require explanation.

## First isolated controls

`control.R` constructs same-shaped fixtures in one fresh candidate-library
session. One uses the historical main numeric constructor, evaluated with the
candidate namespace's ordinary methods; the other uses native assembly. Their
values, classes and attributes compare identical. The constructor data replay
uses the same scenario RNG draw pattern, but does not execute or retain the
preceding full benchmark workload history.

Four balanced blocks, 3–5 timed iterations per cell, GC included:

| Fixture | Public candidate arithmetic (ms) | Literal fallback (ms) |
|---|---:|---:|
| Historical R scalar assembly | 599.0 | 599.2 |
| Current native scalar assembly | 583.2 | 588.9 |
| Native input with a shared class vector | 592.0 | 593.1 |

These are medians across the four block medians, not a repeat of the original
full-suite baseline/candidate comparison. Sharing of class vectors differs
between constructors (one versus 2,000 distinct class-vector addresses); making
the native class vector shared did not recover an otherwise missing speedup.
That hypothesis is not supported by this control.

The isolated slowdown does not reproduce. Neither the dispatch wrapper nor
native-built inputs alone exhibit anything like the original 86% overhead in
this setting. This points investigation toward full-workflow allocation/GC and
retained-state effects, but does **not** establish their exact cause. Similar GC
counts in the full runs do not establish equal GC duration or collection levels.
The profile summaries in control.log do not include GC profiling, so they cannot
settle that question.

Next: profile this cell in its original preceding-workload context, measuring GC
time and collection levels, and compare public dispatch with literal fallback on
the same live input. Do not delete the unfavorable original observations or
claim that avoiding the 120 KB allocation alone fixes their half-second gap.
No package code or heuristic was changed.

The saved control script retains the actual /tmp paths used. Invoke it from the
repository root with candidate and pinned dependency library arguments; it also
reads the preserved unchanged-main source archive. Raw profiles are ignored;
CSV timings and the concise profile log are retained.
