# Final implementation versus unchanged main (2026-12-03)

Main d01bffe2afbb8a3b48ded76963fdc0d463eda0bc; candidate
5648f334b07459dc32143ec5c77df68232ebae7b. Separate fresh installations, pinned
benchmark dependencies, unchanged 306-workload runner, balanced fresh sessions
main/candidate/candidate/main. The candidate includes final delegation fixes,
the base-R test helper and drop-probe removal. Production code matches the
revdep-validated 742f045 snapshot.

This completed comparison has an observed background-CPU caveat. The user left
the computer idle on mains with sleep disabled; telemetry still detected macOS
mediaanalysisd activity. Interpret gains and unfavorable observations with that
limitation, not as interference-free guarantees. Earlier disturbed/interrupted
runs remain in the [archive](https://github.com/niklhart/units/tree/mixed-units-list-investigation-2026-12-03/tools/benchmark/full-comparison).

[Comparison](comparison.csv), [all individual sessions](all-runs.csv),
[retained sizes](sizes.csv), [validation](validation.txt), [source hashes](source-hashes.csv).
Session files identify libraries, supplied revisions, runner/lockfile hashes and
sampling. Raw RDS/logs/telemetry stay ignored in raw/. Hashes refer to the measured
sources, not a new experiment during cleanup. Reproduction uses the general
[benchmark workflow](../README.md); historical launch scripts are in the archive.

## Results

All four fresh sessions completed, 306/306 workloads each. All saved decoded
results agree across the four sessions; scenario order, fixture characteristics,
runner/lockfile hashes and ordinary element-wise references are checked. The
separate 231-case compatibility comparison agrees with main, with no optional
skips. Measurement ran 12:11:09–13:22:37 CET (71 minutes 28 seconds).

Representative complete-call medians (two session medians per version):

| Elements / types | Workload | Main ms | Candidate ms | Main / candidate |
|---|---|---:|---:|---:|
| 10,000 / 8 | Scalar multiplication | 579.409 | 3.395 | 170.7x |
| 10,000 / 8 | Addition | 772.339 | 5.745 | 134.4x |
| 10,000 / 8 | Construction | 40.488 | 1.251 | 32.4x |
| 10,000 / 8 | Conversion | 61.816 | 5.456 | 11.3x |
| 10,000 / 8 | Dropping units | 143.763 | 2.374 | 60.6x |
| 10,000 / 2,000 | Shuffled multiplication | 485.368 | 703.963 | 0.69x |
| 10,000 / 2,000 | Unknown-NULL scaling | 545.400 | 530.900 | 1.03x |

The earlier large-2,000 unknown-NULL scaling slowdown does not reproduce here.
Shuffled multiplication remains unfavorable: +218.595 ms (+45.0%), main ranges
485.24–485.50 ms versus candidate 679.76–728.16 ms, without overlap. This cannot
be dismissed using the isolated controls. The many-type shuffled division
aggregate is +8.8% (+2.036 seconds); its observed ranges nearly touch. Other
large relative slowdowns involve variable microsecond list operations and
empty dispatch; inspect all observations rather than interpreting percentages
alone. No small overall overhead bound follows from this comparison.

### User idleness did not guarantee absence of background work

All 70 power samples show AC; swap use stays zero, and sampled memory-free
percentage is 89–93%. The user left the computer idle and disabled sleep.
Nevertheless, system telemetry captured macOS mediaanalysisd with reported CPU
above 100% in 26 samples, reaching 275.4%. It appears among the recorded top
processes in 48 samples. [Observed process samples](background-cpu.csv) retain
those readings; missing top-process entries are not assigned a value of zero.

Counts of mediaanalysisd readings above 100% by session: main-1 nine, candidate-1
one, candidate-2 two, main-2 fourteen. Background work was therefore uneven, and
this is not an interference-free idle-machine comparison. More such readings
occur during the main sessions, so these data do not establish that background
work caused the candidate's multiplication penalty. No particular slowdown is
attributed to the daemon without further evidence.

The sampled CPU/memory data cannot rule out brief disturbances or thermal effects.
Before/after pmset reports no recorded thermal/performance warning level, not a
continuous temperature or CPU-frequency history. No daemon was killed, paused
or reconfigured. Subsequent controlled diagnostics paused/restored the daemon with user permission;
see [the diagnostic summary](../diagnostics/README.md).

All unfavorable results remain in [comparison.csv](comparison.csv) and
[individual runs](all-runs.csv), with run ranges, allocations and GC context.
The earlier disturbed runs remain separately preserved. The extreme case is retained as a limitation; deeper investigation is deferred
for this PR. No production forced-GC change was made.
The pipeline and telemetry monitor have exited, releasing the temporary sleep
assertion; no benchmark or validation work remains running.
