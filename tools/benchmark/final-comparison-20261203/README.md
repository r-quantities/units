# Final controlled full comparison (2026-12-03)

Complete, with observed background CPU activity. Main d01bffe2afbb8a3b48ded76963fdc0d463eda0bc and candidate
5648f334b07459dc32143ec5c77df68232ebae7b are frozen into separate source trees
and freshly installed libraries under /tmp/units-final-benchmark-20261203/.
The candidate includes the final review fixes, testthat workaround and drop
probe removal. The working tree was clean at snapshot time. Revdep validation
is complete, and no validation containers are active.

The user confirmed the computer is otherwise idle, on stable power, with sleep
disabled. AC power, low-power-mode off and sleep=0 were observed before setup.
A temporary caffeinate idle-sleep assertion additionally covers the run; no
permanent power settings are changed. Installation and compatibility validation
finish before a 45-second settling period and the timing sequence.

Uses the unchanged 306-workload mixed.R runner, pinned benchmark dependencies,
fixed seed and sampling settings. Four sequential fresh R processes:
main/candidate/candidate/main. All 231 compatibility cases are checked first
with optional dependencies required. Raw RDS/logs are ignored under raw/;
previously disturbed and interrupted runs remain separate.

telemetry.py samples AC/battery status, swap, memory counters/pressure, CPU usage
and highest CPU processes every approximately 60 seconds. CPU iostat sampling
covers one second per snapshot, so brief activity can be missed. Process CPU
percentages are sampled process accounting, not instrumented attribution of CPU
time to each benchmark call. Telemetry
runs throughout both versions with the same low-overhead protocol. Thermal
status is attempted before/after; unavailable readings are retained explicitly,
not interpreted as proof of absence of throttling.

run.sh performs setup, compatibility checks, the complete sequence and automatic
summarization. An error stops the sequence; partially completed timing files are
retained and must not silently become primary results. It must not be restarted
on top of this output directory without preserving any interrupted attempt.

No package implementation, heuristic, fixtures or benchmark sampling changed.
The sequence is complete. Interpretation and any exclusion of earlier disturbed
runs must account for the background activity documented below. No evidence
cleanup has started.


## Completed results and telemetry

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
or reconfigured. No automatic repeat was started.

All unfavorable results remain in [comparison.csv](comparison.csv) and
[slower-cells.csv](slower-cells.csv), with run ranges, allocations and GC context.
The earlier disturbed runs remain separately preserved. Final PR presentation,
further investigation and evidence cleanup should follow review of these findings.
The pipeline and telemetry monitor have exited, releasing the temporary sleep
assertion; no benchmark or validation work remains running.
