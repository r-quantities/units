#!/bin/sh
# From repo root: MAIN_LIB CAND_LIB DEPS NEW_OUTPUT MAIN_COMMIT CAND_COMMIT
set -eu
[ "$#" -eq 6 ] || { echo 'Usage: run-comparison.sh MAIN_LIB CAND_LIB DEPS NEW_OUTPUT MAIN_COMMIT CAND_COMMIT' >&2; exit 1; }
comparison_main_library=$1
comparison_candidate_library=$2
comparison_dependencies=$3
comparison_output=$4
comparison_main_revision=$5
comparison_candidate_revision=$6
if [ -e "$comparison_output/STARTED" ]; then echo 'Choose a new output directory; preserve the earlier attempt.' >&2; exit 1; fi
mkdir -p "$comparison_output"
if command -v pmset >/dev/null 2>&1; then
  pmset -g batt > "$comparison_output/power-before.txt"
  grep -q "Now drawing from 'AC Power'" "$comparison_output/power-before.txt" || { echo 'Timing requires mains power.' >&2; exit 1; }
  pmset -g custom > "$comparison_output/power-settings.txt"
else
  echo 'Power state not automatically available; caller must ensure stable power.' > "$comparison_output/power-before.txt"
fi
date -u > "$comparison_output/STARTED"
comparison_monitor_pid=
finish() {
  touch "$comparison_output/monitor-stop"
  if [ -n "$comparison_monitor_pid" ]; then wait "$comparison_monitor_pid" || true; fi
}
trap finish EXIT
printf '%s\n' compatibility > "$comparison_output/STAGE"
Rscript --vanilla tools/benchmark/mixed-compatibility.R "$comparison_main_library" "$comparison_output/main-compatibility.rds" "--deps=$comparison_dependencies" --require-optional > "$comparison_output/main-compatibility.log" 2>&1
Rscript --vanilla tools/benchmark/mixed-compatibility.R "$comparison_candidate_library" "$comparison_output/candidate-compatibility.rds" "$comparison_output/main-compatibility.rds" "--deps=$comparison_dependencies" --require-optional > "$comparison_output/candidate-compatibility.log" 2>&1
printf '%s\n' settling > "$comparison_output/STAGE"
sleep "${BENCHMARK_SETTLE_SECONDS:-45}"
if [ "${BENCHMARK_TELEMETRY:-1}" = 1 ] && command -v python3 >/dev/null 2>&1; then
  python3 tools/benchmark/telemetry.py "$comparison_output/telemetry.jsonl" "$comparison_output/monitor-stop" &
  comparison_monitor_pid=$!
else
  echo 'System telemetry disabled or python3 unavailable.' > "$comparison_output/telemetry-unavailable.txt"
fi
for comparison_run in main-1 candidate-1 candidate-2 main-2; do
  case "$comparison_run" in
    main-*) comparison_library=$comparison_main_library; comparison_revision=$comparison_main_revision ;;
    candidate-*) comparison_library=$comparison_candidate_library; comparison_revision=$comparison_candidate_revision ;;
  esac
  printf '%s\n' "$comparison_run" > "$comparison_output/STAGE"
  Rscript --vanilla tools/benchmark/mixed.R "$comparison_library" "$comparison_output/$comparison_run" "$comparison_dependencies" "$comparison_revision" > "$comparison_output/$comparison_run.log" 2>&1
done
printf '%s\n' summarizing > "$comparison_output/STAGE"
touch "$comparison_output/monitor-stop"
if [ -n "$comparison_monitor_pid" ]; then wait "$comparison_monitor_pid"; comparison_monitor_pid=; fi
Rscript --vanilla tools/benchmark/summarize.R "$comparison_output" "$comparison_output/summary" > "$comparison_output/summary.log" 2>&1
printf '%s\n' complete > "$comparison_output/STAGE"
