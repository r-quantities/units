#!/bin/sh
# Run from repository root. Sources/libraries are frozen outside the working tree.
set -eu
comparison_root=/tmp/units-final-benchmark-20261203
comparison_output="$PWD/tools/benchmark/final-comparison-20261203/raw"
comparison_dependencies="$PWD/tools/benchmark/environment/renv/library/macos/R-4.5/aarch64-apple-darwin20"
comparison_main=d01bffe2afbb8a3b48ded76963fdc0d463eda0bc
comparison_candidate=5648f334b07459dc32143ec5c77df68232ebae7b
mkdir -p "$comparison_output"
finish() {
  touch "$comparison_output/monitor-stop"
  if [ -n "${comparison_monitor_pid:-}" ]; then wait "$comparison_monitor_pid" || true; fi
}
trap finish EXIT
printf '%s\n' preparing > "$comparison_output/stage.txt"
R_LIBS_USER="$comparison_dependencies" R CMD INSTALL --library="$comparison_root/main-library" "$comparison_root/main-source" > "$comparison_output/main-install.log" 2>&1
R_LIBS_USER="$comparison_dependencies" R CMD INSTALL --library="$comparison_root/candidate-library" "$comparison_root/candidate-source" > "$comparison_output/candidate-install.log" 2>&1
Rscript --vanilla tools/benchmark/mixed-compatibility.R "$comparison_root/main-library" "$comparison_output/main-compatibility.rds" "--deps=$comparison_dependencies" --require-optional > "$comparison_output/main-compatibility.log" 2>&1
Rscript --vanilla tools/benchmark/mixed-compatibility.R "$comparison_root/candidate-library" "$comparison_output/candidate-compatibility.rds" "$comparison_output/main-compatibility.rds" "--deps=$comparison_dependencies" --require-optional > "$comparison_output/candidate-compatibility.log" 2>&1
# Allow installation/check CPU activity to settle before the controlled sequence.
printf '%s\n' settling > "$comparison_output/stage.txt"
sleep 45
pmset -g batt > "$comparison_output/power-before.txt"
pmset -g custom > "$comparison_output/power-settings.txt"
pmset -g therm > "$comparison_output/thermal-before.txt" 2>&1 || true
rm -f "$comparison_output/monitor-stop"
python3 tools/benchmark/final-comparison-20261203/telemetry.py "$comparison_output/telemetry.jsonl" "$comparison_output/monitor-stop" &
comparison_monitor_pid=$!
for comparison_run in main-1 candidate-1 candidate-2 main-2; do
  case "$comparison_run" in
    main-*) comparison_library="$comparison_root/main-library"; comparison_revision="$comparison_main" ;;
    candidate-*) comparison_library="$comparison_root/candidate-library"; comparison_revision="$comparison_candidate" ;;
  esac
  printf '%s\n' "$comparison_run" > "$comparison_output/stage.txt"
  Rscript --vanilla tools/benchmark/mixed.R "$comparison_library" "$comparison_output/$comparison_run" "$comparison_dependencies" "$comparison_revision" > "$comparison_output/$comparison_run.log" 2>&1
 done
printf '%s\n' summarizing > "$comparison_output/stage.txt"
pmset -g batt > "$comparison_output/power-after.txt"
pmset -g therm > "$comparison_output/thermal-after.txt" 2>&1 || true
touch "$comparison_output/monitor-stop"
wait "$comparison_monitor_pid"
comparison_monitor_pid=
Rscript --vanilla tools/benchmark/final-comparison-20261203/summarize.R "$comparison_output" > "$comparison_output/summary.log" 2>&1
printf '%s\n' complete > "$comparison_output/stage.txt"
