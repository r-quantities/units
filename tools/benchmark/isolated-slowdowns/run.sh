#!/bin/sh
# One workload per fresh R process, serial A/B/B/A within each workload.
set -eu
isolation_main_library=$1
isolation_candidate_library=$2
isolation_dependencies=$3
isolation_output=$4
Rscript --vanilla tools/benchmark/isolated-slowdowns/prepare.R "$isolation_output"
tail -n +2 "$isolation_output/cases.csv" | while IFS=, read -r isolation_scenario isolation_job isolation_key; do
 isolation_scenario=$(printf '%s' "$isolation_scenario" | tr -d '"')
 isolation_job=$(printf '%s' "$isolation_job" | tr -d '"')
 for isolation_block in 1 2 3 4; do
  case "$isolation_block" in
   1|4) isolation_role=main; isolation_library=$isolation_main_library ;;
   2|3) isolation_role=candidate; isolation_library=$isolation_candidate_library ;;
  esac
  Rscript --vanilla tools/benchmark/isolated-slowdowns/worker.R "$isolation_library" "$isolation_dependencies" "$isolation_output" "$isolation_scenario" "$isolation_job" "$isolation_role" "$isolation_block"
 done
done
