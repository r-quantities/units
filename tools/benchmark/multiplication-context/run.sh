#!/bin/sh
# Queued timing plan. Usage: run.sh MAIN_LIB CAND_LIB DEPS INPUT OUTPUT MAIN_REV CAND_REV
set -eu
[ "$#" -eq 7 ]
case "$(pmset -g batt)" in *"Now drawing from 'AC Power'"*) ;; *) echo 'Timing requires mains power.' >&2; exit 1 ;; esac
context_main_library=$1
context_candidate_library=$2
context_dependencies=$3
context_input=$4
context_output=$5
context_main_revision=$6
context_candidate_revision=$7
if [ -e "$context_output/STARTED" ]; then echo 'Preserve the previous attempt; choose a fresh output directory.' >&2; exit 1; fi
mkdir -p "$context_output"
date -u > "$context_output/STARTED"
# Balanced fresh processes; every candidate variant gets the same recorded history.
for context_block in 1 2 3 4 5 6 7 8; do
  case "$context_block" in
    1|8) context_library=$context_main_library; context_revision=$context_main_revision; context_variant=current; context_version=main ;;
    2|7) context_library=$context_candidate_library; context_revision=$context_candidate_revision; context_variant=current; context_version=candidate ;;
    3|6) context_library=$context_candidate_library; context_revision=$context_candidate_revision; context_variant=fallback; context_version=candidate ;;
    4|5) context_library=$context_candidate_library; context_revision=$context_candidate_revision; context_variant=prepare; context_version=candidate ;;
  esac
  printf '%s %s %s\n' "$context_block" "$context_version" "$context_variant" > "$context_output/STAGE"
  Rscript --vanilla tools/benchmark/multiplication-context/worker.R "$context_library" "$context_dependencies" "$context_input" "$context_output/$context_block-$context_version-$context_variant" "$context_revision" "$context_variant" measure > "$context_output/$context_block.log" 2>&1
 done
# Instrumented secondary calls get their own fresh process/prefix, after primary runs.
for context_version in main candidate; do
  if [ "$context_version" = main ]; then context_library=$context_main_library; context_revision=$context_main_revision; else context_library=$context_candidate_library; context_revision=$context_candidate_revision; fi
  Rscript --vanilla tools/benchmark/multiplication-context/worker.R "$context_library" "$context_dependencies" "$context_input" "$context_output/components-$context_version" "$context_revision" current components > "$context_output/components-$context_version.log" 2>&1
 done
Rscript --vanilla tools/benchmark/multiplication-context/summarize.R "$context_output"
printf '%s\n' complete > "$context_output/STAGE"
