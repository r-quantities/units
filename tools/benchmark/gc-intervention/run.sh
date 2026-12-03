#!/bin/sh
# Same seven arguments as multiplication-context/run.sh. Never started during preparation.
set -eu
[ "$#" -eq 7 ]
case "$(pmset -g batt)" in *"Now drawing from 'AC Power'"*) ;; *) echo 'Timing requires mains power.' >&2; exit 1 ;; esac
gc_main_lib=$1; gc_candidate_lib=$2; gc_deps=$3; gc_input=$4; gc_output=$5; gc_main_rev=$6; gc_candidate_rev=$7
if [ -e "$gc_output/STARTED" ]; then echo 'Choose a fresh attempt directory.' >&2; exit 1; fi
mkdir -p "$gc_output"
date -u > "$gc_output/STARTED"
for gc_block in 1 2 3 4 5 6 7 8; do
  case "$gc_block" in
    1|8) gc_lib=$gc_main_lib; gc_rev=$gc_main_rev; gc_version=main; gc_condition=none ;;
    2|7) gc_lib=$gc_candidate_lib; gc_rev=$gc_candidate_rev; gc_version=candidate; gc_condition=none ;;
    3|6) gc_lib=$gc_candidate_lib; gc_rev=$gc_candidate_rev; gc_version=candidate; gc_condition=full ;;
    4|5) gc_lib=$gc_main_lib; gc_rev=$gc_main_rev; gc_version=main; gc_condition=full ;;
  esac
  printf '%s %s %s\n' "$gc_block" "$gc_version" "$gc_condition" > "$gc_output/STAGE"
  Rscript --vanilla tools/benchmark/gc-intervention/worker.R "$gc_lib" "$gc_deps" "$gc_input" "$gc_output/$gc_block-$gc_version-$gc_condition" "$gc_rev" current measure "$gc_condition" > "$gc_output/$gc_block.log" 2>&1
 done
Rscript --vanilla tools/benchmark/gc-intervention/summarize.R "$gc_output"
printf '%s\n' complete > "$gc_output/STAGE"
