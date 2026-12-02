#!/bin/sh
# Run from repository root with separately installed exact source revisions.
set -eu
comparison_main_library=$1
comparison_candidate_library=$2
comparison_dependencies=$3
comparison_output=$4
comparison_main_revision=$5
comparison_candidate_revision=$6
mkdir -p "$comparison_output"
Rscript --vanilla tools/benchmark/mixed-compatibility.R "$comparison_main_library" "$comparison_output/main-compatibility.rds" "--deps=$comparison_dependencies" --require-optional > "$comparison_output/main-compatibility.log" 2>&1
Rscript --vanilla tools/benchmark/mixed-compatibility.R "$comparison_candidate_library" "$comparison_output/candidate-compatibility.rds" "$comparison_output/main-compatibility.rds" "--deps=$comparison_dependencies" --require-optional > "$comparison_output/candidate-compatibility.log" 2>&1
# Sequential fresh sessions, unchanged runner and sampling: main/candidate/candidate/main.
Rscript --vanilla tools/benchmark/mixed.R "$comparison_main_library" "$comparison_output/main-1" "$comparison_dependencies" "$comparison_main_revision" > "$comparison_output/main-1.log" 2>&1
Rscript --vanilla tools/benchmark/mixed.R "$comparison_candidate_library" "$comparison_output/candidate-1" "$comparison_dependencies" "$comparison_candidate_revision" > "$comparison_output/candidate-1.log" 2>&1
Rscript --vanilla tools/benchmark/mixed.R "$comparison_candidate_library" "$comparison_output/candidate-2" "$comparison_dependencies" "$comparison_candidate_revision" > "$comparison_output/candidate-2.log" 2>&1
Rscript --vanilla tools/benchmark/mixed.R "$comparison_main_library" "$comparison_output/main-2" "$comparison_dependencies" "$comparison_main_revision" > "$comparison_output/main-2.log" 2>&1
