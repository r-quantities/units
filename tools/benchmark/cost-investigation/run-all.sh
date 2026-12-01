#!/bin/sh
# Run from the repository root. All measurements are sequential.
set -eu
benchmark_library=$1
benchmark_dependencies=$2
benchmark_output=$3
mkdir -p "$benchmark_output"
for benchmark_rep in 1 2; do
 Rscript --vanilla tools/benchmark/cost-investigation/run.R "$benchmark_library" "$benchmark_dependencies" "$benchmark_output" "$benchmark_rep" > "$benchmark_output/run-$benchmark_rep.log" 2>&1
done
for benchmark_script in probes complexity confirm-drop confirm-arithmetic fallback-controls; do
 Rscript --vanilla "tools/benchmark/cost-investigation/$benchmark_script.R" "$benchmark_library" "$benchmark_dependencies" "$benchmark_output" > "$benchmark_output/$benchmark_script.log" 2>&1
done
# Balanced fresh-process order; the second replication reverses input-renewal order.
Rscript --vanilla tools/benchmark/cost-investigation/quantities-context.R "$benchmark_library" "$benchmark_dependencies" "$benchmark_output" fallback 1 > "$benchmark_output/quantities-fallback-1.log" 2>&1
Rscript --vanilla tools/benchmark/cost-investigation/quantities-context.R "$benchmark_library" "$benchmark_dependencies" "$benchmark_output" current 1 > "$benchmark_output/quantities-current-1.log" 2>&1
Rscript --vanilla tools/benchmark/cost-investigation/quantities-context.R "$benchmark_library" "$benchmark_dependencies" "$benchmark_output" current 2 > "$benchmark_output/quantities-current-2.log" 2>&1
Rscript --vanilla tools/benchmark/cost-investigation/quantities-context.R "$benchmark_library" "$benchmark_dependencies" "$benchmark_output" fallback 2 > "$benchmark_output/quantities-fallback-2.log" 2>&1
Rscript --vanilla tools/benchmark/cost-investigation/quantities-registry.R "$benchmark_library" "$benchmark_dependencies" "$benchmark_output" > "$benchmark_output/quantities-registry.log" 2>&1
Rscript --vanilla tools/benchmark/cost-investigation/analyze.R "$benchmark_output" > "$benchmark_output/analysis.log" 2>&1
Rscript --vanilla tools/benchmark/cost-investigation/collision-bound.R "$benchmark_output" > "$benchmark_output/collision-bound.log" 2>&1
Rscript --vanilla tools/benchmark/cost-investigation/plot.R "$benchmark_output" > "$benchmark_output/plot.log" 2>&1
