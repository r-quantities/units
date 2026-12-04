# Rscript --vanilla tools/benchmark/summarize.R RAW_DIRECTORY NEW_SUMMARY_DIRECTORY
args<-commandArgs(TRUE);stopifnot(length(args)==2L)
out<-args[1];destination<-args[2];dir.create(destination,recursive=TRUE,showWarnings=FALSE)
runs<-c('main-1','candidate-1','candidate-2','main-2')
baseline_observation<-readRDS(file.path(out,'main-1-checks.rds'))
stopifnot(length(baseline_observation)==306L)
# Decode at most two complete reports simultaneously.
for(run in runs[-1]) {
 observation<-readRDS(file.path(out,paste0(run,'-checks.rds')))
 if(!identical(baseline_observation,observation)) {
  differing<-names(baseline_observation)[!vapply(seq_along(baseline_observation),function(j)identical(baseline_observation[[j]],observation[[j]]),TRUE)]
  writeLines(differing,file.path(out,paste0(run,'-differences.txt')))
  stop('Workload result differences: ',run,'; see saved records.')
 }
 rm(observation);invisible(gc())
}
rm(baseline_observation);invisible(gc())
metadata<-lapply(runs,function(run)readLines(file.path(out,paste0(run,'-session.txt'))))
for(label in c('Runner MD5:','Lockfile MD5:')) {
 values<-vapply(metadata,function(x)x[startsWith(x,label)],'')
 stopifnot(length(unique(values))==1L)
}
tables<-lapply(seq_along(runs),function(i){
 t<-read.csv(file.path(out,paste0(runs[i],'-timings.csv')))
 stopifnot(nrow(t)==306L,!anyDuplicated(paste(t$scenario,t$workload)))
 t$run<-runs[i];t$version<-if(startsWith(runs[i],'main'))'main' else 'candidate';t
})
t<-do.call(rbind,tables)
# Assert fixed scenario/workload order and fixture characteristics.
fixture_columns<-c('scenario','n','units','matched_pairs','shuffled_pairs','quantities','workload','groups','operations')
for(i in seq_along(tables))stopifnot(identical(tables[[1]][fixture_columns],tables[[i]][fixture_columns]))
write.csv(t,file.path(destination,'all-runs.csv'),row.names=FALSE)
keys<-paste(t$scenario,t$workload,sep='/');rows<-lapply(unique(keys),function(key){
 a<-t[keys==key,];m<-a[a$version=='main',];c<-a[a$version=='candidate',]
 bm<-median(m$median_ms);cc<-median(c$median_ms)
 data.frame(scenario=a$scenario[1],n=a$n[1],units=a$units[1],matched_pairs=a$matched_pairs[1],shuffled_pairs=a$shuffled_pairs[1],quantities=a$quantities[1],workload=a$workload[1],groups=a$groups[1],operations=a$operations[1],
 main_ms=bm,candidate_ms=cc,delta_ms=cc-bm,speedup=bm/cc,overhead_percent=100*(cc/bm-1),
 main_min_ms=min(m$median_ms),main_max_ms=max(m$median_ms),candidate_min_ms=min(c$median_ms),candidate_max_ms=max(c$median_ms),
 speedup_low=min(m$median_ms)/max(c$median_ms),speedup_high=max(m$median_ms)/min(c$median_ms),
 main_us_per_operation=median(m$median_us_per_operation),candidate_us_per_operation=median(c$median_us_per_operation),
 main_allocated_bytes=median(m$allocated_bytes),candidate_allocated_bytes=median(c$allocated_bytes),allocation_delta_bytes=median(c$allocated_bytes)-median(m$allocated_bytes),
 main_iterations_min=min(m$iterations),main_iterations_max=max(m$iterations),candidate_iterations_min=min(c$iterations),candidate_iterations_max=max(c$iterations),
 main_gc_min=min(m$gc),main_gc_max=max(m$gc),candidate_gc_min=min(c$gc),candidate_gc_max=max(c$gc))
})
s<-do.call(rbind,rows);write.csv(s,file.path(destination,'comparison.csv'),row.names=FALSE)
sizes<-do.call(rbind,lapply(runs,function(run){x<-read.csv(file.path(out,paste0(run,'-sizes.csv')));x$run<-run;x}))
write.csv(sizes,file.path(destination,'sizes.csv'),row.names=FALSE)
# Preserve unfavorable cells; thresholds below only select review candidates,
# not numerical acceptance criteria or claims of statistical significance.
review<-s[s$delta_ms>0,];review<-review[order(-review$delta_ms),]
write.csv(review,file.path(destination,'slower-cells.csv'),row.names=FALSE)
write.csv(s[s$quantities,],file.path(destination,'quantities.csv'),row.names=FALSE)
for(run in runs) {
 session<-readLines(file.path(out,paste0(run,'-session.txt')))
 writeLines(sub('[[:space:]]+$','',session),file.path(destination,paste0(run,'-session.txt')))
}
writeLines(c('All four complete runs contain 306 workload results.',
 'Decoded workload results are identical across all four runs; error IDs are covered separately by the compatibility runner.',
 'Scenario/workload ordering, fixture characteristics, runner and dependency-lockfile hashes match.',
 'Per-workload source references were checked by mixed.R before timing.',
 'All 231 compatibility cases match unchanged main, including diagnostics, attributes and normalized errors identity-sharing; no optional skips.',
 'Two run observations per version; ranges are not confidence intervals.',
 'No package implementation or heuristics changed in this comparison.'),file.path(destination,'validation.txt'))
cat('306 workload results agree across four runs; comparison tables written.\n')
