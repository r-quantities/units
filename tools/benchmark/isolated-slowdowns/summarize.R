# Rscript --vanilla summarize.R OUTPUT
out<-commandArgs(TRUE)[1];destination<-'tools/benchmark/isolated-slowdowns'
cases<-read.csv(file.path(out,'cases.csv'));full<-read.csv('tools/benchmark/full-comparison/comparison.csv')
observations<-rows<-list()
for(i in seq_len(nrow(cases))) {
 key<-cases$key[i];records<-list();reference<-NULL
 for(block in 1:4) {
  role<-if(block%in%c(1,4))'main' else 'candidate';prefix<-file.path(out,paste(key,role,block,sep='--'))
  a<-read.csv(paste0(prefix,'.csv'));stopifnot(nrow(a)==1)
  record<-readRDS(paste0(prefix,'.rds'))
  if(block==1) reference<-record else stopifnot(identical(reference$decoded,record$decoded),identical(reference$normalized,record$normalized))
  records[[block]]<-a
 }
 t<-do.call(rbind,records);observations[[i]]<-t
 m<-t[t$role=='main',];c<-t[t$role=='candidate',]
 bm<-median(m$median_ms);cc<-median(c$median_ms)
 f<-full[full$scenario==cases$scenario[i] & full$workload==cases$workload[i],];stopifnot(nrow(f)==1)
 rows[[i]]<-data.frame(scenario=cases$scenario[i],workload=cases$workload[i],n=t$n[1],units=t$units[1],groups=t$groups[1],operations=t$operations[1],
  main_ms=bm,candidate_ms=cc,delta_ms=cc-bm,overhead_percent=100*(cc/bm-1),
  main_min_ms=min(m$median_ms),main_max_ms=max(m$median_ms),candidate_min_ms=min(c$median_ms),candidate_max_ms=max(c$median_ms),
  nonoverlap_slower=min(c$median_ms)>max(m$median_ms),
  main_us_per_operation=median(m$us_per_operation),candidate_us_per_operation=median(c$us_per_operation),
  main_allocated_bytes=median(m$allocated_bytes),candidate_allocated_bytes=median(c$allocated_bytes),
  main_gc_min=min(m$gc),main_gc_max=max(m$gc),candidate_gc_min=min(c$gc),candidate_gc_max=max(c$gc),
  full_main_ms=f$main_ms,full_candidate_ms=f$candidate_ms,full_overhead_percent=f$overhead_percent)
}
s<-do.call(rbind,rows)
write.csv(s,file.path(destination,'comparison.csv'),row.names=FALSE)
write.csv(do.call(rbind,observations),file.path(destination,'all-runs.csv'),row.names=FALSE)
write.csv(s[s$nonoverlap_slower,],file.path(destination,'consistent-slowers.csv'),row.names=FALSE)
writeLines(c(paste(nrow(cases),'selected cases; four fresh processes per case in main/candidate/candidate/main order.'),
 'Every isolated result matches its unchanged-main full-benchmark expected result.',
 'Within each isolated case, decoded results and raw results normalized only for recognized errors ID sharing match across all four processes.',
 'The original runner fixture setup and job definitions are evaluated verbatim; earlier fixture RNG draws are replayed without running earlier workloads.',
 'Original bench parameters retained: min_time=.2, min_iterations=5, max_iterations=2000, filter_gc=FALSE.',
 'No full benchmark rerun, package code change, heuristic change or reverse-dependency rerun.',
 'Two observations per version; non-overlapping observed ranges are not a statistical significance test.'),file.path(destination,'validation.txt'))
cat(nrow(cases),'cases validated and summarized.\n')
