# One workload per fresh process; no preceding workload execution or retained outputs.
# Rscript --vanilla worker.R LIBRARY DEPS OUTPUT SCENARIO WORKLOAD ROLE BLOCK
args<-commandArgs(TRUE);stopifnot(length(args)==7L)
.libPaths(c(normalizePath(args[1]),normalizePath(args[2]),.libPaths()))
library(units)
stopifnot(normalizePath(dirname(find.package('units')))==normalizePath(args[1]))
for(p in c('bench','lobstr','quantities','errors'))stopifnot(requireNamespace(p,quietly=TRUE))
out<-args[3];wanted_scenario<-args[4];wanted_job<-args[5];role<-args[6];block<-as.integer(args[7])
ast<-as.list(parse('tools/benchmark/mixed.R'))
assignment<-function(z,name)is.call(z) && as.character(z[[1]])%in%c('<-','=') && is.symbol(z[[2]]) && as.character(z[[2]])==name
for(name in c('snapshot','scenarios','labels_for','key')) {
 z<-Filter(function(z)assignment(z,name),ast);stopifnot(length(z)==1L);eval(z[[1]])
}
# Load only the exact existing errors-ID normalizer, not its executable runner.
for(z in as.list(parse('tools/benchmark/mixed-compatibility.R')))
 if(assignment(z,'comparison_record'))eval(z)
loop<-Filter(function(z)is.call(z) && identical(z[[1]],as.name('for')) && identical(z[[2]],as.name('s')),ast)[[1]]
body<-as.list(loop[[4]])[-1]
job_loop<-which(vapply(body,function(z)is.call(z) && identical(z[[1]],as.name('for')) && identical(z[[2]],as.name('name')),TRUE))
stopifnot(length(job_loop)==1L)
s<-match(wanted_scenario,scenarios$scenario);stopifnot(!is.na(s));set.seed(20261130)
# Replay the original fixture RNG draws, without constructing/executing earlier cases.
if(s>1)for(prior in seq_len(s-1L)) {
 previous_n<-scenarios$n[prior];previous_labels<-labels_for(scenarios$k[prior])
 previous_id<-if(previous_n)sample(rep_len(seq_len(scenarios$k[prior]),previous_n)) else integer()
 previous_value<-runif(previous_n)
 previous_from<-previous_labels$from[previous_id]
 previous_shuffle<-sample(previous_from)
 if(previous_n)previous_take<-sample.int(previous_n,max(1L,previous_n%/%2L))
}
rm(list=intersect(ls(),c('previous_labels','previous_id','previous_value','previous_from','previous_shuffle','previous_take')))
rows<-sizes<-checks<-list()
# Evaluate the original scenario setup and job definitions verbatim.
for(expr in body[seq_len(job_loop-1L)])eval(expr)
job<-jobs[[wanted_job]];stopifnot(!is.null(job))
result<-job$run();decoded<-snapshot(result)
expected<-readRDS(file.path(out,'expected',paste0(wanted_scenario,'--',wanted_job,'.rds')))
stopifnot(identical(decoded,expected))
if(!is.null(job$reference))stopifnot(identical(decoded,snapshot(job$reference())))
expected<-NULL;invisible(gc())
b<-bench::mark(job$run(),min_time=.2,min_iterations=5L,max_iterations=2000L,check=FALSE,filter_gc=FALSE)
prefix<-file.path(out,paste(wanted_scenario,wanted_job,role,block,sep='--'))
record<-data.frame(scenario=wanted_scenario,workload=wanted_job,role=role,block=block,n=n,units=actual_k,matched_pairs=paired_k,shuffled_pairs=shuffled_k,groups=job$groups,operations=job$operations,median_ms=as.numeric(b$median)*1000,us_per_operation=as.numeric(b$median)*1e6/job$operations,allocated_bytes=as.numeric(b$mem_alloc),iterations=b$n_itr,gc=b$n_gc)
write.csv(record,paste0(prefix,'.csv'),row.names=FALSE)
saveRDS(list(decoded=decoded,raw=result,normalized=comparison_record(result),times=b$time,gc=b$gc),paste0(prefix,'.rds'))
writeLines(c(paste('Package:',find.package('units')),paste('Runner MD5:',tools::md5sum('tools/benchmark/mixed.R')),paste('Lockfile MD5:',tools::md5sum('tools/benchmark/environment/renv.lock')),capture.output(sessionInfo())),paste0(prefix,'-session.txt'))
cat(wanted_scenario,wanted_job,role,block,record$median_ms,'ms\n')
