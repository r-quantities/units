# Read-only observation of released errors' covariance-registry state.
args<-commandArgs(TRUE)
.libPaths(c(normalizePath(args[1]),normalizePath(args[2]),.libPaths()));library(quantities)
registry<-get('ht',asNamespace('errors'))
state<-function(){keys<-ls(registry);c(ids=length(keys),links=sum(vapply(keys,function(k)length(ls(registry[[k]])),0L)))}
rows<-list();x<-NULL;result<-NULL
for(iteration in 1:8) {
 result<-x<-NULL;invisible(gc());invisible(gc())
 cleared<-state()
 x<-errors::set_errors(mixed_units(rep(1.25,10),rep_len(c('m','cm'),10)),.1)
 before<-state();elapsed<-system.time(result<-x*2)
 after<-state()
 rows[[iteration]]<-data.frame(iteration=iteration,cleared_ids=cleared[1],cleared_links=cleared[2],before_ids=before[1],before_links=before[2],after_ids=after[1],after_links=after[2],elapsed_ms=unname(elapsed['elapsed'])*1000)
}
x<-result<-NULL;invisible(gc());invisible(gc())
write.csv(do.call(rbind,rows),file.path(args[3],'quantities-registry.csv'),row.names=FALSE)
writeLines(c(paste('After clearing all inputs/results and two GCs:',paste(state(),collapse=', ')),paste('errors version:',packageVersion('errors'))),file.path(args[3],'quantities-registry.txt'))
