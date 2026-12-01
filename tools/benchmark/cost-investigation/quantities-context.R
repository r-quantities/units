# Rscript --vanilla quantities-context.R LIB DEPS OUTPUT METHOD REP
args<-commandArgs(TRUE)
.libPaths(c(normalizePath(args[1]),normalizePath(args[2]),.libPaths()))
library(quantities)
method<-args[4];replicate<-as.integer(args[5])
make<-function(n) errors::set_errors(mixed_units(rep(1.25,n),rep_len(c('m','cm','mm','km','dm','um','nm','pm'),n)),.1)
f<-if(method=='fallback') function(x) structure(mapply(function(x,y){x*y},x,2,SIMPLIFY=FALSE),class=c('mixed_units','list')) else function(x)x*2
rows<-list();j<-0L
for(n in c(30L,100L)) for(mode in if(replicate==1)c('reuse','fresh') else c('fresh','reuse')) {
 x<-make(n);result<-NULL
 for(iteration in seq_len(if(n==30)8L else 4L)) {
  result<-NULL
  if(mode=='fresh') x<-make(n)
  invisible(gc());t<-system.time(result<-f(x))
  j<-j+1L;rows[[j]]<-data.frame(n=n,mode=mode,iteration=iteration,method=method,replicate=replicate,elapsed_ms=unname(t['elapsed'])*1000,user_ms=unname(t['user.self'])*1000)
 }
 x<-result<-NULL;invisible(gc())
}
write.csv(do.call(rbind,rows),file.path(args[3],paste0('quantities-',method,'-',replicate,'.csv')),row.names=FALSE)
writeLines(c(paste('quantities',packageVersion('quantities'),'errors',packageVersion('errors')),capture.output(sessionInfo())),file.path(args[3],paste0('quantities-',method,'-',replicate,'-session.txt')))
