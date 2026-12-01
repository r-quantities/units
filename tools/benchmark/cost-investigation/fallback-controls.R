# Diagnostic replay and other-class fallbacks; retain all ordinary method guards.
args<-commandArgs(TRUE)
.libPaths(c(normalizePath(args[1]),normalizePath(args[2]),.libPaths()));library(units)
ns<-asNamespace('units');prep<-get('mixed_prepare',ns);as_u<-get('.as.units',ns);grouped<-get('.mixed_ops_grouped',ns)
labels<-paste0('qfall',vapply(0:1999,function(i)paste0(letters[(i%/%676)%%26+1],letters[(i%/%26)%%26+1],letters[i%%26+1]),''))
for(i in seq_along(labels)) install_unit(labels[i],paste(format(1+i/20000,digits=12),'m'))
metadata<-lapply(labels,function(s)units(set_units(1,s,mode='standard')))
make<-function(n,k)structure(lapply(rep_len(seq_len(k),n),function(j)as_u(1.25,metadata[[j]])),class=c('mixed_units','list'))
capture<-function(f) {
 w<-m<-list();err<-NULL
 cond<-function(x)list(class=class(x),message=conditionMessage(x))
 value<-tryCatch(withCallingHandlers(f(),warning=function(x){w[[length(w)+1L]]<<-cond(x);invokeRestart('muffleWarning')},message=function(x){m[[length(m)+1L]]<<-cond(x);invokeRestart('muffleMessage')}),error=function(x){err<<-cond(x);NULL})
 list(value=value,warnings=w,messages=m,error=err)
}
legacy<-function(x,y,op) {
 z<-if(op=='+') mapply(function(x,y){x+y},x,y,SIMPLIFY=FALSE) else mapply(function(x,y){x*y},x,y,SIMPLIFY=FALSE)
 structure(z,class=c('mixed_units','list'))
}
rows<-list();checks<-list();j<-0L
for(n in c(300L,10000L)) {
 k<-if(n==300)8L else 2000L;x<-make(n,k)
 for(case in c('policy-first','policy-last',if(n==300)c('matrix-right','matrix-left'))) {
  y<-x;left<-x;op<-'+'
  if(case=='policy-first') y[[1]]<-set_units(1.25,s)
  if(case=='policy-last') y[[n]]<-set_units(1.25,s)
  if(case=='matrix-right') {y<-matrix(1:3);op<-'*'}
  if(case=='matrix-left') {left<-matrix(1:3);y<-x;op<-'*'}
  public<-function()if(op=='+')left+y else left*y
  stopifnot(identical(capture(public),capture(function()legacy(left,y,op))))
  checks[[paste(n,case)]]<-list(public=capture(public),fallback=capture(function()legacy(left,y,op)))
  for(block in seq_len(4)) {
   funs<-list(prepare_x=function()prep(unclass(x)),grouped_attempt=function()grouped(left,y,op),fallback=function()legacy(left,y,op),current=public)
   if(block %in% c(2,3)) funs<-rev(funs)
   for(stage in names(funs)) {
    invisible(gc());b<-bench::mark(capture(funs[[stage]]),check=FALSE,min_time=.05,min_iterations=3,max_iterations=30,filter_gc=FALSE)
    j<-j+1L;rows[[j]]<-data.frame(n=n,k=k,case=case,block=block,stage=stage,ms=as.numeric(b$median)*1000,bytes=as.numeric(b$mem_alloc),gc=b$n_gc)
   }
  }
 }
}
write.csv(do.call(rbind,rows),file.path(args[3],'fallback-controls.csv'),row.names=FALSE)
saveRDS(checks,file.path(args[3],'fallback-observations.rds'))
