# Additional metadata-complexity controls. Sequential after the main timings.
args<-commandArgs(TRUE)
.libPaths(c(normalizePath(args[1]),normalizePath(args[2]),.libPaths()));library(units)
ns<-asNamespace('units')
for(nm in c('mixed_prepare','mixed_reconstruct','.as.units','.as.mixed_units','ud_pairs','.mixed_units_key')) assign(nm,get(nm,ns))
ast<-parse('tools/benchmark/cost-investigation/run.R')
for(z in ast) if(is.call(z) && identical(z[[1]],as.name('<-')) && is.symbol(z[[2]]) && as.character(z[[2]]) %in% c('prepare','classify','partition','execute','legacy','public','measure')) eval(z)
powers<-expand.grid(rep(list(0:6),4))[-1L,]
labels<-apply(powers,1,function(p) paste(paste0(c('m','s','kg','L')[p!=0],'^',p[p!=0]),collapse=' '))
rows<-list();j<-0L
for(n in c(300L,10000L)) for(k in c(8L,if(n==300)150L else 2000L)) {
 id<-rep_len(seq_len(k),n);x<-mixed_units(rep(1.25,n),labels[id]);y<-x
 for(op in c('drop','scale','add','multiply')) {
  p<-prepare(x,y,op);g<-partition(p,op)
  stopifnot(identical(legacy(x,y,op),execute(p,g,op)),identical(legacy(x,y,op),public(x,y,op)))
  funs<-list(prepare=function()prepare(x,y,op),histogram=function()classify(p,op),partition=function()partition(p,op),execution=function()execute(p,g,op),fallback=function()legacy(x,y,op),complete=function(){pp<-prepare(x,y,op);execute(pp,partition(pp,op),op)},current=function()public(x,y,op))
  for(stage in names(funs)) {t<-measure(funs[[stage]]);j<-j+1L;rows[[j]]<-data.frame(n=n,k=k,operation=op,stage=stage,ms=t[1],bytes=t[2],gc=t[4])}
 }
 write.csv(do.call(rbind,rows),file.path(args[3],'complexity.csv'),row.names=FALSE)
}
