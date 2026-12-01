# Guard-preserving A/B/B/A controls for joint pairs above the current reuse gate.
args<-commandArgs(TRUE)
.libPaths(c(normalizePath(args[1]),normalizePath(args[2]),.libPaths()));library(units)
ns<-asNamespace('units');as_u<-get('.as.units',ns)
forced_helper<-get('.mixed_ops_grouped',ns);removed<-0L
rewrite<-function(z) {
 if(identical(z,quote(if(2*length(groups)>n) return(NULL)))) {removed<<-removed+1L;return(NULL)}
 if(is.call(z)) for(i in seq_along(z)) z[i]<-list(rewrite(z[[i]]))
 z
}
body(forced_helper)<-rewrite(body(forced_helper));stopifnot(removed==1L)
alphabetic<-function(i)paste0(letters[(i%/%676)%%26+1],letters[(i%/%26)%%26+1],letters[i%%26+1])
labels<-paste0('qcost',vapply(0:9999,alphabetic,''))
for(i in seq_along(labels)) install_unit(labels[i],paste(format(1+i/20000,digits=12),'m'))
metadata<-lapply(labels[1:100],function(s)units(set_units(1,s,mode='standard')))
make<-function(id)structure(lapply(id,function(j)as_u(1.25,metadata[[j]])),class=c('mixed_units','list'))
legacy<-function(x,y,op) {
 z<-switch(op,add=mapply(function(x,y){x+y},x,y,SIMPLIFY=FALSE),compare=mapply(function(x,y){x==y},x,y,SIMPLIFY=TRUE),multiply=mapply(function(x,y){x*y},x,y,SIMPLIFY=FALSE))
 if(is.list(z)) structure(z,class=c('mixed_units','list')) else z
}
rows<-list();j<-0L
for(n in c(1000L,10000L)) {
 k<-if(n==1000)32L else 100L;set.seed(20261201)
 id<-sample(rep_len(seq_len(k),n));other<-sample(id);x<-make(id);y<-make(other)
 groups<-length(unique(paste(id,other,sep=':')))
 for(op in c('add','compare','multiply')) for(block in seq_len(4)) {
  funs<-list(fallback=function()legacy(x,y,op),current=function()switch(op,add=x+y,compare=x==y,multiply=x*y),forced=function()forced_helper(x,y,switch(op,add='+',compare='==',multiply='*')))
  if(block %in% c(2,3)) funs<-rev(funs)
  for(stage in names(funs)) {
   stopifnot(identical(funs[[stage]](),legacy(x,y,op)))
   invisible(gc());b<-bench::mark(funs[[stage]](),check=FALSE,min_time=.1,min_iterations=3,max_iterations=50,filter_gc=FALSE)
   j<-j+1L;rows[[j]]<-data.frame(n=n,k=k,groups=groups,operation=op,block=block,stage=stage,ms=as.numeric(b$median)*1000,bytes=as.numeric(b$mem_alloc),gc=b$n_gc)
  }
 }
}
write.csv(do.call(rbind,rows),file.path(args[3],'arithmetic-confirmation.csv'),row.names=FALSE)
