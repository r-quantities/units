# Focused balanced A/B/B/A confirmation of missed gains and small-vector probing.
args<-commandArgs(TRUE)
.libPaths(c(normalizePath(args[1]),normalizePath(args[2]),.libPaths()));library(units)
ns<-asNamespace('units');prep<-get('mixed_prepare',ns);as_u<-get('.as.units',ns)
# Dropping does not parse these structural metadata, but every ordinary drop
# method is still invoked; the unit symbols need not be registered for this test.
make<-function(n,k,shape) {
 metadata<-lapply(seq_len(k),function(i) structure(list(numerator=paste0('qdrop',i),denominator=character()),class='symbolic_units'))
 set.seed(20261201);id<-if(shape=='balanced') sample(rep_len(seq_len(k),n)) else c(rep.int(1L,n-k+1L),seq.int(2L,k))
 if(shape=='head-late') id<-rev(id)
 structure(lapply(id,function(j) as_u(1.25,metadata[[j]])),class=c('mixed_units','list'))
}
forced<-function(x) {
 if(length(x)<2L || !identical(class(x),c('mixed_units','list')) ||
    !all(names(attributes(x)) %in% c('class','names'))) return(NULL)
 p<-prep(unclass(x));if(is.null(p)) return(NULL)
 tryCatch(withCallingHandlers({
  groups<-split(seq_along(x),p$id);out<-numeric(length(x))
  for(i in groups) {
   z<-drop_units(as_u(p$values[i],p$units[[p$id[i[1]]]]))
   if(typeof(z)!='double' || length(z)!=length(i) || length(attributes(z))) return(NULL)
   out[i]<-z
  }
  names(out)<-names(x);out
 },warning=function(w)stop('use element-wise drop_units'),message=function(m)stop('use element-wise drop_units')),error=function(e)NULL)
}

rows<-list();j<-0L
for(n in c(300L,10000L)) for(k in if(n==300)c(8L,150L,270L,300L) else c(8L,2000L,5000L,9000L,10000L)) {
 for(shape in if(n==10000L && k==2000L)c('balanced','head-first','head-late') else 'balanced') {
 x<-make(n,k,shape)
 for(block in seq_len(4)) {
  funs<-list(fallback=function()sapply(x,drop_units),current=function()drop_units(x),forced=function()forced(x))
  if(block %in% c(2,3)) funs<-rev(funs)
  for(stage in names(funs)) {
   stopifnot(identical(funs[[stage]](),sapply(x,drop_units)))
   invisible(gc());b<-bench::mark(funs[[stage]](),check=FALSE,min_time=.15,min_iterations=5,max_iterations=500,filter_gc=FALSE)
   j<-j+1L;rows[[j]]<-data.frame(n=n,k=k,shape=shape,block=block,stage=stage,ms=as.numeric(b$median)*1000,bytes=as.numeric(b$mem_alloc),gc=b$n_gc)
  }
 }
}
}
write.csv(do.call(rbind,rows),file.path(args[3],'drop-confirmation.csv'),row.names=FALSE)
