args<-commandArgs(TRUE)
.libPaths(c(normalizePath(args[1]),normalizePath(args[2]),.libPaths()))
library(units);requireNamespace('quantities');ns<-asNamespace('units')
ast<-parse('/tmp/units-full-comparison-20261202/main-source/R/mixed.R')
expr<-Filter(function(z)is.call(z) && as.character(z[[1]])%in%c('=','<-') && is.symbol(z[[2]]) && as.character(z[[2]])=='mixed_units.numeric',as.list(ast))[[1]]
r_constructor<-eval(expr[[3]],envir=ns)
set.seed(20261130)
for(s in 1:10) {
 n<-c(0,1,10,10,100,100,10000,10000,10000,10000)[s]
 k<-c(0,1,2,8,2,8,1,2,8,2000)[s]
 id<-if(n)sample(rep_len(seq_len(k),n)) else integer();value<-runif(n)
 discard_shuffle<-sample(seq_len(n));if(n)discard_take<-sample.int(n,max(1L,n%/%2L))
}
powers<-expand.grid(rep(list(0:6),4))[-1L,][1:2000,]
labels<-apply(powers,1,function(p)paste(paste0(c('m','s','kg','L')[p!=0],'^',p[p!=0]),collapse=' '))
cpp_fixture<-mixed_units(value,labels[id]);r_fixture<-r_constructor(value,labels[id]);stopifnot(identical(cpp_fixture,r_fixture))
missing<-seq.int(1L,n,100L)
cpp_fixture<-cpp_fixture[replace(seq_len(n),missing,NA_integer_)]
r_fixture<-r_fixture[replace(seq_len(n),missing,NA_integer_)]
shared_fixture<-cpp_fixture;cls<-class(r_fixture[[2]])
for(i in which(!vapply(shared_fixture,is.null,TRUE))) attr(shared_fixture[[i]],'class')<-cls
stopifnot(identical(cpp_fixture,shared_fixture),identical(cpp_fixture,r_fixture))
addresses<-function(x)length(unique(vapply(x[!vapply(x,is.null,TRUE)],function(z)lobstr::obj_addr(attr(z,'class')),'')))
cat('Distinct class-vector addresses: R',addresses(r_fixture),'CPP',addresses(cpp_fixture),'CPP-shared',addresses(shared_fixture),'\n')
prep<-get('mixed_prepare',ns);stopifnot(is.null(prep(unclass(cpp_fixture))))
fallback<-function(x) units:::.as.mixed_units(mapply(function(x,y){x*y},x,2,SIMPLIFY=FALSE))
fixtures<-list(R=r_fixture,CPP=cpp_fixture,CPP_shared=shared_fixture)
rows<-list();j<-0L
for(block in 1:4) {
 order<-names(fixtures);if(block%in%c(2,3))order<-rev(order)
 for(name in order)for(method in if(block%in%c(2,3))c('fallback','public') else c('public','fallback')) {
  x<-fixtures[[name]];f<-if(method=='public')function()x*2 else function()fallback(x)
  invisible(gc());b<-bench::mark(f(),check=FALSE,min_time=.05,min_iterations=3,max_iterations=5,filter_gc=FALSE)
  j<-j+1L;rows[[j]]<-data.frame(block=block,fixture=name,method=method,ms=as.numeric(b$median)*1000,bytes=as.numeric(b$mem_alloc),gc=b$n_gc)
 }
}
write.csv(do.call(rbind,rows),'/tmp/units-null-diagnosis.csv',row.names=FALSE)
for(name in names(fixtures)) {
 x<-fixtures[[name]];Rprof(paste0('/tmp/units-null-',name,'.Rprof'),interval=.001);invisible(fallback(x));Rprof(NULL)
 summary<-summaryRprof(paste0('/tmp/units-null-',name,'.Rprof'))
 cat('\nPROFILE',name,'\n');print(head(summary$by.self,12))
}
