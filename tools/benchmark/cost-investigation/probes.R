# Rscript --vanilla probes.R LIB DEPS OUTPUT
args<-commandArgs(TRUE)
.libPaths(c(normalizePath(args[1]),normalizePath(args[2]),.libPaths()))
library(units);prep<-get('mixed_prepare',asNamespace('units'))
fixtures<-readRDS(file.path(args[3],'fixtures.rds'))
# Deliberately align the dominant unit with an evenly spaced probe while keeping
# the full counts fixed. These estimator-only controls have no operation timings.
for(sample_size in c(32L,128L,256L)) {
 f<-fixtures[['10000-9000-head-blocks-same-plain']]
 target<-as.integer(floor(seq(0,f$n-1,length.out=sample_size)))+1L
 for(at in target) if(f$id[at]!=1L) {
  source<-which(f$id==1L & !(seq_along(f$id) %in% target))[1]
  f$id[source]<-f$id[at];f$id[at]<-1L
 }
 f$other<-f$id;f$ordering<-paste0('spaced-trap-',sample_size)
 fixtures[[paste0('10000-9000-head-',f$ordering,'-same-plain')]]<-f
}

# Local RNG scope includes its own bookkeeping in measured random-probe costs.
# Restores both the existing stream and the absence of a user seed.
indices<-function(n,m,method,seed=19L) {
 if(m==n) return(seq_len(n))
 if(method=='prefix') return(seq_len(m))
 if(method=='spaced') return(as.integer(floor(seq(0,n-1,length.out=m)))+1L)
 exists_seed<-exists('.Random.seed',.GlobalEnv,inherits=FALSE)
 if(exists_seed) saved_seed<-get('.Random.seed',.GlobalEnv)
 saved_kind<-RNGkind()
 on.exit({do.call(RNGkind,as.list(saved_kind));if(exists_seed) assign('.Random.seed',saved_seed,.GlobalEnv) else if(exists('.Random.seed',.GlobalEnv,inherits=FALSE)) rm('.Random.seed',envir=.GlobalEnv)})
 RNGkind('Mersenne-Twister','Inversion','Rejection');set.seed(seed)
 if(method=='random') return(sort(sample.int(n,m)))
 lo<-floor((0:(m-1))*n/m)+1L;hi<-floor(seq_len(m)*n/m)
 lo+as.integer(floor(runif(m)*(hi-lo+1)))
}
set.seed(6721);before<-.Random.seed;kind<-RNGkind()
for(method in c('prefix','spaced','random','stratified')) indices(1000,32,method)
stopifnot(identical(before,.Random.seed),identical(kind,RNGkind()))
RNGkind("L'Ecuyer-CMRG");before<-.Random.seed;kind<-RNGkind();indices(1000,32,'stratified');stopifnot(identical(before,.Random.seed),identical(kind,RNGkind()));RNGkind('Mersenne-Twister','Inversion','Rejection')
rm('.Random.seed',envir=.GlobalEnv);indices(1000,32,'random');stopifnot(!exists('.Random.seed',.GlobalEnv,inherits=FALSE))
# Symbolic metadata only: no UD registration required to classify these scalars.
units_meta<-lapply(seq_len(10000),function(i) structure(list(numerator=paste0('probe',i),denominator=character()),class='symbolic_units'))
make_x<-function(id) structure(lapply(id,function(i) structure(1.25,units=units_meta[[i]],class='units')),class=c('mixed_units','list'))
rows<-list();j<-0L
for(name in names(fixtures)) {
 f<-fixtures[[name]];if(f$special!='plain') next
 pairid<-match(paste(f$id,f$other,sep=':'),unique(paste(f$id,f$other,sep=':')))
 for(joint in c(FALSE,TRUE)) {
  ids<-if(joint) pairid else f$id
  for(m in unique(pmin(f$n,c(8L,16L,32L,64L,128L,256L,512L,1024L))))
   for(method in c('prefix','spaced','random','stratified')) {
    trials<-if(method %in% c('prefix','spaced') || m==f$n) 1L else 40L
    for(seed in seq_len(trials)) {
     ix<-indices(f$n,m,method,seed);h<-tabulate(match(ids[ix],unique(ids[ix])))
     d<-length(h);f1<-sum(h==1);rho<-if(m>1) sum(h*(h-1))/(m*(m-1)) else 0
     # Balanced finite-population occupancy model, not a distribution-free estimator.
     seen<-function(k) {
      r<-floor(f$n/k);fraction<-f$n/k-r
      absent<-function(count) if(f$n-count<m) 0 else exp(lchoose(f$n-count,m)-lchoose(f$n,m))
      k*(1-(1-fraction)*absent(r)-fraction*absent(r+1))
     }
     estimate<-if(m==f$n) d else if(d==m) f$n else {
      lo<-d;hi<-f$n
      for(step in seq_len(24)) {mid<-(lo+hi)/2;if(seen(mid)<d) lo<-mid else hi<-mid};(lo+hi)/2
     }
     j<-j+1L;rows[[j]]<-data.frame(case=name,n=f$n,m=m,joint=joint,method=method,seed=seed,
       true_groups=length(unique(ids)),distinct=d,singletons=f1,max_sample=max(h)/m,
       balanced_estimate=estimate,collision_estimate=f$n/(1+(f$n-1)*rho),
       singleton_estimate=min(f$n,d+f1*(f$n-m)/m))
    }
   }
 }
}
write.csv(do.call(rbind,rows),file.path(args[3],'probes.csv'),row.names=FALSE)
rm(rows);invisible(gc())
# Actual subset + native preparation + joint classification, including index cost.
# These probe costs use short single-symbol metadata; compound-unit controls
# for complete operations are measured separately in complexity.R.
measure<-function(fun) {invisible(gc());b<-bench::mark(fun(),check=FALSE,min_time=.03,min_iterations=5,max_iterations=50,filter_gc=FALSE);c(ms=as.numeric(b$median)*1000,bytes=as.numeric(b$mem_alloc),gc=b$n_gc)}
timings<-list();j<-0L
for(n in c(30L,300L,1000L,10000L)) for(k in unique(pmin(n,c(8L,n)))) {
 id<-rep_len(seq_len(k),n);x<-make_x(id);set.seed(20261201);y<-make_x(sample(id))
 for(m in unique(pmin(n,c(8L,32L,128L,256L,512L,1024L)))) for(method in c('prefix','spaced','random','stratified')) for(joint in c(FALSE,TRUE)) {
  fun<-function() {
   ix<-indices(n,m,method);a<-prep(unclass(x)[ix]);ids<-a$id
   if(joint) {b<-prep(unclass(y)[ix]);ids<-as.double(ids)+(max(ids)+1)*b$id}
   tabulate(match(ids,unique(ids)))
  }
  t<-measure(fun);j<-j+1L;timings[[j]]<-data.frame(n=n,k=k,m=m,method=method,joint=joint,ms=t[1],bytes=t[2],gc=t[3])
 }
}
write.csv(do.call(rbind,timings),file.path(args[3],'probe-costs.csv'),row.names=FALSE)
writeLines(c('RNG preservation checks passed with and without a pre-existing seed.',capture.output(sessionInfo())),file.path(args[3],'probe-session.txt'))
