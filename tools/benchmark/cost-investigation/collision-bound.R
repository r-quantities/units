# Probability of a collision-free simple random sample, maximized over ALL
# frequency vectors of length <= k with fixed population size n. Balancing
# counts maximizes every elementary symmetric polynomial: smoothing (a,b)
# increases their product ab while preserving a+b. Splitting increases it too.
no_collision_bound <- function(n,k,m) {
 k<-as.integer(floor(k));m<-as.integer(m)
 if(k<1 || m>k) return(0)
 if(m<2 || k>=n) return(1)
 r<-n%/%k;b<-n-r*k;a<-k-b
 j<-seq.int(max(0,m-b),min(m,a))
 terms<-lchoose(a,j)+j*log(r)+lchoose(b,m-j)+(m-j)*log(r+1)-lchoose(n,m)
 top<-max(terms);min(1,exp(top)*sum(exp(terms-top)))
}
# Rscript --vanilla collision-bound.R OUTPUT
if(sys.nframe()==0) {
 out<-commandArgs(TRUE)[1]
 # Exhaustive small-population validation against every integer count partition.
 partitions<-function(n,k,minimum=1L) {
  if(k==1) return(if(n>=minimum) list(n) else list())
  ans<-list()
  for(first in seq.int(minimum,n%/%k)) if(first<=n%/%k)
   for(rest in partitions(n-first,k-1,first)) ans[[length(ans)+1L]]<-c(first,rest)
  ans
 }
 probability<-function(counts,m) {
  coefficients<-c(1,rep(0,m))
  for(count in counts) coefficients[2:(m+1)]<-coefficients[2:(m+1)]+count*coefficients[1:m]
  coefficients[m+1]/choose(sum(counts),m)
 }
 for(n in 2:14) for(k in 1:n) for(m in 1:n) {
  maximum<-max(vapply(partitions(n,k),probability,0.0,m=m))
  stopifnot(abs(maximum-no_collision_bound(n,k,m))<1e-10)
 }
 w<-read.csv('tools/benchmark/cost-investigation/full-classification.csv')
 p<-read.csv(file.path(out,'probes.csv'));cost<-read.csv(file.path(out,'probe-costs.csv'))
 rows<-list();j<-0L
 train<-subset(w,distribution=='balanced' & ordering=='shuffle' & pair=='same' & special=='plain')
 for(row in seq_len(nrow(w))) {
  a<-w[row,];if(a$special!='plain' || a$operation=='convert' || !is.finite(a$ms.complete)) next
  tr<-train[train$n==a$n & train$operation==a$operation,]
  if(!nrow(tr) || length(unique(tr$groups))<2L || max(tr$groups)<a$n || !is.finite(a$classification_gate_ms)) next
  grid<-seq_len(a$n);prediction<-approx(tr$groups,tr$ms.complete,xout=grid,rule=2,ties=mean)$y
  good<-grid[prediction<a$ms.fallback];critical<-if(length(good)) max(good) else 0
  joint<-a$operation %in% c('add','compare','multiply','divide')
  pp<-p[p$case==a$case & p$joint==joint & p$method=='random',]
  cc<-cost[cost$n==a$n & cost$method=='random' & cost$joint==joint,]
  if(!nrow(pp) || !nrow(cc)) next
  sizes<-sort(intersect(unique(cc$m),unique(pp$m)));sizes<-sizes[sizes<a$n]
  candidates<-sizes[vapply(sizes,function(m) no_collision_bound(a$n,critical,m),0.0)<=.001]
  goal<-if(length(candidates)) min(candidates) else NA_integer_
  cost_at<-function(m) {
   z<-cc[cc$m==m,];if(nrow(z)==1) z$ms else approx(z$k,z$ms,xout=a$k,rule=2)$y
  }
  # Provisional budget is explored, not an accepted numerical tolerance.
  budget_ok<-!is.na(goal) && cost_at(goal)<.15*a$ms.prepare
  for(seed in 1:40) {
   reject<-FALSE;spent<-0;early_duplicate<-FALSE
   if(budget_ok) {
    initial<-min(32L,goal);z<-pp[pp$m==initial & pp$seed==seed,]
    spent<-cost_at(initial)
    early_duplicate<-z$distinct<initial
    if(!early_duplicate) {
     if(goal!=initial) spent<-spent+cost_at(goal)
     z<-pp[pp$m==goal & pp$seed==seed,];reject<-z$distinct==goal
    }
   }
   elapsed<-spent+if(reject)a$ms.fallback else a$classification_gate_ms
   j<-j+1L;rows[[j]]<-data.frame(case=a$case,n=a$n,k=a$k,operation=a$operation,
    critical=critical,goal=goal,bound=if(is.na(goal))NA else no_collision_bound(a$n,critical,goal),budget_ok=budget_ok,
    seed=seed,early_duplicate=early_duplicate,reject=reject,
    cardinality_false_rejection=reject & a$groups<=critical,
    missed_gain=reject & a$choose_group & a$ms.complete<a$ms.fallback,
    elapsed_ms=elapsed,relative_to_full_classification=elapsed/a$classification_gate_ms,
    saving_ms=a$classification_gate_ms-elapsed)
  }
 }
 z<-do.call(rbind,rows);write.csv(z,file.path(out,'collision-bound-trials.csv'),row.names=FALSE)
 # Keep NA goal groups: replace only for aggregate's grouping behavior.
 z$goal[is.na(z$goal)]<--1;z$bound[is.na(z$bound)]<--1
 summary<-aggregate(z[c('early_duplicate','reject','cardinality_false_rejection','missed_gain','elapsed_ms','relative_to_full_classification','saving_ms')],z[c('case','n','k','operation','critical','goal','bound','budget_ok')],mean)
 write.csv(summary,'tools/benchmark/cost-investigation/collision-screen.csv',row.names=FALSE)
 sizes<-list();index<-0L
 for(n in c(300L,1000L,10000L)) for(fraction in c(.5,.75,.9,.99)) {
  k<-floor(n*fraction);lo<-1L;hi<-n
  while(lo<hi) {mid<-floor((lo+hi)/2);if(no_collision_bound(n,k,mid)<=.001) hi<-mid else lo<-mid+1L}
  index<-index+1L;sizes[[index]]<-data.frame(n=n,critical=k,risk=.001,min_sample=lo,sample_fraction=lo/n,bound=no_collision_bound(n,k,lo))
 }
 write.csv(do.call(rbind,sizes),'tools/benchmark/cost-investigation/collision-sizes.csv',row.names=FALSE)
 writeLines('Exhaustive balancing-bound checks passed for all integer count partitions through n=14.',file.path(out,'collision-bound-validation.txt'))
}
