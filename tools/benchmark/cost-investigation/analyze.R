# Rscript --vanilla analyze.R OUTPUT
out<-commandArgs(TRUE)[1]
t<-do.call(rbind,lapply(list.files(out,'^timings-[12]\\.csv$',full.names=TRUE),read.csv))
keys<-c('case','n','k','distribution','ordering','pair','special','operation','stage','groups','max_frequency','singletons')
# Preserve metadata fallbacks (NA group counts) in the aggregate.
t$groups[is.na(t$groups)]<--1
agg<-aggregate(t[c('ms','bytes','gc')],t[keys],median)
write.csv(agg,'tools/benchmark/cost-investigation/components.csv',row.names=FALSE)
w<-reshape(agg[c('case','n','k','distribution','ordering','pair','special','operation','groups','stage','ms')],idvar=c('case','n','k','distribution','ordering','pair','special','operation','groups'),timevar='stage',direction='wide')
w$gain<-w$ms.fallback/w$ms.complete
w$current_overhead_percent<-100*(w$ms.current/w$ms.fallback-1)
w$preparation_share<-w$ms.prepare/w$ms.complete
write.csv(w,'tools/benchmark/cost-investigation/operations.csv',row.names=FALSE)
# Per-operation, per-size empirical break-even interpolation from balanced random
# fixtures only. Held-out frequency/order fixtures are NOT used to train it.
train<-subset(w,distribution=='balanced' & ordering=='shuffle' & pair=='same' & special=='plain')
estimate<-function(op,n,g,stage) {
 a<-train[train$operation==op & train$n==n,];col<-paste0('ms.',stage)
 if(!nrow(a)) return(NA_real_)
 a<-a[is.finite(a[[col]]) & a$groups>0,]
 if(!nrow(a)) return(rep(NA_real_,length(g)))
 if(length(unique(a$groups))==1L) return(ifelse(g==a$groups[1],mean(a[[col]]),NA_real_))
 approx(a$groups,a[[col]],xout=g,rule=1,ties=mean)$y
}
# Favorably calibrated full-classification gate: predicts remaining work from
# balanced controls, with this fixture's measured fallback supplied as an aid.
w$predicted_execution<-mapply(function(o,n,g)estimate(o,n,g,'execution'),w$operation,w$n,w$groups)
w$predicted_partition<-mapply(function(o,n,g)estimate(o,n,g,'partition'),w$operation,w$n,w$groups)
w$choose_group<-w$predicted_execution+w$predicted_partition<w$ms.fallback
w$classification_gate_ms<-ifelse(w$choose_group,w$ms.complete,w$ms.discarded)+w$ms.histogram
# Drop already exposes exact K in the native dictionary and gates before split.
# Do not invent a histogram or discarded partition cost for its ideal baseline.
is_drop<-w$operation=='drop'
w$classification_gate_ms[is_drop]<-ifelse(w$choose_group[is_drop],w$ms.complete[is_drop],w$ms.prepare[is_drop]+w$ms.fallback[is_drop])
w$gate_to_current<-w$classification_gate_ms/w$ms.current
write.csv(w,'tools/benchmark/cost-investigation/full-classification.csv',row.names=FALSE)
# Out-of-sample validation of group-count-only component predictions.
held<-subset(w,special=='plain' & !(distribution=='balanced' & ordering=='shuffle' & pair=='same'))
held$predicted_execution<-mapply(function(o,n,g)estimate(o,n,g,'execution'),held$operation,held$n,held$groups)
held$execution_error_percent<-100*(held$predicted_execution/held$ms.execution-1)
write.csv(held,'tools/benchmark/cost-investigation/held-out.csv',row.names=FALSE)
p<-read.csv(file.path(out,'probes.csv'));cost<-read.csv(file.path(out,'probe-costs.csv'))
policyrows<-list();i<-0L
for(row in seq_len(nrow(w))) {
 a<-w[row,];if(a$special!='plain' || a$operation=='convert' || (!is.finite(a$ms.complete) || !is.finite(a$classification_gate_ms))) next
 joint<-a$operation %in% c('add','compare','multiply','divide')
 z<-p[p$case==a$case & p$joint==joint,];if(!nrow(z)) next
 # Cost grid measures k=8 and k=n; interpolate by actual marginal distinct count.
 lookup<-unique(z[c('m','method')])
 lookup$probe_ms<-mapply(function(m,method) {
  cc<-cost[cost$n==a$n & cost$m==m & cost$method==method & cost$joint==joint,]
  if(!nrow(cc)) return(NA_real_)
  if(nrow(cc)==1) cc$ms else approx(cc$k,cc$ms,xout=a$k,rule=2)$y
 },lookup$m,lookup$method)
 z$probe_ms<-lookup$probe_ms[match(paste(z$m,z$method),paste(lookup$m,lookup$method))]
 # n=1/10/100 were not measured in the probe cost grid; report no policy claim.
 z<-z[is.finite(z$probe_ms),];if(!nrow(z)) next
 for(policy in c('diversity98','balanced','collision','singleton','observed-lower-bound','collision-free')) {
  predicted_g<-switch(policy,diversity98=z$distinct,balanced=z$balanced_estimate,
    collision=z$collision_estimate,singleton=z$singleton_estimate,`observed-lower-bound`=z$distinct,`collision-free`=z$distinct)
  predicted_complete<-estimate(a$operation,a$n,predicted_g,'complete')
  reject<-if(policy=='diversity98') z$distinct>.98*z$m & z$m<a$n else if(policy=='collision-free') z$distinct==z$m & z$m<a$n else predicted_complete>=a$ms.fallback
  reject[is.na(reject)]<-FALSE # Unknown cost prediction: abstain, fully classify.
  # Full eligibility validation remains mandatory after a probe. These are
  # replay estimates from separately measured complete operations, not timings
  # of an implemented sampler/dispatcher. Full-size probes get no reuse credit.
  elapsed<-z$probe_ms+ifelse(reject,a$ms.fallback,a$classification_gate_ms)
  oracle<-min(a$ms.fallback,a$classification_gate_ms)
  dat<-data.frame(case=a$case,n=a$n,k=a$k,operation=a$operation,distribution=a$distribution,ordering=a$ordering,pair=a$pair,method=z$method,m=z$m,policy=policy,
   missed_gain=reject & a$choose_group & a$ms.complete<a$ms.fallback,unnecessary_preparation=!reject & (!a$choose_group || a$ms.complete>=a$ms.fallback),
   regret_ms=elapsed-oracle,elapsed_ms=elapsed,relative_to_fallback=elapsed/a$ms.fallback,
   relative_to_current=elapsed/a$ms.current,relative_to_full_classification=elapsed/a$classification_gate_ms,estimation_error=predicted_g-a$groups)
  i<-i+1L;policyrows[[i]]<-aggregate(dat[c('missed_gain','unnecessary_preparation','regret_ms','elapsed_ms','relative_to_fallback','relative_to_current','relative_to_full_classification','estimation_error')],dat[c('case','n','k','operation','distribution','ordering','pair','method','m','policy')],mean)
 }
}
pol<-do.call(rbind,policyrows)
write.csv(pol,file.path(out,'probe-policies.csv'),row.names=FALSE)
write.csv(aggregate(pol[c('missed_gain','unnecessary_preparation','regret_ms','relative_to_fallback','relative_to_current','relative_to_full_classification')],pol[c('operation','method','m','policy')],mean),'tools/benchmark/cost-investigation/probe-summary.csv',row.names=FALSE)
# Sampling-estimator accuracy needs no machine timing model.
p$balanced_ratio<-p$balanced_estimate/p$true_groups;p$collision_ratio<-p$collision_estimate/p$true_groups;p$singleton_ratio<-p$singleton_estimate/p$true_groups
est<-aggregate(p[c('distinct','true_groups','balanced_ratio','collision_ratio','singleton_ratio')],p[c('case','n','m','joint','method')],mean)
write.csv(est,file.path(out,'probe-estimates.csv'),row.names=FALSE)
write.csv(subset(est,m %in% c(32,128,256) & !joint & grepl('head|trap|5000-balanced-shuffle',case)), 'tools/benchmark/cost-investigation/probe-estimates.csv',row.names=FALSE)


adaptive<-list();j<-0L
for(row in seq_len(nrow(w))) {
 a<-w[row,];if(a$special!='plain' || a$operation=='convert' || (!is.finite(a$ms.complete) || !is.finite(a$classification_gate_ms))) next
 joint<-a$operation %in% c('add','compare','multiply','divide')
 tr<-train[train$operation==a$operation & train$n==a$n,]
 if(!nrow(tr) || max(tr$groups)<a$n) next
 grid<-seq(1,a$n,length.out=min(a$n,200))
 predicted<-vapply(grid,function(g) estimate(a$operation,a$n,g,'complete'),0.0)
 if(all(is.na(predicted))) next
 good<-grid[predicted<a$ms.fallback];cutoff<-if(length(good)) max(good) else 0
 localp<-p[p$case==a$case & p$joint==joint,]
 for(method in c('prefix','spaced','random','stratified')) for(seed in if(method %in% c('prefix','spaced')) 1L else 1:40) {
  elapsed<-0;reject<-FALSE;decided<-FALSE;last_m<-0
  for(m in unique(pmin(a$n,c(32L,128L,512L)))) {
   z<-localp[localp$method==method & localp$m==m & localp$seed==if(m==a$n)1L else seed,]
   cc<-cost[cost$n==a$n & cost$m==m & cost$method==method & cost$joint==joint,]
   if(!nrow(z) || !nrow(cc)) next
   probe_ms<-if(nrow(cc)==1) cc$ms else approx(cc$k,cc$ms,xout=a$k,rule=2)$y
   elapsed<-elapsed+probe_ms;last_m<-m
   lower<-z$distinct;upper<-z$distinct+a$n-m
   if(lower>cutoff) {reject<-TRUE;decided<-TRUE;break}
   if(upper<cutoff) {decided<-TRUE;break}
  }
  if(!last_m) next
  elapsed<-elapsed+if(reject)a$ms.fallback else a$classification_gate_ms
  j<-j+1L;adaptive[[j]]<-data.frame(case=a$case,n=a$n,k=a$k,operation=a$operation,method=method,seed=seed,last_m=last_m,decided=decided,reject=reject,
   missed_gain=reject & a$choose_group & a$ms.complete<a$ms.fallback,unnecessary_preparation=!reject & (!a$choose_group || a$ms.complete>=a$ms.fallback),
   elapsed_ms=elapsed,relative_to_current=elapsed/a$ms.current,relative_to_full_classification=elapsed/a$classification_gate_ms,regret_ms=elapsed-min(a$classification_gate_ms,a$ms.fallback))
 }
}
ad<-do.call(rbind,adaptive)
write.csv(ad,file.path(out,'adaptive-trials.csv'),row.names=FALSE)
write.csv(aggregate(ad[c('last_m','decided','reject','missed_gain','unnecessary_preparation','elapsed_ms','relative_to_current','relative_to_full_classification','regret_ms')],ad[c('case','n','k','operation','method')],mean),'tools/benchmark/cost-investigation/adaptive.csv',row.names=FALSE)

# Publish compact, directly measured supporting tables alongside the report.
study<-'tools/benchmark/cost-investigation'
for(name in c('drop-confirmation','arithmetic-confirmation','fallback-controls','complexity','quantities-registry'))
 file.copy(file.path(out,paste0(name,'.csv')),file.path(study,paste0(name,'.csv')),overwrite=TRUE)
qfiles<-list.files(out,'^quantities-(fallback|current)-[12]\\.csv$',full.names=TRUE)
stopifnot(length(qfiles)==4L)
write.csv(do.call(rbind,lapply(qfiles,read.csv)),file.path(study,'quantities-context.csv'),row.names=FALSE)
ctfiles<-list.files(out,'^constructor-[12]\\.csv$',full.names=TRUE)
stopifnot(length(ctfiles)==2L)
ct<-do.call(rbind,lapply(ctfiles,read.csv))
cs<-lapply(split(ct,paste(ct$n,ct$k,ct$stage)),function(a)data.frame(n=a$n[1],k=a$k[1],stage=a$stage[1],median_ms=median(a$ms),minimum_ms=min(a$ms),maximum_ms=max(a$ms),sessions=nrow(a)))
write.csv(do.call(rbind,cs),file.path(study,'constructor.csv'),row.names=FALSE)
writeLines(sub('[[:space:]]+$','',readLines(file.path(out,'session-2.txt'))),file.path(study,'session.txt'))
