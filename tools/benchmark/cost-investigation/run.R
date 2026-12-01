# Rscript --vanilla run.R LIB DEPS OUT REP
args <- commandArgs(TRUE)
.libPaths(c(normalizePath(args[1]), normalizePath(args[2]), .libPaths()))
library(units)
stopifnot(normalizePath(dirname(find.package('units'))) == normalizePath(args[1]))
ns <- asNamespace('units')
for (nm in c('mixed_prepare','mixed_reconstruct','.as.units','.as.mixed_units','ud_pairs',
             '.mixed_set_units_legacy','.mixed_units_key')) assign(nm,get(nm,ns))
dir.create(args[3],recursive=TRUE,showWarnings=FALSE)
replicate_id <- as.integer(args[4]); set.seed(20261201)
# Equal-length alphabetic unit names: cardinality is not confounded with powers.
alphabetic <- function(i) paste0(letters[(i%/%676)%%26+1],letters[(i%/%26)%%26+1],letters[i%%26+1])
kmax <- 10000L
labels <- paste0('qcost',vapply(0:(kmax-1L),alphabetic,''))
for (i in seq_len(kmax)) install_unit(labels[i],paste(format(1+i/20000,digits=12),'m'))
metadata <- lapply(labels,function(s) units(set_units(1,s,mode='standard')))
make_x <- function(id) .as.mixed_units(lapply(id,function(j) .as.units(1.25,metadata[[j]])))
fixtures <- list()
add_case <- function(n,k,distribution='balanced',ordering='shuffle',pair='same',special='plain') {
 counts <- rep.int(1L,k); remaining <- n-k
 if(distribution=='balanced') counts <- tabulate(rep_len(seq_len(k),n),nbins=k)
 if(distribution=='head') counts[1] <- counts[1]+remaining
 if(distribution=='zipf') {
  extra <- remaining/seq_len(k)/sum(1/seq_len(k)); counts <- counts+floor(extra)
  if(sum(counts)<n) counts[seq_len(n-sum(counts))] <- counts[seq_len(n-sum(counts))]+1L
 }
 ids <- rep(seq_len(k),counts)
 if(ordering=='shuffle') ids <- sample(ids)
 if(ordering=='periodic') ids <- unlist(lapply(seq_len(max(counts)),function(r) which(counts>=r)),use.names=FALSE)
 if(ordering=='late') ids <- rev(ids)
 other <- if(pair=='independent') sample(ids) else ids
 name <- paste(n,k,distribution,ordering,pair,special,sep='-')
 fixtures[[name]] <<- list(n=n,k=k,distribution=distribution,ordering=ordering,pair=pair,
                          special=special,id=ids,other=other)
}
for(n in c(1L,10L,30L,100L,300L,1000L,10000L)) {
 ks <- unique(pmin(n,c(1L,8L,ceiling(n/2),n)))
 for(k in ks) add_case(n,k)
}
for(n in c(300L,10000L)) for(k in unique(pmin(n,c(8L,ceiling(n/5),ceiling(.9*n)))))
 for(distribution in c('balanced','head','zipf')) for(ordering in c('blocks','late','periodic'))
  add_case(n,k,distribution,ordering)
for(n in c(300L,1000L,10000L)) {
 k <- ceiling(sqrt(n)); add_case(n,k,pair='same');add_case(n,k,pair='independent')
}
for(special in c('first-attribute','last-attribute','quantities','NULL')) add_case(300,8,special=special)
for(special in c('first-attribute','last-attribute')) add_case(10000,8,special=special)
add_case(100,8,special='quantities')
saveRDS(fixtures,file.path(args[3],'fixtures.rds'))
# Kernels deliberately bypass profitability gates, never ordinary unit policy.
prepare <- function(x,y,op) {
 a <- mixed_prepare(unclass(x)); if(is.null(a)) return(NULL)
 if(op %in% c('drop','convert','construct')) return(list(a=a))
 b <- if(op %in% c('scale','reverse')) list(values=2,id=0L,units=list()) else mixed_prepare(unclass(y))
 if(is.null(b)) return(NULL)
 b$values <- rep_len(b$values,length(x));b$id <- rep_len(b$id,length(x))
 list(a=a,b=b)
}
classify <- function(p,op) {
 id <- p$a$id
 if(op %in% c('add','compare','multiply','divide')) id <- as.double(id)+(max(id)+1)*p$b$id
 tabulate(match(id,unique(id)))
}
partition <- function(p,op) {
 if(op=='convert') return(ud_pairs(match(vapply(p$a$units,.mixed_units_key,''),unique(vapply(p$a$units,.mixed_units_key,'')))[p$a$id], 'm'))
 if(op %in% c('drop','construct')) return(split(seq_along(p$a$id),p$a$id))
 ud_pairs(p$a$id,p$b$id)
}
execute <- function(p,groups,op) {
 n <- length(p$a$values);out <- if(op=='drop') numeric(n) else if(op=='compare') logical(n) else vector('list',n)
 for(i in groups) {
  left <- .as.units(p$a$values[i],p$a$units[[p$a$id[i[1]]]])
  if(op=='drop') out[i] <- drop_units(left)
  else {
   if(op %in% c('convert','construct')) {
    z <- if(op=='convert') set_units(left,'m',mode='standard') else left
    z <- set_units(as.numeric(z),as.character(units(z)),mode='standard')
   } else {
    right <- p$b$values[i];uid <- p$b$id[i[1]]
    if(uid) right <- .as.units(right,p$b$units[[uid]])
    z <- switch(op,scale=left*right,reverse=right*left,add=left+right,
                compare=left==right,multiply=left*right,divide=left/right)
   }
   if(op=='compare') out[i] <- z else out[i] <- mixed_reconstruct(drop_units(z),units(z))
  }
 }
 if(op %in% c('drop','compare')) out else .as.mixed_units(out)
}
legacy <- function(x,y,op) {
 z <- switch(op,drop=sapply(x,drop_units),
  scale=mapply(function(x,y){x*y},x,2,SIMPLIFY=FALSE),
  reverse=mapply(function(x,y){x*y},2,x,SIMPLIFY=FALSE),
  add=mapply(function(x,y){x+y},x,y,SIMPLIFY=FALSE),
  compare=mapply(function(x,y){x==y},x,y,SIMPLIFY=TRUE),
  multiply=mapply(function(x,y){x*y},x,y,SIMPLIFY=FALSE),
  divide=mapply(function(x,y){x/y},x,y,SIMPLIFY=FALSE),
  convert=.mixed_set_units_legacy(x,'m'))
 if(is.list(z) && op!='drop') .as.mixed_units(z) else z
}
public <- function(x,y,op) switch(op,drop=drop_units(x),scale=x*2,reverse=2*x,
 add=x+y,compare=x==y,multiply=x*y,divide=x/y,convert=set_units(x,'m',mode='standard'))
rows <- list(); validation <- list();index<-0L
# Resume only fully written cases after an interrupted exploratory run.
done_cases<-character()
if(Sys.getenv('COST_RESUME')=='1') {
 path<-file.path(args[3],paste0('timings-',replicate_id,'.csv'))
 if(file.exists(path)) {previous_rows<-read.csv(path);rows<-split(previous_rows,seq_len(nrow(previous_rows)));index<-length(rows);done_cases<-unique(previous_rows$case)}
 path<-file.path(args[3],paste0('validation-',replicate_id,'.csv'))
 if(file.exists(path)) {vv<-read.csv(path);validation<-split(vv,seq_len(nrow(vv)))}
}
# Reuse the sharing-aware normalizer, without sourcing the executable runner.
ast<-parse('tools/benchmark/mixed-compatibility.R')
for(z in ast) if(is.call(z) && identical(z[[1]],as.name('<-')) &&
 as.character(z[[2]]) %in% c('comparison_record','condition_record')) eval(z)
capture<-function(fun) {
 warnings<-messages<-list();error<-NULL
 value<-tryCatch(withCallingHandlers(fun(),warning=function(w){warnings[[length(warnings)+1L]]<<-condition_record(w);invokeRestart('muffleWarning')},message=function(m){messages[[length(messages)+1L]]<<-condition_record(m);invokeRestart('muffleMessage')}),error=function(e){error<<-condition_record(e);NULL})
 list(value=value,warnings=warnings,messages=messages,error=error)
}

measure <- function(f) {
 invisible(gc());b<-bench::mark(f(),check=FALSE,min_time=.008,min_iterations=2L,max_iterations=6L,filter_gc=FALSE)
 c(ms=as.numeric(b$median)*1000,bytes=as.numeric(b$mem_alloc),iterations=b$n_itr,gc=b$n_gc)
}
names_cases <- names(fixtures);if(replicate_id%%2==0) names_cases<-rev(names_cases)
for(name in setdiff(names_cases,done_cases)) {
 f<-fixtures[[name]]; x<-make_x(f$id);y<-make_x(f$other)
 if(f$special=='first-attribute') attr(x[[1]],'tag') <- TRUE
 if(f$special=='last-attribute') attr(x[[length(x)]],'tag') <- TRUE
 if(f$special=='NULL') x[length(x)] <- list(NULL)
 if(f$special=='quantities') {library(quantities);x<-errors::set_errors(x,.1);y<-errors::set_errors(y,.1)}
 ops <- if(f$special=='plain') c('drop','scale','reverse','add','compare','multiply','convert') else c('drop','scale','convert')
 # Division has a different ordinary policy; cover representative cells explicitly.
 if(f$special=='plain' && f$n %in% c(30,300,1000) && f$ordering=='shuffle') ops<-c(ops,'divide')
 if(f$n>1000 && f$k>100) ops<-if(f$ordering=='shuffle') c('drop','scale','compare') else c('drop','scale')
 if(replicate_id%%2==0) ops<-rev(ops)
 for(op in ops) {
  # The legacy conversion's data-frame/rbind path becomes prohibitively large.
  if(op=='convert' && f$n>1000 && f$k>100) next
  p<-prepare(x,y,op);g<-if(!is.null(p)) partition(p,op) else NULL
  old<-capture(function()legacy(x,y,op));now<-capture(function()public(x,y,op))
  equal <- identical(comparison_record(old),comparison_record(now))
  forced_equal <- if(!is.null(p)) identical(comparison_record(old),comparison_record(capture(function()execute(p,g,op)))) else NA
  stopifnot(equal,is.na(forced_equal) || forced_equal)
  saveRDS(list(legacy=old,current=now),file.path(args[3],paste0('observations-',name,'-',op,'.rds')))
  validation[[length(validation)+1L]]<-data.frame(case=name,operation=op,public_equal=equal,forced_equal=forced_equal)
  funs<-list(prepare=function()prepare(x,y,op),fallback=function()legacy(x,y,op),current=function()public(x,y,op))
  if(!is.null(p)) funs<-c(funs,list(histogram=function()classify(p,op),partition=function()partition(p,op),
    execution=function()execute(p,g,op),complete=function(){pp<-prepare(x,y,op);execute(pp,partition(pp,op),op)},
    discarded=function(){pp<-prepare(x,y,op);partition(pp,op);legacy(x,y,op)}))
  else funs<-c(funs,list(discarded=function(){prepare(x,y,op);legacy(x,y,op)}))
  stages<-names(funs);if(replicate_id%%2==0) stages<-rev(stages)
  for(stage in stages) {
   if(f$special=='quantities') message('quantities: ',f$n,' ',op,' ',stage)
   t<-if(!is.null(old$error)) measure(function() capture(funs[[stage]])) else measure(funs[[stage]]);index<-index+1L
   rows[[index]]<-data.frame(case=name,n=f$n,k=f$k,distribution=f$distribution,ordering=f$ordering,
    pair=f$pair,special=f$special,operation=op,stage=stage,groups=if(is.null(g)) NA else length(g),
    max_frequency=max(tabulate(f$id))/f$n,singletons=sum(tabulate(f$id)==1),
    replicate=replicate_id,ms=t[1],bytes=t[2],iterations=t[3],gc=t[4],row.names=NULL)
  }
 }
 write.csv(do.call(rbind,rows),file.path(args[3],paste0('timings-',replicate_id,'.csv')),row.names=FALSE)
 write.csv(do.call(rbind,validation),file.path(args[3],paste0('validation-',replicate_id,'.csv')),row.names=FALSE)
 message(name)
}
writeLines(c(paste('Package:',find.package('units')),capture.output(sessionInfo())),file.path(args[3],paste0('session-',replicate_id,'.txt')))
# Constructor control: identical ordinary grouping/normalization, substitute only
# the final scalar assembly. This is not a new scalar-wise constructor policy.
old_constructor <- get('mixed_units.numeric',ns)
replace_assembly <- function(z) {
 if(is.call(z) && identical(z[[1]],as.name('mixed_reconstruct')))
   return(substitute(lapply(V,.as.units,value=U),list(V=z[[2]],U=z[[3]])))
 if(is.call(z) || is.expression(z) || is.pairlist(z)) for(i in seq_along(z)) z[i]<-list(replace_assembly(z[[i]]))
 z
}
body(old_constructor)<-replace_assembly(body(old_constructor))
constructor_rows<-list();j<-0L
for(n in c(10L,300L,10000L)) for(k in unique(pmin(n,c(8L,ceiling(n/5),n)))) {
 if(n==10000L && k==n) next
 id<-rep_len(seq_len(k),n);v<-rep(1.25,n);target<-labels[id]
 current<-function() mixed_units(v,target)
 previous<-function() old_constructor(v,target)
 stopifnot(identical(current(),previous()))
 groups<-split(seq_len(n),match(target,unique(target)))
 normalize_groups<-function() lapply(groups,function(i) set_units(v[i],target[i[1]],mode='standard'))
 normalized<-normalize_groups()
 assemble<-function(native) {
  out<-vector('list',n)
  for(j in seq_along(groups)) {
   z<-normalized[[j]]
   out[groups[[j]]]<-if(native) mixed_reconstruct(as.numeric(z),units(z)) else lapply(as.numeric(z),.as.units,value=units(z))
  }
  .as.mixed_units(out)
 }
 stopifnot(identical(assemble(TRUE),assemble(FALSE)),identical(current(),assemble(TRUE)))
 funs<-list(grouping=function() split(seq_len(n),match(target,unique(target))),
  ordinary_normalization=normalize_groups,assembly_native=function()assemble(TRUE),assembly_R=function()assemble(FALSE),current=current,previous=previous)
 if(replicate_id%%2==0) funs<-rev(funs)
 for(stage in names(funs)) {t<-measure(funs[[stage]]);j<-j+1L;constructor_rows[[j]]<-data.frame(n=n,k=k,stage=stage,replicate=replicate_id,ms=t[1],bytes=t[2],gc=t[4])}
}
write.csv(do.call(rbind,constructor_rows),file.path(args[3],paste0('constructor-',replicate_id,'.csv')),row.names=FALSE)
