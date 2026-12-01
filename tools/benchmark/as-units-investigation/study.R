# Investigation only; no package methods are replaced.
# Rscript --vanilla tools/benchmark/as-units-investigation/study.R LIB DEPS PREFIX [whole|reverse|components]
args <- commandArgs(TRUE)
stopifnot(length(args)%in%3:4)
.libPaths(c(normalizePath(args[1]),normalizePath(args[2]),.libPaths()))
library(units)
stopifnot(normalizePath(dirname(find.package("units")))==normalizePath(args[1]))
dir.create(dirname(args[3]),recursive=TRUE,showWarnings=FALSE)
mode <- if(length(args)==4L) args[4] else "whole"
set.seed(20261201)
# An exploratory compression of plain, unnamed scalar arguments. Retains c.units
# and ordinary assignment, but changes their argument shape: NOT a production path.
prototype <- function(x) {
 if(!identical(class(x),c("mixed_units","list")) || !length(x) || !is.null(names(x)))
   return(as_units(x))
 p <- units:::mixed_prepare(unclass(x))
 if(is.null(p)) return(as_units(x))
 groups <- split(seq_along(x),p$id)
 blocks <- lapply(groups,function(i) units:::.as.units(p$values[i],p$units[[p$id[i[1L]]]]))
 names(blocks) <- NULL
 joined <- do.call(c,blocks)
 out <- set_units(joined,value=units(x[[1L]]),mode="standard")
 out[order(unlist(groups,use.names=FALSE))]
}
rows <- observations <- profiles <- list()
labels <- c("m","cm","km","mm","dm","um","nm","pm")
for(scenario in c("scalar","small","same","two","eight-shuffled","eight-blocks","many","distinct")) {
 n <- switch(scenario,scalar=1L,small=10L,distinct=2000L,10000L)
 k <- switch(scenario,scalar=1L,small=2L,same=1L,two=2L,many=2000L,distinct=2000L,8L)
 lab <- labels[seq_len(min(k,8L))]
 if(k==2000L) {
  powers <- expand.grid(a=0:12,b=0:12,c=0:12)[seq_len(k),]
  lab <- apply(powers,1,function(z) {
   exponents<-c(z,1-sum(z)); bases<-c("m","cm","mm","km")
   paste(paste0(bases[exponents!=0],"^",exponents[exponents!=0]),collapse=" ")
  })
 }
 id <- sample(rep_len(seq_len(k),n))
 if(scenario=="eight-blocks") id <- rep(seq_len(k),length.out=n)[order(rep(seq_len(k),length.out=n))]
 x <- mixed_units(runif(n,1,10),lab[id])
 # Compare exact structures before timing; the prototype is limited to these fixtures.
 expected <- as_units(x); actual <- prototype(x)
 stopifnot(identical(actual,expected))
 observations[[scenario]]<-list(actual=actual,expected=expected)
 jobs<-list(public=function() as_units(x),concat=function() do.call(c,x),
   final_assignment=function() set_units(expected,value=units(x[[1L]]),mode="standard"),
   grouped_prototype=function() prototype(x),prepare=function() units:::mixed_prepare(unclass(x)))
 if(mode=="components") {
  u <- units(x[[1L]])
  dup <- vapply(x,function(z) identical(units(z),u),TRUE)
  aligned <- unclass(x)
  if(any(!dup)) aligned[!dup] <- lapply(aligned[!dup],set_units,u,mode="standard")
  jobs<-list(classify=function() vapply(x,function(z) identical(units(z),u),TRUE),
    strip_concat=function() do.call(c,lapply(aligned,drop_units)))
  if(any(!dup)) jobs<-c(jobs,list(convertibility=function() units:::.units_are_convertible(x[!dup],u),
    convert=function() lapply(x[!dup],set_units,u,mode="standard")))
 }
 if(mode=="reverse") jobs <- rev(jobs)
 for(name in names(jobs)) {
  message(scenario," / ",name)
  f<-jobs[[name]]
  b<-bench::mark(f(),min_time=.15,min_iterations=3L,max_iterations=2000L,check=FALSE,filter_gc=FALSE)
  rows[[length(rows)+1L]]<-data.frame(scenario=scenario,n=n,unit_types=k,job=name,
    median_ms=as.numeric(b$median)*1000,allocated_bytes=as.numeric(b$mem_alloc),iterations=b$n_itr,gc=b$n_gc)
 }
 if(mode=="components" && scenario=="eight-shuffled") {
  prof<-paste0(args[3],"-Rprof.out")
  Rprof(prof,interval=.001)
  start<-proc.time()[3]
  while(proc.time()[3]-start<2) invisible(as_units(x))
  Rprof(NULL)
  profiles[[scenario]]<-summaryRprof(prof)
 }
}
write.csv(do.call(rbind,rows),paste0(args[3],"-timings.csv"),row.names=FALSE)
saveRDS(observations,paste0(args[3],"-observations.rds"))
if(length(profiles)) {
 write.csv(profiles[[1]]$by.self,paste0(args[3],"-profile-self.csv"))
 write.csv(profiles[[1]]$by.total,paste0(args[3],"-profile-total.csv"))
}
writeLines(c(paste("UTC:",format(Sys.time(),tz="UTC",usetz=TRUE)),
 paste("Library:",find.package("units")),capture.output(sessionInfo())),paste0(args[3],"-session.txt"))
