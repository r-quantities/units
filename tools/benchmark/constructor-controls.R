# Rscript --vanilla tools/benchmark/constructor-controls.R LIBRARY DEPS PREFIX
args <- commandArgs(TRUE)
stopifnot(length(args)==3L)
.libPaths(c(normalizePath(args[1]),normalizePath(args[2]),.libPaths()))
library(units)
stopifnot(normalizePath(dirname(find.package("units")))==normalizePath(args[1]))
dir.create(dirname(args[3]),recursive=TRUE,showWarnings=FALSE)
set.seed(20261201)
rows <- checks <- list()
for(s in c("scalar","small","large","named","numeric-one","numeric-eight","stacked-8","many-blocks","quantities")) {
 n <- switch(s,scalar=1L,small=10L,quantities=100L,10000L)
 k <- switch(s,`stacked-8`=8L,`numeric-eight`=8L,`many-blocks`=2000L,1L)
 if(s %in% c("numeric-one","numeric-eight")) {
  values <- runif(n)
  labels <- rep_len(c("m","s","kg","L",paste0("m^",2:5))[seq_len(k)],n)
  f <- function() mixed_units(values,labels)
 } else if(k==1L) {
  x <- set_units(runif(n),m)
  if(s=="named") names(x)<-paste0("row",seq_len(n))
  if(s=="quantities") {stopifnot(requireNamespace("quantities",quietly=TRUE));x<-errors::set_errors(x,.1)}
  f <- function() mixed_units(x)
 } else {
  labels <- c("m","s","kg","L",paste0("m^",2:5))
  if(k==2000L) {
   powers <- expand.grid(rep(list(0:6),4))[-1L,][seq_len(k),]
   labels <- apply(powers,1,function(p) paste(paste0(c("m","s","kg","L")[p!=0],"^",p[p!=0]),collapse=" "))
  }
  blocks <- lapply(labels,function(u) set_units(runif(n%/%k),u,mode="standard"))
  if(s=="stacked-8") f <- function() do.call(c,c(blocks,list(allow_mixed=TRUE))) else
    f <- function() lapply(blocks,mixed_units)
 }
 checks[[s]]<-f()
 message(s)
 b<-bench::mark(f(),min_time=.3,min_iterations=3L,max_iterations=2000L,check=FALSE,filter_gc=FALSE)
 rows[[s]]<-data.frame(scenario=s,n=n,unit_types=k,median_ms=as.numeric(b$median)*1000,
  allocated_bytes=as.numeric(b$mem_alloc),iterations=b$n_itr,gc=b$n_gc)
}
write.csv(do.call(rbind,rows),paste0(args[3],"-timings.csv"),row.names=FALSE)
saveRDS(checks,paste0(args[3],"-checks.rds"))
writeLines(c(paste("UTC:",format(Sys.time(),tz="UTC",usetz=TRUE)),paste("Library:",find.package("units")),
 capture.output(sessionInfo())),paste0(args[3],"-session.txt"))
