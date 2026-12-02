# Additional complete discarded-preparation controls; same environment/arguments.
for (expr in parse('tools/benchmark/drop-dispatch/run.R')) {
  if (is.call(expr) && identical(expr[[1L]], as.name('<-')) && identical(expr[[2L]], as.name('rows'))) break
  eval(expr, envir=.GlobalEnv)
}
rows <- list()
for(n in c(8L,16L,64L,300L,10000L)) {
  x <- make(n,n,'balanced')
  fallback <- function() sapply(x,drop_units)
  discarded <- function() {p <- prep(unclass(x)); sapply(x,drop_units)}
  stopifnot(identical(fallback(),discarded()))
  for(block in 1:4) for(stage in if(block %in% c(2,3)) c('discarded','fallback') else c('fallback','discarded')) {
    invisible(gc())
    b <- bench::mark(get(stage)(),check=FALSE,min_time=.05,min_iterations=5,max_iterations=500,filter_gc=FALSE)
    rows[[length(rows)+1L]] <- data.frame(n=n,block=block,stage=stage,ms=as.numeric(b$median)*1000,bytes=as.numeric(b$mem_alloc),gc=b$n_gc)
  }
}
write.csv(do.call(rbind,rows),file.path(args[3],'discarded.csv'),row.names=FALSE)
print(aggregate(ms~n+stage,do.call(rbind,rows),median))
