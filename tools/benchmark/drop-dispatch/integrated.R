# Focused installed before/after control. Arguments: LIB DEPS OUTPUT ROLE BLOCK.
for (expr in parse('tools/benchmark/drop-dispatch/run.R')) {
  if (is.call(expr) && identical(expr[[1L]], as.name('<-')) && identical(expr[[2L]], as.name('rows'))) break
  eval(expr, envir=.GlobalEnv)
}
fixtures <- data.frame(n=c(300L,10000L,10000L,10000L),k=c(8L,2000L,5000L,10000L),shape=c('balanced','dominant-last','balanced','balanced'))
rows <- list()
for(f in seq_len(nrow(fixtures))) {
  x <- make(fixtures$n[f],fixtures$k[f],fixtures$shape[f])
  stopifnot(identical(drop_units(x),sapply(x,drop_units)))
  invisible(gc())
  b <- bench::mark(drop_units(x),check=FALSE,min_time=.1,min_iterations=5,max_iterations=500,filter_gc=FALSE)
  rows[[f]] <- cbind(fixtures[f,],data.frame(role=args[4],block=as.integer(args[5]),ms=as.numeric(b$median)*1000,bytes=as.numeric(b$mem_alloc),gc=b$n_gc))
}
write.csv(do.call(rbind,rows),file.path(args[3],paste0('integrated-',args[5],'.csv')),row.names=FALSE)
