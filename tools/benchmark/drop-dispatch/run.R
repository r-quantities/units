# Read-only N/K dispatch experiment. Usage: Rscript run.R LIB DEPS OUTPUT
args <- commandArgs(TRUE)
.libPaths(c(normalizePath(args[1]), normalizePath(args[2]), .libPaths()))
library(units)
ns <- asNamespace('units')
prep <- get('mixed_prepare', ns)
as_u <- get('.as.units', ns)
make <- function(n, k, shape) {
  # Structural labels suffice: ordinary drop_units does not parse the symbols.
  metadata <- lapply(seq_len(k), function(i)
    structure(list(numerator=paste0('qdrop', i), denominator=character()), class='symbolic_units'))
  set.seed(20261202)
  id <- if (shape == 'balanced') sample(rep_len(seq_len(k), n)) else
    rev(c(rep.int(1L, n-k+1L), if (k > 1L) seq.int(2L,k) else integer()))
  structure(lapply(id, function(j) as_u(1.25, metadata[[j]])), class=c('mixed_units','list'))
}
execute <- function(x, p) {
  # Same result guards and ordinary-method delegation as production.
  tryCatch(withCallingHandlers({
    groups <- split(seq_along(x), p$id)
    out <- numeric(length(x))
    for (i in groups) {
      z <- drop_units(as_u(p$values[i], p$units[[p$id[i[1L]]]]))
      if (typeof(z) != 'double' || length(z) != length(i) || length(attributes(z))) return(NULL)
      out[i] <- z
    }
    names(out) <- names(x)
    out
  }, warning=function(w) stop('fallback'), message=function(m) stop('fallback')), error=function(e) NULL)
}
fixtures <- do.call(rbind, lapply(c(8L, 16L, 64L, 300L, 10000L), function(n)
  data.frame(n=n, k=unique(c(1L, min(8L,n), as.integer(n/2), n)), shape='balanced')))
fixtures <- rbind(fixtures, data.frame(n=10000L,k=c(8L,2000L,5000L),shape='dominant-last'))
rows <- list()
for (f in seq_len(nrow(fixtures))) {
  n <- fixtures$n[f]; k <- fixtures$k[f]; shape <- fixtures$shape[f]
  x <- make(n,k,shape); p <- prep(unclass(x))
  expected <- sapply(x,drop_units)
  stopifnot(length(p$units)==k, identical(execute(x,p), expected), identical(drop_units(x),expected))
  funs <- list(preparation=function() prep(unclass(x)),
    grouped_remaining=function() execute(x,p), fallback=function() sapply(x,drop_units),
    grouped_complete=function() execute(x,prep(unclass(x))), current=function() drop_units(x))
  for (block in 1:4) {
    order <- if (block %in% c(2,3)) rev(names(funs)) else names(funs)
    for (stage in order) {
      invisible(gc())
      b <- bench::mark(funs[[stage]](),check=FALSE,min_time=.05,min_iterations=5,max_iterations=500,filter_gc=FALSE)
      rows[[length(rows)+1L]] <- data.frame(n=n,k=k,shape=shape,block=block,stage=stage,
        ms=as.numeric(b$median)*1000,bytes=as.numeric(b$mem_alloc),gc=b$n_gc)
    }
  }
  cat(sprintf('Completed %d/%d: N=%d K=%d %s\n',f,nrow(fixtures),n,k,shape))
}
z <- do.call(rbind,rows)
write.csv(z,file.path(args[3],'runs.csv'),row.names=FALSE)
a <- aggregate(ms~n+k+shape+stage,z,median)
wide <- reshape(a,idvar=c('n','k','shape'),timevar='stage',direction='wide')
wide <- wide[order(wide$n,wide$k,wide$shape),]
write.csv(wide,file.path(args[3],'summary.csv'),row.names=FALSE)
capture.output(sessionInfo(),file=file.path(args[3],'session.txt'))
