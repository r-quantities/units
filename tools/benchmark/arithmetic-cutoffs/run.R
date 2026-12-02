# Read-only installed-method experiment: LIB DEPS OUTPUT BLOCK1 BLOCK2.
args <- commandArgs(TRUE)
.libPaths(c(normalizePath(args[1]),normalizePath(args[2]),.libPaths()))
library(units)
stopifnot(normalizePath(dirname(find.package('units')))==normalizePath(args[1]))
ns <- asNamespace('units')
original <- getS3method('Ops','mixed_units')
helper <- get('.mixed_ops_grouped',ns)
# Remove only the reuse gate, retaining ordinary-method delegation and guards.
removed <- 0L
rewrite <- function(z) {
  if(identical(z,quote(if(2 * length(groups) > n) return(NULL)))) {
    removed <<- removed+1L
    return(NULL)
  }
  if(is.call(z)) for(i in seq_along(z)) z[i] <- list(rewrite(z[[i]]))
  z
}
body(helper) <- rewrite(body(helper));stopifnot(removed==1L)
forced <- original
environment(forced) <- list2env(list(.mixed_ops_grouped=helper),parent=ns)
# Public-method clones preserve the exact legacy branch and its dispatch costs.
elementwise <- original
body(elementwise)[[3]][[2]] <- FALSE
# Only bypass empty/scalar inputs before entering the grouping helper.
early <- original
condition <- body(early)[[3]][[2]]
body(early)[[3]][[2]] <- substitute(COND && max(length(e1),length(e2)) >= 2L,list(COND=condition))
stopifnot(identical(body(original)[[3]][[1]],as.name('if')))
methods <- list(current=original,elementwise=elementwise,forced=forced,early=early)
as_u <- get('.as.units',ns)
as_mixed <- get('.as.mixed_units',ns)
labels <- paste0('qcut',letters[(0:63)%/%26+1],letters[(0:63)%%26+1])
for(i in seq_along(labels)) install_unit(labels[i],paste(format(1+i/100,digits=12),'m'))
metadata <- lapply(labels,function(s) units(set_units(1,s,mode='standard')))
metre <- units(as_units('m'))
make <- function(n,k,converted=FALSE) {
 id <- if(n) rep_len(seq_len(k),n) else integer()
 as_mixed(lapply(id,function(j) as_u(1.25,if(converted) metre else metadata[[j]])))
}
ops <- c('scale','scale_left','add_matching','add_conversion','multiply','divide','equal_conversion')
rows <- list()
middle <- length(args)>=6L && args[6]=='middle'
for(n in if(middle) c(8L,16L,32L,64L) else c(0L,1L,2L,8L,16L,32L,64L)) for(k in if(middle) n%/%2L else unique(c(min(1L,n),n))) {
 x <- make(n,k); y <- make(n,k); converted <- make(n,k,TRUE)
 for(op in ops) {
  job <- switch(op,scale=function() x*2,scale_left=function() 2*x,
   add_matching=function() x+y,add_conversion=function() x+converted,
   multiply=function() x*y,divide=function() x/y,equal_conversion=function() x==converted)
  registerS3method('Ops','mixed_units',elementwise,envir=ns)
  expected <- job()
  stages <- if(n<2) c('current','elementwise','early') else c('current','elementwise','forced')
  for(stage in stages) {
   registerS3method('Ops','mixed_units',methods[[stage]],envir=ns)
   stopifnot(identical(job(),expected))
  }
  for(block in seq.int(as.integer(args[4]),as.integer(args[5]))) for(stage in if(block %in% c(2L,3L)) rev(stages) else stages) {
   registerS3method('Ops','mixed_units',methods[[stage]],envir=ns)
   invisible(gc())
   b <- bench::mark(job(),check=FALSE,min_time=.025,min_iterations=8,max_iterations=300,filter_gc=FALSE)
   rows[[length(rows)+1L]] <- data.frame(n=n,k=k,operation=op,block=block,stage=stage,
    ms=as.numeric(b$median)*1000,bytes=as.numeric(b$mem_alloc),gc=b$n_gc)
  }
 }
 cat(sprintf('Completed N=%d K=%d\n',n,k))
}
registerS3method('Ops','mixed_units',original,envir=ns)
write.csv(do.call(rbind,rows),file.path(args[3],paste0('runs-',if(middle) 'middle-' else '',args[4],'.csv')),row.names=FALSE)
capture.output(sessionInfo(),file=file.path(args[3],paste0('session-',if(middle) 'middle-' else '',args[4],'.txt')))
