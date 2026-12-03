source('tools/benchmark/gc-intervention/boundary.R')
zero <- list(cpu=function()rep(0,5),gc=function()rep(0,5))
value <- structure(list(a=1),note='retain structure')
for(condition in c('none','full')) {
 events <- character()
 collect <- function(full) {stopifnot(identical(full,TRUE));events <<- c(events,'collection');NULL}
 job <- function() {events <<- c(events,'job');value}
 x <- gc_boundary(job,condition,collect=collect,clock=zero)
 stopifnot(identical(x$result,value),
   identical(events,if(condition=='full') c('collection','job') else 'job'),
   all(x$boundary_cpu==0),all(x$call_cpu==0))
}
called <- FALSE
error <- tryCatch(gc_boundary(function(){called <<- TRUE;value},'full',
  collect=function(full)stop('simulated collection failure'),clock=zero),error=identity)
stopifnot(inherits(error,'error'),!called)
cat('Boundary control flow, collection order, exact result and failure propagation pass with fake clocks/collector.\n')
