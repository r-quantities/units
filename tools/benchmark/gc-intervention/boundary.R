# The explicit collection is a diagnostic intervention, never production policy.
gc_boundary <- function(job, condition, collect=gc,
                        clock=list(cpu=proc.time, gc=gc.time)) {
  stopifnot(condition %in% c('none','full'))
  begin <- clock$cpu(); collection <- clock$gc()
  if(condition=='full') invisible(collect(full=TRUE))
  boundary_cpu <- clock$cpu()-begin; boundary_gc <- clock$gc()-collection
  begin <- clock$cpu(); collection <- clock$gc()
  result <- job()
  call_cpu <- clock$cpu()-begin; call_gc <- clock$gc()-collection
  list(result=result,condition=condition,boundary_cpu=boundary_cpu,
       boundary_gc=boundary_gc,call_cpu=call_cpu,call_gc=call_gc)
}
save_gc_boundary <- function(x, prefix) {
  row <- data.frame(condition=x$condition,
    boundary_user_s=x$boundary_cpu[1],boundary_system_s=x$boundary_cpu[2],
    boundary_elapsed_s=x$boundary_cpu[3],boundary_gc_elapsed_s=x$boundary_gc[3],
    first_call_user_s=x$call_cpu[1],first_call_system_s=x$call_cpu[2],
    first_call_elapsed_s=x$call_cpu[3],first_call_gc_elapsed_s=x$call_gc[3],
    combined_elapsed_s=x$boundary_cpu[3]+x$call_cpu[3])
  write.csv(row,paste0(prefix,'-boundary.csv'),row.names=FALSE)
}
validate_gc_boundary <- function(e) {
  expected <- e$job$reference()
  rows <- list()
  for(condition in c('none','full')) {
    events <- character()
    collect <- function(full) {
      stopifnot(identical(full,TRUE));events <<- c(events,'collection');invisible(NULL)
    }
    job <- function() {events <<- c(events,'job');e$job$run()}
    zero <- list(cpu=function()rep(0,5),gc=function()rep(0,5))
    x <- gc_boundary(job,condition,collect=collect,clock=zero)
    stopifnot(identical(x$result,expected),
      identical(events,if(condition=='full')c('collection','job') else 'job'),
      all(x$boundary_cpu==0),all(x$call_cpu==0))
    rows[[condition]] <- data.frame(condition=condition,exact_match=TRUE,
      stub_collections=sum(events=='collection'),job_calls=sum(events=='job'))
  }
  write.csv(do.call(rbind,rows),paste0(args[4],'-boundary-validation.csv'),row.names=FALSE)
}
