# Original context-worker arguments followed by none|full; no component mode.
gc_worker_args <- commandArgs(TRUE)
stopifnot(length(gc_worker_args)==8L,gc_worker_args[6]=='current',
          gc_worker_args[7] %in% c('validate','measure'),
          gc_worker_args[8] %in% c('none','full'))
gc_condition <- gc_worker_args[8]
source('tools/benchmark/gc-intervention/boundary.R')
source_file <- 'tools/benchmark/multiplication-context/worker.R'
program <- as.list(parse(source_file))
program[[1]] <- substitute(args <- VALUES,list(VALUES=gc_worker_args[1:7]))
replaced <- c(boundary=0L,save=0L,validate=0L,metadata=0L)
rewrite <- function(z) {
  if(identical(z,quote(before_cpu <- proc.time()))) {
    replaced['boundary'] <<- replaced['boundary']+1L
    return(quote({
      context_intervention <- gc_boundary(e$job$run,gc_condition)
      before_cpu <- proc.time()
    }))
  }
  if(identical(z,quote(write.csv(record,paste0(args[4],'-target.csv'),row.names=FALSE)))) {
    replaced['save'] <<- replaced['save']+1L
    return(quote({
      stopifnot(identical(context_intervention$result,e$result))
      record$condition <- gc_condition
      write.csv(record,paste0(args[4],'-target.csv'),row.names=FALSE)
      save_gc_boundary(context_intervention,args[4])
    }))
  }
  if(identical(z,quote(write.csv(do.call(rbind,validation),paste0(args[4],'-validation.csv'),row.names=FALSE)))) {
    replaced['validate'] <<- replaced['validate']+1L
    return(quote({
      validate_gc_boundary(e)
      write.csv(do.call(rbind,validation),paste0(args[4],'-validation.csv'),row.names=FALSE)
    }))
  }
  if(is.character(z) && identical(z,'No explicit GC at target boundary.')) {
    replaced['metadata'] <<- replaced['metadata']+1L
    return('Explicit boundary GC condition recorded in separate boundary results.')
  }
  if(is.call(z)) for(i in seq_along(z)) z[i] <- list(rewrite(z[[i]]))
  z
}
program <- lapply(program,rewrite)
stopifnot(all(replaced==1L))
for(expr in program) eval(expr,globalenv())
