# No benchmarking: verify timing is rejected before library loading on battery.
e <- new.env(parent=baseenv())
e$commandArgs <- function(...) c('invalid-library','invalid-dependencies','invalid-input',
  'invalid-output','unused-source','current','measure')
e$system2 <- function(...) "Now drawing from 'Battery Power'"
rejected <- tryCatch({for(z in parse('tools/benchmark/multiplication-context/worker.R')) eval(z,e);NULL},error=identity)
stopifnot(inherits(rejected,'error'),grepl('Timing requires mains power',conditionMessage(rejected),fixed=TRUE))
cat('Battery guard rejects timing before loading libraries or replaying workloads.\n')
