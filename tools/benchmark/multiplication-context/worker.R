# LIB DEPS INPUT PREFIX SOURCE_COMMIT VARIANT MODE
# VARIANT=current|fallback|prepare; MODE=validate|measure|components.
args <- commandArgs(TRUE); stopifnot(length(args) == 7L)
variant <- args[6]; mode <- args[7]
stopifnot(variant %in% c('current', 'fallback', 'prepare'),
          mode %in% c('validate', 'measure', 'components'))
if (mode != 'validate') {
  power <- system2('pmset', c('-g', 'batt'), stdout = TRUE, stderr = TRUE)
  if (!any(grepl("Now drawing from 'AC Power'", power, fixed = TRUE)))
    stop('Timing requires mains power. Use validate mode on battery.')
}
.libPaths(c(normalizePath(args[1]), normalizePath(args[2]), .libPaths()))
library(units)
stopifnot(normalizePath(dirname(find.package('units'))) == normalizePath(args[1]))
for (p in c('bench', 'lobstr', 'quantities', 'errors')) stopifnot(requireNamespace(p, quietly = TRUE))
source('tools/benchmark/multiplication-context/methods.R')
ns <- asNamespace('units')
original <- getS3method('Ops', 'mixed_units', envir = ns)
candidate <- exists('.mixed_ops_grouped', ns, inherits = FALSE)
version <- if (candidate) 'candidate' else 'main'
stopifnot(candidate || variant == 'current')
hashes <- read.csv(file.path(args[3], 'input-hashes.csv'))
stopifnot(identical(unname(tools::md5sum(hashes$file)), hashes$md5))
history <- read.csv(file.path(args[3], paste0(version, '-history.csv')))
history_keys <- paste(history$scenario, history$workload, sep = '/')
iterations <- setNames(history$iterations, history_keys)
dir.create(dirname(args[4]), recursive = TRUE, showWarnings = FALSE)
phases <- if (mode == 'components') new.env(parent = emptyenv()) else NULL
if (!is.null(phases)) {phases$call <- 0L; phases$rows <- list()}
# Allocate the same primary prototype set before every candidate history.
methods <- if (candidate) setNames(lapply(c('current', 'fallback', 'prepare'),
  function(v) make_context_method(ns, v)), c('current', 'fallback', 'prepare')) else list(current=original)
method <- if (mode == 'components') make_context_method(ns, variant, phases=phases) else methods[[variant]]
on.exit_restore <- function() registerS3method('Ops', 'mixed_units', original, envir = ns)
# Process-local registrations only; also restore after an error for validation.
run <- function() {
  on.exit(on.exit_restore())
  e <- new.env(parent = globalenv())
  e$history_iterations <- iterations
  e$context_reached <- FALSE
  e$context_target <- function() {
    stopifnot(e$actual_k == 2000L, e$shuffled_k == 9994L,
              identical(paste(vapply(e$rows, function(r) r$scenario, ''),
                              vapply(e$rows, function(r) r$workload, ''), sep = '/'),
                        if (mode == 'validate') character() else history_keys))
    e$context_reached <- TRUE
    if (mode == 'validate') {
      expected_raw <- e$job$reference()
      validation <- list()
      for (v in if (candidate) c('current', 'fallback', 'prepare') else 'current') {
        counts <- new.env(parent = emptyenv())
        counts$helper <- counts$preparation <- counts$partition <- 0L
        selected <- make_context_method(ns, v, counts = if (candidate) counts else NULL)
        registerS3method('Ops', 'mixed_units', selected, envir = ns)
        actual <- e$job$run()
        stopifnot(identical(actual, expected_raw))
        if (candidate) {
          expected_counts <- switch(v, current = c(1L, 2L, 1L), fallback = c(0L, 0L, 0L), prepare = c(1L, 2L, 0L))
          stopifnot(identical(c(counts$helper, counts$preparation, counts$partition), expected_counts))
        }
        validation[[v]] <- data.frame(version = version, variant = v, exact_match = TRUE,
          helper_calls = counts$helper, preparations = counts$preparation, partitions = counts$partition)
      }
      # Exercise instrumented seams with zero clocks: correctness, no timing.
      stub <- new.env(parent=emptyenv()); stub$call <- 0L; stub$rows <- list()
      zero_clock <- list(cpu=function() rep(0,5), gc=function() rep(0,5))
      instrumented <- make_context_method(ns, 'current', phases=stub, clock=zero_clock)
      registerS3method('Ops','mixed_units',instrumented,envir=ns)
      actual <- e$job$run()
      stopifnot(identical(actual,expected_raw))
      stages <- vapply(stub$rows,function(r)r$stage,'')
      stopifnot(identical(stages,if(candidate) c('preparation','preparation','partition','fallback') else 'fallback'),
                all(vapply(stub$rows,function(r)r$elapsed_s==0 && r$gc_elapsed_s==0,TRUE)))
      validation[['instrumented-zero-clock']] <- data.frame(version=version,variant='instrumented-zero-clock',exact_match=TRUE,
        helper_calls=NA_integer_,preparations=sum(stages=='preparation'),partitions=sum(stages=='partition'))
      stopifnot(identical(e$snapshot(actual), readRDS(file.path(args[3], 'expected-target.rds'))))
      write.csv(do.call(rbind, validation), paste0(args[4], '-validation.csv'), row.names = FALSE)
    } else {
      registerS3method('Ops', 'mixed_units', method, envir = ns)
      # Original target prechecks and retained outputs, then unchanged target mark.
      e$result <- e$job$run(); e$decoded <- e$snapshot(e$result)
      stopifnot(identical(e$decoded, e$snapshot(e$job$reference())))
      e$checks[['large-2000/multiply_pairs']] <- e$decoded
      before_cpu <- proc.time(); before_gc <- gc.time()
      eval(quote(b <- bench::mark(job$run(), min_time=.2, min_iterations=5L,
           max_iterations=2000L, check=FALSE, filter_gc=FALSE)), e)
      cpu <- proc.time() - before_cpu; collection <- gc.time() - before_gc
      b <- e$b
      stopifnot(identical(e$decoded, readRDS(file.path(args[3], 'expected-target.rds'))))
      record <- data.frame(version=version, variant=variant, mode=mode,
        median_ms=as.numeric(b$median)*1000, allocated_bytes=as.numeric(b$mem_alloc),
        iterations=b$n_itr, gc=b$n_gc, block_user_s=cpu[1], block_system_s=cpu[2],
        block_elapsed_s=cpu[3], block_gc_user_s=collection[1],
        block_gc_system_s=collection[2], block_gc_elapsed_s=collection[3])
      write.csv(record, paste0(args[4], '-target.csv'), row.names=FALSE)
      per_iteration <- as.data.frame(b$gc[[1]])
      per_iteration$elapsed_ms <- as.numeric(b$time[[1]])*1000
      write.csv(per_iteration, paste0(args[4], '-iterations.csv'), row.names=FALSE)
      if (!is.null(phases)) write.csv(do.call(rbind, phases$rows), paste0(args[4], '-phases.csv'), row.names=FALSE)
    }
    stop(structure(list(message='Target complete', call=NULL), class=c('context_complete','error','condition')))
  }
  ast <- as.list(parse('tools/benchmark/mixed.R'))
  # Reuse the complete original runner, replacing only CLI setup and loop seams.
  ast[[1]] <- quote(args <- context_args)
  e$context_args <- c(args[1], paste0(args[4], '-history'), args[2], args[5],
                     if (mode == 'validate') '--check-only')
  outer <- which(vapply(ast, function(z) is.call(z) && identical(z[[1]], as.name('for')) && identical(z[[2]], as.name('s')), TRUE))
  stopifnot(length(outer) == 1L)
  body <- as.list(ast[[outer]][[4]])
  jobs <- which(vapply(body, function(z) is.call(z) && identical(z[[1]], as.name('for')) && identical(z[[2]], as.name('name')), TRUE))
  stopifnot(length(jobs) == 1L)
  inner <- as.list(body[[jobs]][[4]])
  # Stop before the target's result/reference calls; context_target performs them.
  stopifnot(identical(inner[[2]], quote(job <- jobs[[name]])))
  inner <- append(inner, list(quote(if (cfg$scenario == 'large-2000' && name == 'multiply_pairs') context_target())), after=3L)
  mark <- which(vapply(inner, function(z) is.call(z) && identical(z[[1]], as.name('<-')) && identical(z[[2]], as.name('b')), TRUE))
  stopifnot(length(mark) == 1L)
  inner[[mark]][[3]]$iterations <- quote(history_iterations[[paste(cfg$scenario, name, sep='/')]])
  inner <- append(inner, list(quote(stopifnot(b$n_itr == history_iterations[[paste(cfg$scenario, name, sep='/')]]))), after=mark)
  body[[jobs]][[4]] <- as.call(inner)
  ast[[outer]][[4]] <- as.call(body)
  invisible(gc.time(TRUE))
  tryCatch(for (expr in ast) eval(expr, e), context_complete=function(c) NULL)
  stopifnot(e$context_reached)
  writeLines(c(paste('Mode:',mode), paste('Variant:',variant), paste('Source:',args[5]),
    paste('Original runner MD5:',tools::md5sum('tools/benchmark/mixed.R')),
    paste('History cases:',nrow(history)), 'No explicit GC at target boundary.',
    capture.output(sessionInfo())),paste0(args[4],'-session.txt'))
}
run()
