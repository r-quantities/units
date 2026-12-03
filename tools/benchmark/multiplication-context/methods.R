# Experimental method clones for one plain-input workload, never package code.
make_context_method <- function(ns, variant, counts = NULL, phases = NULL, clock = list(cpu=proc.time, gc=gc.time)) {
  original <- getS3method('Ops', 'mixed_units', envir = ns)
  body_parts <- as.list(body(original))
  grouped <- which(vapply(body_parts, function(z)
    is.call(z) && identical(z[[1]], as.name('if')) &&
      '.mixed_ops_grouped' %in% all.names(z), TRUE))
  if (variant == 'current' && is.null(counts) && is.null(phases)) return(original)
  if (!length(grouped)) {
    stopifnot(variant == 'current', is.null(counts)) # Unchanged main.
  } else {
    stopifnot(length(grouped) == 1L)
    if (variant == 'fallback') {
      body(original)[[grouped]][[2]] <- FALSE
    } else {
      helper <- get('.mixed_ops_grouped', ns)
      if (variant == 'prepare') {
        removed <- 0L
        rewrite <- function(z) {
          if (identical(z, quote(groups <- ud_pairs(a$id, b$id)))) {
            removed <<- removed + 1L
            return(quote(return(NULL)))
          }
          if (is.call(z)) for (i in seq_along(z)) z[i] <- list(rewrite(z[[i]]))
          z
        }
        body(helper) <- rewrite(body(helper))
        stopifnot(removed == 1L)
      } else stopifnot(variant == 'current')
      helper_env <- new.env(parent = ns)
      prep <- get('mixed_prepare', ns)
      pairs <- get('ud_pairs', ns)
      measure <- function(stage, fn) {
        if (is.null(phases)) return(fn())
        cpu <- clock$cpu(); gc <- clock$gc()
        value <- fn()
        elapsed <- clock$cpu() - cpu; collection <- clock$gc() - gc
        phases$rows[[length(phases$rows) + 1L]] <- data.frame(
          call = phases$call, stage = stage, user_s = elapsed[1],
          system_s = elapsed[2], elapsed_s = elapsed[3],
          gc_user_s = collection[1], gc_system_s = collection[2],
          gc_elapsed_s = collection[3])
        value
      }
      helper_env$mixed_prepare <- function(x) {
        if (!is.null(counts)) counts$preparation <- counts$preparation + 1L
        measure('preparation', function() prep(x))
      }
      helper_env$ud_pairs <- function(from, to) {
        if (!is.null(counts)) counts$partition <- counts$partition + 1L
        measure('partition', function() pairs(from, to))
      }
      environment(helper) <- helper_env
      method_env <- new.env(parent = environment(original))
      method_env$.mixed_ops_grouped <- function(...) {
        if (!is.null(counts)) counts$helper <- counts$helper + 1L
        helper(...)
      }
      environment(original) <- method_env
    }
  }
  if (!is.null(phases)) {
    # Wrap only the original switch expression, preserving the legacy operation.
    method_env <- new.env(parent = environment(original))
    method_env$.context_begin <- function() phases$call <- phases$call + 1L
    method_env$.context_fallback <- function(fn) {
      cpu <- clock$cpu(); gc <- clock$gc()
      value <- fn()
      elapsed <- clock$cpu() - cpu; collection <- clock$gc() - gc
      phases$rows[[length(phases$rows) + 1L]] <- data.frame(
        call = phases$call, stage = 'fallback', user_s = elapsed[1],
        system_s = elapsed[2], elapsed_s = elapsed[3],
        gc_user_s = collection[1], gc_system_s = collection[2],
        gc_elapsed_s = collection[3])
      value
    }
    parts <- as.list(body(original))
    ret <- which(vapply(parts, function(z) is.call(z) &&
      as.character(z[[1]]) %in% c('<-', '=') && identical(z[[2]], as.name('ret')), TRUE))
    stopifnot(length(ret) == 1L, identical(parts[[ret]][[3]][[1]], as.name('switch')))
    parts[[ret]][[3]] <- substitute(.context_fallback(function() EXPR), list(EXPR = parts[[ret]][[3]]))
    body(original) <- as.call(c(list(as.name('{'), quote(.context_begin())), parts[-1]))
    environment(original) <- method_env
  }
  original
}
