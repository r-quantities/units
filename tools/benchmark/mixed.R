# Rscript --vanilla tools/benchmark/mixed.R LIBRARY PREFIX DEPS SOURCE_COMMIT [--check-only]
args <- commandArgs(TRUE)
check_only <- "--check-only" %in% args
args <- setdiff(args, "--check-only")
if (length(args) != 4L)
  stop("usage: mixed.R LIBRARY PREFIX DEPS SOURCE_COMMIT [--check-only]")
.libPaths(c(normalizePath(args[1], mustWork = TRUE),
            normalizePath(args[3], mustWork = TRUE), .libPaths()))
library(units)
stopifnot(identical(normalizePath(dirname(find.package("units"))), normalizePath(args[1])))
for (p in c("bench", "lobstr", "quantities", "errors"))
  if (!requireNamespace(p, quietly = TRUE)) stop("missing required dependency: ", p)
dir.create(dirname(args[2]), recursive = TRUE, showWarnings = FALSE)
set.seed(20261130)
started <- Sys.time()

# This diagnostic view retains values, types, units, errors and other attributes.
# Environment identities are checked separately in mixed-compatibility.R.
snapshot <- function(x) {
  at <- attributes(x)
  if (inherits(x, "errors")) at$id <- NULL
  type <- typeof(x)
  attributes(x) <- NULL
  list(type = type, value = if (is.list(x)) lapply(x, snapshot) else x,
       attributes = lapply(at, snapshot))
}

scenarios <- data.frame(
  scenario = c("empty", "scalar", "small-2", "small-8", "medium-2", "medium-8",
               "large-1", "large-2", "large-8", "large-2000", "quantities-2"),
  n = c(0L, 1L, 10L, 10L, 100L, 100L, 10000L, 10000L, 10000L, 10000L, 100L),
  k = c(0L, 1L, 2L, 8L, 2L, 8L, 1L, 2L, 8L, 2000L, 2L),
  quantities = c(rep(FALSE, 10), TRUE))

labels_for <- function(k) {
  if (k <= 8L) return(list(
    from = c("m", "s", "kg", "L", paste0("m^", 2:5))[seq_len(k)],
    to = c("cm", "min", "g", "mL", paste0("cm^", 2:5))[seq_len(k)]))
  # 7^4 distinct symbolic products, bounded exponents instead of enormous m^2000.
  powers <- expand.grid(rep(list(0:6), 4))[-1L, ][seq_len(k), ]
  encode <- function(base) apply(powers, 1, function(p)
    paste(paste0(base[p != 0], "^", p[p != 0]), collapse = " "))
  list(from = encode(c("m", "s", "kg", "L")),
       to = encode(c("cm", "min", "g", "mL")))
}
key <- function(x) vapply(units(x), units:::ud_char, "")
rows <- sizes <- checks <- list()
for (s in seq_len(nrow(scenarios))) {
  cfg <- scenarios[s, ]
  n <- cfg$n
  labels <- labels_for(cfg$k)
  id <- if (n) sample(rep_len(seq_len(cfg$k), n)) else integer()
  value <- runif(n, 1, 10)
  from <- labels$from[id]
  target <- labels$to[id]
  x <- mixed_units(value, from)
  y <- mixed_units(value / 2, target)
  z <- mixed_units(value, sample(from))
  if (cfg$quantities) {
    x <- errors::set_errors(x, 0.1)
    y <- errors::set_errors(y, 0.2)
    z <- errors::set_errors(z, 0.3)
  }
  actual_k <- length(unique(key(x)))
  stopifnot(actual_k == cfg$k)
  paired_k <- length(unique(paste(key(x), key(y), sep = "|")))
  shuffled_k <- length(unique(paste(key(x), key(z), sep = "|")))
  take <- if (n) sample.int(n, max(1L, n %/% 2L)) else integer()
  index <- if (n) rep_len(seq_len(n), 100L) else integer()
  replacement <- set_units(1, K)
  replacement_mixed <- mixed_units(replacement)
  homogeneous <- mixed_units(value, rep_len(c("m", "cm"), n))
  if (cfg$quantities) homogeneous <- errors::set_errors(homogeneous, 0.1)
  twice <- c(x, x)
  missing_index <- if (n) seq.int(1L, n, 100L) else integer()
  known_missing <- mixed_units(replace(value, missing_index, NA_real_), from)
  unknown_missing <- x[replace(seq_len(n), missing_index, NA_integer_)]
  jobs <- list()
  add <- function(name, run, reference = NULL, operations = 1L, groups = NA_integer_) {
    jobs[[name]] <<- list(run = run, reference = reference, operations = operations, groups = groups)
  }
  arithmetic <- function(name, left, right, op, groups) {
    force(left); force(right); force(op)
    add(name, function() do.call(op, list(left, right)), function() {
      out <- mapply(function(a, b) do.call(op, list(a, b)), left, right,
                    SIMPLIFY = op %in% c("==", "!="))
      if (is.list(out)) units:::.as.mixed_units(out) else out
    }, groups = groups)
  }
  arithmetic("scale", x, 2, "*", actual_k)
  arithmetic("scale_left", 2, x, "*", actual_k)
  arithmetic("divide", x, 2, "/", actual_k)
  arithmetic("divide_left", 2, x, "/", actual_k)
  arithmetic("add", x, y, "+", paired_k)
  arithmetic("subtract", x, y, "-", paired_k)
  arithmetic("multiply_matched", x, y, "*", paired_k)
  arithmetic("multiply_pairs", x, z, "*", shuffled_k)
  arithmetic("divide_pairs", x, z, "/", shuffled_k)
  arithmetic("equal", x, y, "==", paired_k)
  arithmetic("not_equal", x, y, "!=", paired_k)
  add("construct", function() mixed_units(value, from), function()
    units:::.as.mixed_units(mapply(set_units, value, from, mode = "standard", SIMPLIFY = FALSE)))
  add("slice", function() x[take])
  add("concatenate", function() c(x, z))
  add("repetition", function() rep(x, 2))
  add("drop_units", function() drop_units(x))
  add("duplicated", function() duplicated(twice))
  add("unique", function() unique(twice))
  # Empty conversion/as_units currently error; cover those in compatibility, not timings.
  if (n) {
    add("convert", function() set_units(x, target),
        if (!cfg$quantities) function() units:::.as.mixed_units(lapply(seq_len(n),
          function(i) set_units(x[[i]], target[i], mode = "standard"))) else NULL,
        groups = paired_k)
    add("as_units", function() as_units(homogeneous))
    add("scalar_slice", function() x[1])
    add("scalar_extract", function() x[[1]])
    add("replace", function() {out <- x; out[seq_len(min(n, 100L))] <- replacement_mixed; out})
    add("scalar_replace", function() {out <- x; out[[1]] <- replacement; out})
    add("loop_slice", function() {out <- vector("list", length(index)); for (j in seq_along(index)) out[[j]] <- x[index[j]]; out}, operations = length(index))
    add("loop_extract", function() {out <- vector("list", length(index)); for (j in seq_along(index)) out[[j]] <- x[[index[j]]]; out}, operations = length(index))
    add("loop_replace", function() {out <- x; for (j in index) out[[j]] <- replacement; out}, operations = length(index))
    if (!cfg$quantities) {
      arithmetic("known_missing_scale", known_missing, 2, "*", actual_k)
      arithmetic("unknown_missing_scale", unknown_missing, 2, "*", actual_k)
    }
  }
  sizes[[cfg$scenario]] <- data.frame(scenario = cfg$scenario, n = n, units = actual_k,
    retained_bytes = as.numeric(do.call(lobstr::obj_size, c(list(x), unname(attributes(x))))))
  for (name in names(jobs)) {
    job <- jobs[[name]]
    message(cfg$scenario, " / ", name)
    result <- job$run()
    decoded <- snapshot(result)
    if (!is.null(job$reference) && !identical(decoded, snapshot(job$reference())))
      stop("element-wise reference mismatch: ", cfg$scenario, " / ", name)
    checks[[paste(cfg$scenario, name, sep = "/")]] <- decoded
    if (check_only) next
    b <- bench::mark(job$run(), min_time = 0.2, min_iterations = 5L,
                     max_iterations = 2000L, check = FALSE, filter_gc = FALSE)
    rows[[length(rows) + 1L]] <- data.frame(scenario = cfg$scenario,
      n = n, units = actual_k, matched_pairs = paired_k, shuffled_pairs = shuffled_k,
      quantities = cfg$quantities, workload = name, groups = job$groups,
      operations = job$operations, iterations = b$n_itr,
      median_ms = as.numeric(b$median) * 1000,
      median_us_per_operation = as.numeric(b$median) * 1e6 / job$operations,
      allocated_bytes = as.numeric(b$mem_alloc), gc = b$n_gc)
    # Checkpoint completed timings so an interrupted run remains inspectable.
    write.csv(do.call(rbind, rows), paste0(args[2], "-timings.csv"), row.names = FALSE)
  }
}
write.csv(do.call(rbind, sizes), paste0(args[2], "-sizes.csv"), row.names = FALSE)
saveRDS(checks, paste0(args[2], "-checks.rds"))
metadata <- c(paste("Source commit (supplied):", args[4]),
  paste("Started:", format(started, tz = "UTC", usetz = TRUE)),
  paste("Completed:", format(Sys.time(), tz = "UTC", usetz = TRUE)),
  paste("Library:", find.package("units")), paste("Dependency library:", normalizePath(args[3])),
  "Seed: 20261130; min_time=0.2s; min_iterations=5; max_iterations=2000; filter_gc=FALSE",
  "Each loop workload performs 100 operations; fixtures and references are outside timing.",
  paste("Runner MD5:", tools::md5sum("tools/benchmark/mixed.R")),
  paste("Lockfile MD5:", tools::md5sum("tools/benchmark/environment/renv.lock")),
  paste(names(Sys.info()[c("sysname", "release", "machine")]),
        Sys.info()[c("sysname", "release", "machine")], sep = ": "),
  capture.output(sessionInfo()))
writeLines(metadata, paste0(args[2], "-session.txt"))
cat(length(checks), "workload results checked;", length(rows), "timings recorded.\n")
