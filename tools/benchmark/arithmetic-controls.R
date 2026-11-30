# Small fresh-session control for whole-operation gains and low-reuse overhead.
# Rscript --vanilla tools/benchmark/arithmetic-controls.R LIBRARY DEPS PREFIX
args <- commandArgs(TRUE)
if (length(args) != 3L) stop("usage: arithmetic-controls.R LIBRARY DEPS PREFIX")
.libPaths(c(normalizePath(args[1], mustWork = TRUE), normalizePath(args[2], mustWork = TRUE), .libPaths()))
library(units)
stopifnot(identical(normalizePath(dirname(find.package("units"))), normalizePath(args[1])))
stopifnot(requireNamespace("bench", quietly = TRUE))
dir.create(dirname(args[3]), recursive = TRUE, showWarnings = FALSE)
set.seed(20261130)
rows <- checks <- list()
for (scenario in c("small-8", "large-8", "large-2000")) {
  n <- if (scenario == "small-8") 10L else 10000L
  k <- if (scenario == "large-2000") 2000L else 8L
  labels <- c("m", "s", "kg", "L", paste0("m^", 2:5))
  targets <- c("cm", "min", "g", "mL", paste0("cm^", 2:5))
  if (k == 2000L) {
    powers <- expand.grid(rep(list(0:6), 4))[-1L, ][seq_len(k), ]
    encode <- function(base) apply(powers, 1, function(p)
      paste(paste0(base[p != 0], "^", p[p != 0]), collapse = " "))
    labels <- encode(c("m", "s", "kg", "L"))
    targets <- encode(c("cm", "min", "g", "mL"))
  }
  id <- sample(rep_len(seq_len(k), n))
  value <- runif(n, 1, 10)
  x <- mixed_units(value, labels[id])
  y <- mixed_units(value / 2, targets[id])
  z <- mixed_units(value, sample(labels[id]))
  take <- sample.int(n, n %/% 2L)
  jobs <- list(scale = function() x * 2, add = function() x + y,
    multiply_pairs = function() x * z, equal = function() x == y,
    slice = function() x[take])
  for (name in names(jobs)) {
    message(scenario, " / ", name)
    f <- jobs[[name]]
    result <- f()
    checks[[paste(scenario, name, sep = "/")]] <- if (inherits(result, "mixed_units"))
      list(value = as.numeric(result), units = units(result), names = names(result), class = class(result)) else result
    b <- bench::mark(f(), min_time = 0.2, min_iterations = 5L,
                     max_iterations = 2000L, check = FALSE, filter_gc = FALSE)
    rows[[length(rows) + 1L]] <- data.frame(scenario = scenario, n = n, units = k,
      workload = name, median_ms = as.numeric(b$median) * 1000,
      allocated_bytes = as.numeric(b$mem_alloc), iterations = b$n_itr, gc = b$n_gc)
  }
}
write.csv(do.call(rbind, rows), paste0(args[3], "-timings.csv"), row.names = FALSE)
saveRDS(checks, paste0(args[3], "-checks.rds"))
writeLines(c(paste("Completed:", format(Sys.time(), tz = "UTC", usetz = TRUE)),
  paste("Library:", find.package("units")),
  paste("Runner MD5:", tools::md5sum("tools/benchmark/arithmetic-controls.R")),
  capture.output(sessionInfo())), paste0(args[3], "-session.txt"))
