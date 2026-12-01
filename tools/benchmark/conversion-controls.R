# Rscript --vanilla tools/benchmark/conversion-controls.R LIBRARY DEPS PREFIX [SCENARIO]
args <- commandArgs(TRUE)
stopifnot(length(args) %in% 3:4)
.libPaths(c(normalizePath(args[1]), normalizePath(args[2]), .libPaths()))
library(units)
stopifnot(normalizePath(dirname(find.package("units"))) == normalizePath(args[1]))
dir.create(dirname(args[3]), recursive = TRUE, showWarnings = FALSE)
set.seed(20261130)
rows <- checks <- list()
scenarios <- if (length(args) == 4L) args[4] else
  c("scalar", "small-8", "large-8", "large-2000", "quantities")
for (scenario in scenarios) {
  n <- switch(scenario, scalar = 1L, `small-8` = 10L, quantities = 100L, 10000L)
  k <- switch(scenario, scalar = 1L, `large-2000` = 2000L, quantities = 2L, 8L)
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
  x <- mixed_units(runif(n, 1, 10), labels[id])
  target <- targets[id]
  if (scenario == "quantities") {
    stopifnot(requireNamespace("quantities", quietly = TRUE))
    x <- errors::set_errors(x, .1)
  }
  f <- function() set_units(x, target)
  checks[[scenario]] <- f()
  message(scenario)
  b <- bench::mark(f(), min_time = .15, min_iterations = 3L,
    max_iterations = 2000L, check = FALSE, filter_gc = FALSE)
  rows[[scenario]] <- data.frame(scenario = scenario, n = n, source_units = k,
    pairs = length(unique(paste(labels[id], target, sep = "|"))),
    median_ms = as.numeric(b$median) * 1000, allocated_bytes = as.numeric(b$mem_alloc),
    iterations = b$n_itr, gc = b$n_gc)
}
write.csv(do.call(rbind, rows), paste0(args[3], "-timings.csv"), row.names = FALSE)
saveRDS(checks, paste0(args[3], "-checks.rds"))
writeLines(c(paste("UTC:", format(Sys.time(), tz = "UTC", usetz = TRUE)),
  paste("Library:", find.package("units")), capture.output(sessionInfo())),
  paste0(args[3], "-session.txt"))
