# Rscript --vanilla tools/benchmark/drop-controls.R LIBRARY DEPS PREFIX [SCENARIO]
args <- commandArgs(TRUE)
stopifnot(length(args) %in% 3:4)
.libPaths(c(normalizePath(args[1]), normalizePath(args[2]), .libPaths()))
library(units)
stopifnot(normalizePath(dirname(find.package("units"))) == normalizePath(args[1]))
dir.create(dirname(args[3]), recursive = TRUE, showWarnings = FALSE)
set.seed(20261201)
rows <- checks <- list()
scenarios <- if (length(args) == 4L) args[4] else
  c("scalar", "small", "boundary", "medium", "few", "many", "distinct", "near-distinct", "late-reuse", "quantities")
for (scenario in scenarios) {
  n <- switch(scenario, scalar=1L, small=10L, boundary=16L, medium=100L, distinct=2000L, `near-distinct`=2000L,
              quantities=100L, 10000L)
  k <- switch(scenario, scalar=1L, many=2000L, distinct=2000L, `near-distinct`=1999L, `late-reuse`=2000L, quantities=2L, 8L)
  labels <- c("m", "s", "kg", "L", paste0("m^", 2:5))
  if (k >= 1999L) {
    powers <- expand.grid(rep(list(0:6), 4))[-1L, ][seq_len(k), ]
    labels <- apply(powers, 1, function(p)
      paste(paste0(c("m", "s", "kg", "L")[p != 0], "^", p[p != 0]), collapse=" "))
  }
  id <- sample(rep_len(seq_len(k), n))
  if (scenario == "near-distinct") id <- c(1L,seq_len(k))
  if (scenario == "late-reuse") id <- c(seq_len(k),rep.int(1L,n-k))
  x <- mixed_units(runif(n, 1, 10), labels[id])
  if (scenario == "quantities") {
    stopifnot(requireNamespace("quantities", quietly=TRUE))
    x <- errors::set_errors(x, .1)
  }
  f <- function() drop_units(x)
  checks[[scenario]] <- f()
  message(scenario)
  b <- bench::mark(f(), min_time=.3, min_iterations=5L,
    max_iterations=2000L, check=FALSE, filter_gc=FALSE)
  rows[[scenario]] <- data.frame(scenario=scenario, n=n, units=k,
    median_ms=as.numeric(b$median)*1000, allocated_bytes=as.numeric(b$mem_alloc),
    iterations=b$n_itr, gc=b$n_gc)
}
write.csv(do.call(rbind,rows), paste0(args[3],"-timings.csv"),row.names=FALSE)
saveRDS(checks,paste0(args[3],"-checks.rds"))
writeLines(c(paste("UTC:",format(Sys.time(),tz="UTC",usetz=TRUE)),
  paste("Library:",find.package("units")), capture.output(sessionInfo())),
  paste0(args[3],"-session.txt"))
