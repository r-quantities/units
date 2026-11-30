# Distinct units only, versus IDs for every element in unit-discovery.R.
# Rscript --vanilla tools/benchmark/unit-discovery-dictionary.R LIBRARY DEPS PREFIX
args <- commandArgs(TRUE)
if (length(args) != 3L) stop("usage: unit-discovery-dictionary.R LIBRARY DEPS PREFIX")
.libPaths(c(normalizePath(args[1], mustWork = TRUE), normalizePath(args[2], mustWork = TRUE), .libPaths()))
library(units)
stopifnot(identical(normalizePath(dirname(find.package("units"))), normalizePath(args[1])))
Rcpp::sourceCpp("tools/benchmark/unit-discovery.cpp")
dir.create(dirname(args[3]), recursive = TRUE, showWarnings = FALSE)
attrs <- function(x) lapply(unclass(x), attr, which = "units", exact = TRUE)
set.seed(20261130)
rows <- list()
for (scenario in c("large-2", "large-8", "large-2000", "independent-8")) {
  k <- if (scenario == "large-2") 2L else if (scenario == "large-2000") 2000L else 8L
  labels <- c("m", "s", "kg", "L", paste0("m^", 2:5))[seq_len(min(k, 8L))]
  if (k == 2000L) {
    powers <- expand.grid(rep(list(0:6), 4))[-1L, ][seq_len(k), ]
    labels <- apply(powers, 1, function(p)
      paste(paste0(c("m", "s", "kg", "L")[p != 0], "^", p[p != 0]), collapse = " "))
  }
  x <- mixed_units(runif(10000L), sample(rep_len(labels, 10000L)))
  if (scenario == "independent-8") x <- units:::.as.mixed_units(lapply(unclass(x), function(a)
    units:::.as.units(as.numeric(a), unserialize(serialize(units(a), NULL)))))
  u <- attrs(x)
  expected <- unique(u)
  stopifnot(length(expected) == k)
  methods <- list(
    public_unique = function() unique(unclass(units(x))),
    direct_unique = function() unique(attrs(x)),
    unique_precomputed_units = function() unique(u),
    native_dictionary = function() {
      ids <- discover_native(unclass(x), TRUE)
      attrs(unclass(x)[which(!duplicated(ids))])
    })
  for (name in names(methods)) {
    run <- methods[[name]]
    stopifnot(identical(run(), expected))
    b <- bench::mark(run(), min_time = 0.15, min_iterations = 5L,
                     max_iterations = 1000L, check = FALSE, filter_gc = FALSE)
    rows[[length(rows) + 1L]] <- data.frame(scenario = scenario, n = 10000L, groups = k,
      method = name, median_ms = as.numeric(b$median) * 1000,
      allocated_bytes = as.numeric(b$mem_alloc), iterations = b$n_itr, gc = b$n_gc)
  }
}
write.csv(do.call(rbind, rows), paste0(args[3], "-timings.csv"), row.names = FALSE)
writeLines(c(paste("Completed:", format(Sys.time(), tz = "UTC", usetz = TRUE)),
  paste("Runner MD5:", tools::md5sum("tools/benchmark/unit-discovery-dictionary.R")),
  paste("C++ MD5:", tools::md5sum("tools/benchmark/unit-discovery.cpp")),
  capture.output(sessionInfo())), paste0(args[3], "-session.txt"))
cat(length(rows), "dictionary-only measurements completed.\n")
