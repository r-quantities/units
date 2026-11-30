# Rscript --vanilla tools/benchmark/reconstruction.R LIBRARY DEPS PREFIX
args <- commandArgs(TRUE)
if (length(args) != 3L) stop("usage: reconstruction.R LIBRARY DEPS PREFIX")
.libPaths(c(normalizePath(args[1], mustWork = TRUE), normalizePath(args[2], mustWork = TRUE), .libPaths()))
library(units)
stopifnot(identical(normalizePath(dirname(find.package("units"))), normalizePath(args[1])))
source("tools/benchmark/reconstruction-setup.R")
helpers <- setup_reconstruction("r")
native <- helpers$native
reference <- compiler::cmpfun(function(values, u) lapply(values, units:::.as.units, value = u))
dir.create(dirname(args[3]), recursive = TRUE, showWarnings = FALSE)
u <- units(set_units(1, m/s))
values <- list(double = c(1, NA_real_, NaN, Inf, -Inf), integer = c(1L, NA_integer_),
  logical = c(TRUE, FALSE, NA), complex = c(1+2i, NA_complex_),
  named = c(a = 1, b = NA_real_), empty = numeric(), named_empty = setNames(numeric(), character()))
for (v in values) {
  saved <- serialize(list(v, u), NULL)
  stopifnot(identical(native(v, u), reference(v, u)), identical(saved, serialize(list(v, u), NULL)))
}
decorated <- u
attr(decorated, "note") <- "preserve unit metadata"
stopifnot(identical(native(1:3, decorated), reference(1:3, decorated)),
          identical(native(1:3, NULL), reference(1:3, NULL)))
for (v in list(structure(1, errors = .1, class = "errors"), matrix(1:4, 2), "text"))
  stopifnot(inherits(try(native(v, u), silent = TRUE), "try-error"))
gc_check <- function() {
  gctorture(TRUE)
  on.exit(gctorture(FALSE))
  stopifnot(identical(native(c(1, NA, NaN), u), reference(c(1, NA, NaN), u)))
}
gc_check()
# Modifying one output scalar must not modify its siblings or the supplied unit.
out <- native(c(1, 2), u)
saved <- serialize(list(out[[2]], u), NULL)
units(out[[1]]) <- "cm/s"
stopifnot(identical(saved, serialize(list(out[[2]], u), NULL)))

set.seed(42)
rows <- list()
for (n in c(0L, 1L, 5L, 10L, 100L, 1250L, 10000L, 100000L)) {
  v <- runif(n)
  stopifnot(identical(native(v, u), reference(v, u)))
  message("n=", n)
  b <- bench::mark(r = reference(v, u), native = native(v, u),
    min_time = .2, min_iterations = 10L, max_iterations = 2000L,
    check = FALSE, filter_gc = FALSE)
  rows[[length(rows) + 1L]] <- data.frame(n = n, method = c("r", "native"),
    median_ms = as.numeric(b$median) * 1000, allocated_bytes = as.numeric(b$mem_alloc),
    iterations = b$n_itr, gc = b$n_gc)
}
write.csv(do.call(rbind, rows), paste0(args[3], "-timings.csv"), row.names = FALSE)
writeLines(c("Scalar reconstruction only; gctorture, types, names, metadata and aliasing checks passed.",
  paste("Implementation:", helpers$implementation),
  paste("Completed:", format(Sys.time(), tz = "UTC", usetz = TRUE)),
  paste("Prototype MD5:", tools::md5sum("tools/benchmark/reconstruction.cpp")),
  paste("Working-tree package helper source MD5:", tools::md5sum("src/mixed.cpp")),
  paste("Setup MD5:", tools::md5sum("tools/benchmark/reconstruction-setup.R")),
  paste("Runner MD5:", tools::md5sum("tools/benchmark/reconstruction.R")),
  capture.output(sessionInfo())), paste0(args[3], "-session.txt"))
cat("Reconstruction checks passed; 16 component measurements completed.\n")
