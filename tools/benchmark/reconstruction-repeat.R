# Targeted same-session repeat for the many-unit scaling anomaly.
# Rscript --vanilla tools/benchmark/reconstruction-repeat.R LIBRARY DEPS PREFIX
args <- commandArgs(TRUE)
if (length(args) != 3L) stop("usage: reconstruction-repeat.R LIBRARY DEPS PREFIX")
.libPaths(c(normalizePath(args[1], mustWork = TRUE), normalizePath(args[2], mustWork = TRUE), .libPaths()))
library(units)
source("tools/benchmark/reconstruction-setup.R")
r <- setup_reconstruction("r")$grouped
native <- setup_reconstruction("native")$grouped
set.seed(42)
powers <- expand.grid(rep(list(0:6), 4))[-1L, ][seq_len(2000L), ]
encode <- function(base) apply(powers, 1, function(p)
  paste(paste0(base[p != 0], "^", p[p != 0]), collapse = " "))
id <- sample(rep_len(1:2000, 10000))
values <- runif(10000, 1, 10)
x <- mixed_units(values, encode(c("m", "s", "kg", "L"))[id])
y <- mixed_units(values / 2, encode(c("cm", "min", "g", "mL"))[id])
rows <- list()
for (op in c("*", "+")) {
  rhs <- if (op == "*") 2 else y
  stopifnot(identical(r(x, rhs, op), native(x, rhs, op)))
  for (block in 1:4) {
    method <- c("r", "native", "native", "r")[block]
    f <- if (method == "r") r else native
    gc()
    b <- bench::mark(f(x, rhs, op), iterations = 10L, check = FALSE, filter_gc = FALSE)
    rows[[length(rows) + 1L]] <- data.frame(op = op, block = block, method = method,
      median_ms = as.numeric(b$median) * 1000, iterations = b$n_itr, gc = b$n_gc)
  }
}
dir.create(dirname(args[3]), recursive = TRUE, showWarnings = FALSE)
write.csv(do.call(rbind, rows), paste0(args[3], "-timings.csv"), row.names = FALSE)
writeLines(c("Same-session direct grouped functions, R/native/native/R, 10 iterations per block.",
  "GC forced before each block; GC during timing retained. Same operands for both methods.",
  paste("Runner MD5:", tools::md5sum("tools/benchmark/reconstruction-repeat.R")),
  capture.output(sessionInfo())), paste0(args[3], "-session.txt"))
print(do.call(rbind, rows), row.names = FALSE)
