# Rscript prepare.R FULL_COMPARISON_RAW INPUT_DIRECTORY
args <- commandArgs(TRUE); stopifnot(length(args) == 2L)
dir.create(args[2], recursive = TRUE, showWarnings = FALSE)
key <- 'large-2000/multiply_pairs'
for (version in c('main', 'candidate')) {
  timing <- read.csv(file.path(args[1], paste0(version, '-1-timings.csv')))
  keys <- paste(timing$scenario, timing$workload, sep = '/')
  target <- match(key, keys)
  stopifnot(!is.na(target), timing$groups[target] == 9994L)
  prefix <- timing[seq_len(target - 1L), ]
  stopifnot(all(prefix$iterations > 0L))
  write.csv(prefix, file.path(args[2], paste0(version, '-history.csv')), row.names = FALSE)
}
observations <- readRDS(file.path(args[1], 'main-1-checks.rds'))
saveRDS(observations[[key]], file.path(args[2], 'expected-target.rds'))
files <- c('tools/benchmark/mixed.R', 'tools/benchmark/environment/renv.lock')
write.csv(data.frame(file = files, md5 = unname(tools::md5sum(files))),
          file.path(args[2], 'input-hashes.csv'), row.names = FALSE)
cat('Prepared fixed histories and original main target result. No timings run.\n')
