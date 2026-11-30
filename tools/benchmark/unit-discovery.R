# Rscript --vanilla tools/benchmark/unit-discovery.R LIBRARY DEPS PREFIX
args <- commandArgs(TRUE)
if (length(args) != 3L) stop("usage: unit-discovery.R LIBRARY DEPS PREFIX")
.libPaths(c(normalizePath(args[1], mustWork = TRUE), normalizePath(args[2], mustWork = TRUE), .libPaths()))
library(units)
stopifnot(identical(normalizePath(dirname(find.package("units"))), normalizePath(args[1])))
for (p in c("Rcpp", "bench", "quantities")) stopifnot(requireNamespace(p, quietly = TRUE))
Rcpp::sourceCpp("tools/benchmark/unit-discovery.cpp")
dir.create(dirname(args[3]), recursive = TRUE, showWarnings = FALSE)
started <- Sys.time()
set.seed(20261130)
attrs <- function(x) lapply(unclass(x), attr, which = "units", exact = TRUE)
normalize <- function(x) match(x, unique(x))
key <- function(u) if (is.null(u)) "NULL" else units:::ud_char(u)
pretty <- function(u) if (is.null(u)) "NULL" else as.character(u)
methods <- list(
  public_pretty = function(x) normalize(vapply(units(x), pretty, "")),
  public_ud_char = function(x) normalize(vapply(units(x), key, "")),
  direct_ud_char = function(x) normalize(vapply(attrs(x), key, "")),
  public_list_match = function(x) {u <- unclass(units(x)); normalize(u)},
  direct_list_match = function(x) normalize(attrs(x)),
  native_structural = function(x) discover_native(unclass(x), FALSE),
  native_cached = function(x) discover_native(unclass(x), TRUE))

# Small independent oracle: preserve exact unit object equality, including NULL.
oracle <- function(x) {
  dictionary <- list()
  vapply(attrs(x), function(u) {
    hit <- which(vapply(dictionary, identical, TRUE, y = u))
    if (length(hit)) return(as.integer(hit[1]))
    dictionary[length(dictionary) + 1L] <<- list(u)
    as.integer(length(dictionary))
  }, 0L)
}
su <- units:::.symbolic_units
as_mixed <- units:::.as.mixed_units
scalar <- units:::.as.units
edge <- as_mixed(lapply(list(su(character()), su("1"), su(c("m", "s")), su("m*s"),
  su(c("s", "m")), su("m", "s"), su("m*(s)-1"), su("NA"), su(NA_character_),
  su("cell"), su("cm"), su("m"), su("m", c("s", "kg")), su("m", c("kg", "s"))),
  function(u) scalar(1, u)))
edge <- as_mixed(c(unclass(edge), list(NULL), unclass(edge)[c(1, 3, 10)]))
independent <- as_mixed(lapply(rep(c("m", "cm", "s"), 10), function(label)
  scalar(1, unserialize(serialize(units(set_units(1, label, mode = "standard")), NULL)))))
cases <- list(edge_symbols = edge, independent_objects = independent,
              empty = as_mixed(list()), null_and_unitless = as_mixed(list(NULL, scalar(1, su(character())), NULL)))
decorated <- su("m")
attr(decorated, "note") <- "additional metadata"
cases$additional_unit_attributes <- as_mixed(list(scalar(1, su("m")), scalar(1, decorated)))
correctness <- do.call(rbind, lapply(names(cases), function(name) {
  x <- cases[[name]]
  expected <- oracle(x)
  do.call(rbind, lapply(c(names(methods), "pointer_only"), function(method) {
    f <- if (method == "pointer_only") function(x) discover_pointer_only(unclass(x)) else methods[[method]]
    observed <- tryCatch(f(x), error = identity)
    data.frame(case = name, method = method, correct = identical(expected, observed),
      outcome = if (inherits(observed, "error")) conditionMessage(observed) else "returned IDs",
      expected_groups = length(unique(expected)),
      observed_groups = if (inherits(observed, "error")) NA_integer_ else length(unique(observed)))
  }))
}))
write.csv(correctness, paste0(args[3], "-correctness.csv"), row.names = FALSE)
stopifnot(all(correctness$correct[correctness$case != "additional_unit_attributes" &
  correctness$method %in% c("direct_list_match", "public_list_match", "native_structural", "native_cached")]))

labels_for <- function(k) {
  if (k <= 8L) return(c("m", "s", "kg", "L", paste0("m^", 2:5))[seq_len(k)])
  powers <- expand.grid(rep(list(0:6), 4))[-1L, ][seq_len(k), ]
  apply(powers, 1, function(p) paste(paste0(c("m", "s", "kg", "L")[p != 0], "^", p[p != 0]), collapse = " "))
}
scenarios <- data.frame(
  name = c("empty", "scalar", "small-2", "medium-8", "large-2", "large-8", "large-2000",
           "huge-8", "independent-8", "quantities-8", "missing-8"),
  n = c(0L, 1L, 10L, 100L, 10000L, 10000L, 10000L, 100000L, 10000L, 1000L, 10000L),
  k = c(0L, 1L, 2L, 8L, 2L, 8L, 2000L, 8L, 8L, 8L, 8L))
rows <- list()
for (s in seq_len(nrow(scenarios))) {
  cfg <- scenarios[s, ]
  labels <- labels_for(cfg$k)
  label_id <- if (cfg$n) sample(rep_len(seq_len(cfg$k), cfg$n)) else integer()
  x <- mixed_units(runif(cfg$n), labels[label_id])
  expected <- normalize(label_id)
  if (cfg$name == "independent-8") x <- as_mixed(lapply(unclass(x), function(a)
    scalar(as.numeric(a), unserialize(serialize(units(a), NULL)))))
  if (cfg$name == "quantities-8") x <- errors::set_errors(x, 0.1)
  if (cfg$name == "missing-8") {
    i <- seq.int(1L, cfg$n, 100L)
    x[i] <- rep(list(NULL), length(i))
    label_id[i] <- 0L
    expected <- normalize(label_id)
  }
  stopifnot(identical(expected, methods$direct_list_match(x)),
            identical(expected, methods$native_cached(x)))
  permutation <- if (cfg$n) sample.int(cfg$n) else integer()
  y <- x[permutation]
  pair_expected <- normalize(as.double(expected) + length(unique(expected)) * (normalize(label_id[permutation]) - 1))
  # Each helper returns first-occurrence IDs, so output order is independent of hashing.
  pair <- function(f) {
    a <- f(x); b <- f(y)
    normalize(as.double(a) + length(unique(a)) * (b - 1))
  }
  # Isolate extraction and matching on already prepared keys/units. These are
  # decompositions, not end-to-end competitors for the IDs measurements below.
  u <- attrs(x)
  keys <- vapply(u, key, "")
  pieces <- list(public_extract = function() units(x), direct_extract = function() attrs(x),
    pretty_keys_from_units = function() vapply(u, pretty, ""),
    ud_keys_from_units = function() vapply(u, key, ""),
    match_precomputed_keys = function() normalize(keys),
    match_precomputed_units = function() normalize(u))
  for (name in names(pieces)) {
    run <- pieces[[name]]
    message(cfg$name, " / breakdown / ", name)
    b <- bench::mark(run(), min_time = 0.15, min_iterations = 5L,
                     max_iterations = 1000L, check = FALSE, filter_gc = FALSE)
    rows[[length(rows) + 1L]] <- data.frame(scenario = cfg$name, n = cfg$n,
      groups = length(unique(expected)), pair_groups = length(unique(pair_expected)),
      stage = "breakdown", method = name, median_ms = as.numeric(b$median) * 1000,
      allocated_bytes = as.numeric(b$mem_alloc), iterations = b$n_itr, gc = b$n_gc)
  }
  for (stage in c("ids", "groups", "pair_groups")) {
    for (name in names(methods)) {
      f <- methods[[name]]
      run <- switch(stage, ids = function() f(x),
        groups = function() {id <- f(x); split(seq_along(id), id)},
        pair_groups = function() {id <- pair(f); split(seq_along(id), id)})
      wanted <- switch(stage, ids = expected,
        groups = split(seq_along(expected), expected),
        pair_groups = split(seq_along(pair_expected), pair_expected))
      stopifnot(identical(run(), wanted))
      message(cfg$name, " / ", stage, " / ", name)
      b <- bench::mark(run(), min_time = 0.15, min_iterations = 5L,
                       max_iterations = 1000L, check = FALSE, filter_gc = FALSE)
      rows[[length(rows) + 1L]] <- data.frame(scenario = cfg$name, n = cfg$n,
        groups = length(unique(expected)), pair_groups = length(unique(pair_expected)),
        stage = stage, method = name, median_ms = as.numeric(b$median) * 1000,
        allocated_bytes = as.numeric(b$mem_alloc), iterations = b$n_itr, gc = b$n_gc)
      write.csv(do.call(rbind, rows), paste0(args[3], "-timings.csv"), row.names = FALSE)
    }
  }
}
writeLines(c(paste("Started:", format(started, tz = "UTC", usetz = TRUE)),
  paste("Completed:", format(Sys.time(), tz = "UTC", usetz = TRUE)),
  "Source units: unchanged main d01bffe; native code is a sourceCpp prototype only.",
  paste("R runner MD5:", tools::md5sum("tools/benchmark/unit-discovery.R")),
  paste("C++ prototype MD5:", tools::md5sum("tools/benchmark/unit-discovery.cpp")),
  capture.output(sessionInfo())), paste0(args[3], "-session.txt"))
cat(length(rows), "measurements completed.\n")
