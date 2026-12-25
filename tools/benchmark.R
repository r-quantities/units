# Compares the speed of two versions of the package, operation by operation, and
# checks that they give the same results.
#
# Usage: Rscript tools/benchmark.R [options] [old] [new]
#
# `old` and `new` are anything that git understands as a commit: a tag, a
# branch, a hash, HEAD~3... A dot is the working directory, with the changes
# that are not committed. By default, the last release and HEAD.
#
#   --runs=10      number of pairs of processes
#   --only=REGEX   only the operations that match it. The table is printed,
#                  instead of written in tools/benchmark.md
#   --table        write the table again, from the last measurements
#
# Needs git and the packages bench, dplyr, ggplot2 and tibble.

# ---- What is measured ----

# The operations with vectors are repeated with each size
sizes <- c(1e3, 1e5)

# The variables of the operations, for vectors of size n
setup <- quote({
  set.seed(1)
  v <- runif(n, 1, 100)
  i <- sample(n, n / 2)
  # one value
  a <- set_units(2, km)
  b <- set_units(3, m)
  t <- set_units(4, h)
  u <- units(set_units(1, W/m^2/K))
  # n values
  x <- set_units(v, km)
  y <- set_units(rev(v), m)
  z <- set_units(rev(v), km)
  s <- set_units(v, h)
  area <- x^2
  p <- set_units(v / 100, 1)
  d <- set_units(v, degree)
  f <- set_units(v, degF)
  few <- set_units(round(v), km)
  short <- x[seq_len(n / 100)]
  # Each value with its unit
  k <- n / 10
  text <- rep_len(c("km", "m", "cm", "ft"), k)
  mx <- mixed_units(v[1:k], text)
  my <- mixed_units(rev(v[1:k]), rev(text))
  mshort <- mx[seq_len(k / 10)]
  # A text that has not been read before
  count <- 0
  fresh <- function() paste(count <<- count + 1, "m/s")
  # Names that depend on the version
  list_units <- if (exists("valid_units")) valid_units else valid_udunits
  list_prefixes <-
    if (exists("valid_prefixes")) valid_prefixes else valid_udunits_prefixes
  table <- tibble::tibble(x = x, few = few, group = rep_len(1:100, n))
  pdf(NULL)
})

# The section, and its operations. Names replace the text of an operation.
operations <- list(
  "Create and read, one value" = quote(list(
    set_units(1, km/h),
    set_units(1, "km/h", mode = "standard"),
    as_units("km/h"),
    as_units("W m-2 K-1"),
    as_units("kilometer/hour"),
    "as_units(text), text never seen before" = as_units(fresh()),
    make_units(km/h),
    as_units(quote(km/h)),
    as_units(as.Date("2026-01-01")),
    as_units(as.difftime(1, units = "hours"))
  )),
  "Convert, one value" = quote(list(
    set_units(a, m),
    set_units(a, "m", mode = "standard"),
    "units(a) <- \"m\"" = `units<-`(a, "m"),
    set_units(a, km),
    set_units(a / t, m/s),
    drop_units(a),
    convert_to_base(a),
    ud_convert(1, "km", "m"),
    ud_are_convertible("km", "mile"),
    as_difftime(t)
  )),
  "Operators and functions, one value" = quote(list(
    a + a,
    a + b,
    a * t,
    a / t,
    a * 2,
    2 / a,
    a^2,
    -a,
    a == a,
    a < b,
    a %/% b,
    a %% b,
    sqrt(a^2),
    abs(a),
    round(a),
    log(a),
    exp(a / b),
    0.5 * a / t^2 * t^2 + b
  )),
  "Other functions, one value" = quote(list(
    units(a),
    units(a) == units(b),
    a[1],
    a[[1]],
    c(a, a),
    c(a, b),
    format(a),
    as.character(u),
    deparse_unit(a / t),
    u$numerator,
    make_unit_label("speed", a / t),
    "print(a)" = capture.output(print(a)),
    "str(a)" = capture.output(str(a))
  )),
  "Create and convert, vectors" = quote(list(
    set_units(v, km),
    set_units(x, m),
    set_units(y, km),
    set_units(x, mile),
    set_units(f, degC),
    set_units(x, km),
    drop_units(x),
    convert_to_base(x),
    ud_convert(v, "km", "m"),
    as_difftime(s),
    as.POSIXct(set_units(v, "s since 1970-01-01", mode = "standard"))
  )),
  "Operators, vectors" = quote(list(
    x + z,
    x + y,
    x + a,
    x * s,
    x / s,
    x * 2,
    x * v,
    x^2,
    -x,
    x == z,
    x < y,
    x < a,
    x %/% b,
    x %% b,
    short %*% short
  )),
  "Mathematical functions and summaries, vectors" = quote(list(
    sqrt(x),
    sqrt(area),
    abs(x),
    round(x),
    log(x),
    log10(p),
    exp(p),
    sin(d),
    cumsum(x),
    sum(x),
    sum(x, y),
    max(x),
    range(x),
    mean(x),
    weighted.mean(x, v),
    median(x),
    quantile(x),
    summary(x),
    diff(x)
  )),
  "Selection and combination, vectors" = quote(list(
    x[i],
    x[x > a],
    x[[5]],
    "x[i] <- a" = `[<-`(x, i, value = a),
    "x[i] <- b" = `[<-`(x, i, value = b),
    "x[[5]] <- a" = `[[<-`(x, 5, value = a),
    c(x, z),
    c(x, y),
    rep(x, 2),
    rev(x),
    sort(x),
    seq(a, 100 * a, by = b),
    unique(few),
    duplicated(few),
    cbind(x, z),
    rbind(x, y),
    all.equal(x, z),
    as.data.frame(x),
    as.list(short),
    for (e in seq_along(short)) x[[e]],
    sapply(short, function(e) e * 2),
    split(x, table$group),
    keep_units(rev, x),
    format(short),
    "print(short)" = capture.output(print(short))
  )),
  "Mixed units" = quote(list(
    mixed_units(v[1:k], text),
    mixed_units(x[1:k]),
    set_units(mx, "m"),
    set_units(mx, rev(text)),
    as_units(mx),
    units(mx),
    drop_units(mx),
    mx + my,
    mx + b,
    mx * my,
    mx * 2,
    mx == my,
    mx < my,
    mx[seq_len(k / 2)],
    mx[[5]],
    "mx[1:5] <- my[1:5]" = `[<-`(mx, 1:5, value = my[1:5]),
    c(mx, my),
    c(a, t, allow_mixed = TRUE),
    rep(mx, 2),
    unique(mx),
    as.list(mx),
    sapply(mx, is.null),
    format(mshort),
    as.data.frame(mshort),
    "print(mshort)" = capture.output(print(mshort))
  )),
  "Database" = quote(list(
    "install_unit(), remove_unit()" = {
      install_unit("benchmarked", "3 m")
      remove_unit("benchmarked")
    },
    "valid_units()" = list_units(),
    "valid_prefixes()" = list_prefixes(),
    load_units_xml()
  )),
  "Other packages" = quote(list(
    vctrs::vec_c(x, z),
    vctrs::vec_c(x, y),
    vctrs::vec_slice(x, i),
    vctrs::vec_c(mshort, mshort),
    "print(table)" = capture.output(print(table)),
    dplyr::mutate(table, y = x / few),
    dplyr::filter(table, x > a),
    dplyr::arrange(table, x),
    dplyr::summarise(table, m = mean(x), .by = group),
    dplyr::bind_rows(table, table),
    plot(short, short),
    hist(x),
    "ggplot(), with geom_point()" = ggplot2::ggplotGrob(
      ggplot2::ggplot(table[seq_len(n / 100), ], ggplot2::aes(x, few)) +
        ggplot2::geom_point())
  ))
)

# One row per operation and size. Without vectors, there is no size.
operations <- do.call(rbind, lapply(names(operations), function(section) {
  expr <- as.list(operations[[section]])[-1]
  text <- vapply(expr, function(e) paste(deparse(e, 500L), collapse = ""), "")
  given <- names(expr)
  if (!is.null(given))
    text <- ifelse(nzchar(given), given, text)
  size <- if (grepl("one value|Database", section)) NA else sizes
  do.call(rbind, lapply(size, function(n)
    data.frame(section, text, size = n, position = seq_along(text),
               values = if (section == "Mixed units") n / 10 else n,
               expr = I(unname(expr)))))
}))
operations <- operations[order(match(operations$section, operations$section),
                               operations$position), ]

# ---- In the process of one version ----

# The values and the text of the units, without how they are stored
contents <- function(x) {
  if (inherits(x, c("symbolic_units", "mixed_symbolic_units")))
    return(unit_text(x))
  if (inherits(x, "units"))
    return(list(as.numeric(x), unit_text(units(x))))
  # A list of values with units is the same as a vector with mixed units
  if (inherits(x, "mixed_units") || is_list_of_units(x))
    return(list(as.numeric(unlist(lapply(x, as.numeric))),
                unit_text(unlist(lapply(x, function(e)
                  as.character(units(e)))))))
  if (is.data.frame(x) || is.list(x) && !is.object(x))
    return(lapply(unname(as.list(x)), contents))
  if (is.numeric(x)) as.numeric(x) else if (is.atomic(x)) as.vector(x)
}

is_list_of_units <- function(x)
  is.list(x) && !is.object(x) && length(x) > 0 && all(lengths(x) == 1) &&
    all(vapply(x, inherits, NA, "units"))

# Marks the text of units, to tell it from any other text
unit_text <- function(x) structure(list(as.character(x)), class = "unit_text")

# Writes the text of the units as the loaded version does: mile and mi are the
# same unit. A text that cannot be read does not change.
rewrite_units <- function(x) {
  if (inherits(x, "unit_text")) {
    text <- unique(x[[1]])
    new <- vapply(text, function(e) tryCatch(
      as.character(units(as_units(e))), error = function(e2) e), "")
    return(unname(new[match(x[[1]], text)]))
  }
  if (is.list(x) && !is.object(x)) lapply(x, rewrite_units) else x
}

quietly <- function(expr) suppressWarnings(suppressMessages(expr))

# Bytes that R allocates. Sometimes bench cannot read the profile of R.
allocated <- function(expr, env) tryCatch(
  as.numeric(bench::mark(exprs = list(expr), env = env, check = FALSE,
                         min_time = 0, min_iterations = 1)$mem_alloc),
  error = function(e) NA_real_)

# Loads the version and creates the variables. Returns the seconds of the first.
start <- function(library) {
  # Always in the same core, as they may be different
  if (nzchar(Sys.which("taskset")))
    system2("taskset", c("-cp", "0", Sys.getpid()), stdout = FALSE)
  .libPaths(c(library, .libPaths()))
  loadNamespace("Rcpp")
  seconds <- as.numeric(bench::system_time(
    suppressMessages(library(units, lib.loc = library)))[["real"]])
  stopifnot(startsWith(find.package("units"), library))

  envs <<- lapply(sizes, function(n) {
    env <- new.env(parent = globalenv())
    env$n <- n
    quietly(eval(setup, env))
    env
  })
  # The first use of each page of memory takes longer. This leaves some of them
  # used and free, so that no operation has to pay for it.
  invisible(lapply(1:50, function(j) numeric(1e6)))
  gc(FALSE)
  seconds
}

# The time of an operation or, instead, its result and its memory
try_operation <- function(j, time) {
  size <- operations$size[j]
  env <- envs[[if (is.na(size)) 1 else match(size, sizes)]]
  expr <- operations$expr[[j]]
  tryCatch(quietly({
    if (time)
      bench::mark(exprs = list(expr), env = env, check = FALSE, memory = FALSE,
                  min_time = 0.02, min_iterations = 3, time_unit = "s")$median
    else
      list(value = contents(eval(expr, env)), memory = allocated(expr, env))
  }), error = function(e)
    if (time) NA_real_ else list(value = e, memory = NA_real_))
}

# ---- Both versions ----

git <- function(...) system2("git", shQuote(c(...)), stdout = TRUE)

# How to call a version in the tables. Stops if git does not know it.
label <- function(ref) {
  if (ref == ".") return("working directory")
  hash <- suppressWarnings(git("rev-parse", "--verify", "--quiet", "--short",
                               paste0(ref, "^{commit}")))
  if (!length(hash))
    stop("git does not know '", ref, "'", call. = FALSE)
  if (ref %in% git("tag") || startsWith(ref, hash)) ref else
    sprintf("%s (%s)", ref, hash)
}

install <- function(ref, dir) {
  source <- file.path(dir, "units")
  library <- file.path(dir, "library")
  log <- file.path(dir, "log")
  dir.create(source, recursive = TRUE)
  dir.create(library)
  files <- if (ref == ".") "git ls-files | tar c -T -" else
    paste("git archive", shQuote(ref))
  status <- system(paste(
    "(", files, "| tar x -C", shQuote(source), "&& MAKEFLAGS=-j4",
    file.path(R.home("bin"), "R"), "CMD INSTALL --no-docs -l", shQuote(library),
    shQuote(source), ") >", shQuote(log), "2>&1"))
  if (status == 0)
    return(library)
  structure(paste(tail(readLines(log), 20), collapse = "\n"), class = "failed")
}

measure <- function(refs, runs, only) {
  labels <- vapply(refs, label, "", USE.NAMES = FALSE)
  if (!any(grepl(only, operations$text)))
    stop("no operation matches '", only, "'", call. = FALSE)
  if ("HEAD" %in% refs && length(git("status", "--porcelain", "-uno")))
    message("There are changes that are not committed. To measure them, use .")

  message("Installing ", labels[1], " and ", labels[2])
  dirs <- file.path(tempfile("benchmark"), c("old", "new"))
  libraries <- parallel::mcMap(install, refs, dirs, mc.cores = 2)
  for (j in 1:2)
    if (!is.character(libraries[[j]]) || inherits(libraries[[j]], "failed"))
      stop(labels[j], " cannot be installed:\n", libraries[[j]], call. = FALSE)

  # By default, the C library of Linux may give the memory of a vector back to
  # the system after each operation, or not, depending on what was done before.
  # Then the same operation takes three times longer in some processes. The
  # second value is the maximum: 32 MB.
  Sys.setenv(MALLOC_TRIM_THRESHOLD_ = "1000000000",
             MALLOC_MMAP_THRESHOLD_ = "33554432")

  chosen <- grep(only, operations$text)
  message("Comparing the results")
  both <- processes(libraries)
  checks <- parallel::clusterCall(both$cluster, function(chosen)
    lapply(chosen, try_operation, time = FALSE), chosen)
  values <- lapply(checks, lapply, `[[`, "value")
  # The new version reads the units of both
  values <- parallel::clusterCall(both$cluster[2], function(values)
    quietly(lapply(values, lapply, rewrite_units)), values)[[1]]
  parallel::stopCluster(both$cluster)
  memory <- lapply(checks, vapply, `[[`, 0, "memory")

  # The speed of the computer changes in some seconds, so each operation is
  # measured in both versions, one after the other. The order of the operations
  # changes too, because one depends on the memory that the previous ones leave.
  times <- array(NA_real_, c(length(chosen) + 1, 2, runs))
  for (run in seq_len(runs)) {
    message("Run ", run, " of ", runs)
    both <- processes(libraries, reverse = run %% 2 == 0)
    times[1, , run] <- both$seconds
    for (k in sample.int(length(chosen)))
      for (version in sample.int(2))
        times[k + 1, version, run] <- parallel::clusterCall(
          both$cluster[version], try_operation, chosen[k], time = TRUE)[[1]]
    parallel::stopCluster(both$cluster)
  }
  show_differences(labels, operations$text[chosen], values)
  list(labels = labels, date = Sys.Date(), r = R.version.string, cpu = cpu(),
       operations = operations[chosen, c("section", "text", "values")],
       times = times, memory = memory)
}

# A new process for each version. They never work at the same time.
processes <- function(libraries, reverse = FALSE) {
  cluster <- parallel::makePSOCKcluster(2)
  parallel::clusterExport(cluster, c(
    "sizes", "setup", "operations", "contents", "is_list_of_units", "unit_text",
    "rewrite_units", "quietly", "allocated", "start", "try_operation"),
    globalenv())
  seconds <- numeric(2)
  for (version in if (reverse) 2:1 else 1:2)
    seconds[version] <- parallel::clusterCall(
      cluster[version], start, libraries[[version]])[[1]]
  list(cluster = cluster, seconds = seconds)
}

cpu <- function() {
  if (file.exists("/proc/cpuinfo"))
    sub(".*: ", "", grep("model name", readLines("/proc/cpuinfo"),
                         value = TRUE)[1])
}

# ---- Results ----

brief <- function(x)
  substr(paste(deparse(lapply(x, head, 3), 500L), collapse = ""), 1, 200)

show_differences <- function(labels, operations, values) {
  for (j in which(!duplicated(operations))) {
    a <- values[[1]][[j]]
    b <- values[[2]][[j]]
    failed <- c(inherits(a, "error"), inherits(b, "error"))
    text <- if (any(failed)) {
      paste0("error in ", labels[failed], ": ",
             vapply(list(a, b)[failed], conditionMessage, ""))
    } else if (!isTRUE(all.equal(a, b))) {
      c(head(all.equal(a, b), 2), brief(a), brief(b))
    }
    if (length(text))
      message("Different: ", operations[j], "\n  ",
              paste(text, collapse = "\n  "))
  }
}

# Three significant digits
number <- function(x) {
  if (x == 0) return("0")
  digits <- 2 - floor(log10(x) + 1e-9)
  formatC(round(x, digits), format = "f", digits = max(0, min(digits, 9)),
          big.mark = ",")
}

with_unit <- function(x, scale, spread = NULL) {
  if (is.na(x)) return("\u2013")
  scale <- scale[c(which(x >= 0.9995 * scale), length(scale))[1]]
  paste0(number(x / scale), if (!is.null(spread))
    sprintf(" \u00b1 %.0f%%", 100 * spread / x), " ", names(scale))
}

time_units <- c(s = 1, ms = 1e-3, "\u00b5s" = 1e-6, ns = 1e-9)
memory_units <- c(MB = 1e6, kB = 1e3, B = 1)

summarize <- function(x) {
  old <- x$times[, 1, , drop = TRUE]
  new <- x$times[, 2, , drop = TRUE]
  # Both times of a run are a pair
  logs <- log(old / new)
  n <- ncol(logs)
  middle <- rowMeans(logs)
  error <- qt(0.995, n - 1) * apply(logs, 1, sd) / sqrt(n)
  data.frame(
    section = c(x$operations$section[1], x$operations$section),
    text = c("library(units)", x$operations$text),
    values = c(NA, x$operations$values),
    old = apply(old, 1, median), old_mad = apply(old, 1, mad),
    new = apply(new, 1, median), new_mad = apply(new, 1, mad),
    ratio = exp(middle), low = exp(middle - error), high = exp(middle + error),
    old_memory = c(NA, x$memory[[1]]), new_memory = c(NA, x$memory[[2]]))
}

rows <- function(t, labels) {
  each <- function(f, ...) unlist(Map(f, ...), use.names = FALSE)
  time <- function(x, spread) with_unit(x, time_units, spread)
  memory <- function(x) with_unit(x, memory_units)
  ratio <- each(function(r, low, high) if (is.na(r)) "\u2013" else
    sprintf("%s (%s\u2013%s)", number(r), number(low), number(high)),
    t$ratio, t$low, t$high)
  cells <- cbind(
    Operation = sprintf("`%s`", t$text),
    Values = ifelse(is.na(t$values), "",
                    formatC(t$values, format = "d", big.mark = ",")),
    each(time, t$old, t$old_mad), each(time, t$new, t$new_mad), Ratio = ratio,
    "Memory, old" = each(memory, t$old_memory),
    "Memory, new" = each(memory, t$new_memory))
  colnames(cells)[3:4] <- labels
  # Without vectors, there is no size, and the memory is not interesting
  if (all(is.na(t$values)))
    cells <- cells[, 1:5, drop = FALSE]
  line <- function(x) paste0("| ", paste(x, collapse = " | "), " |")
  c(line(colnames(cells)),
    paste0("|---|", strrep("---:|", ncol(cells) - 1)), apply(cells, 1, line))
}

markdown <- function(x) {
  t <- summarize(x)
  block <- function(title, t) c(
    "", paste("##", title), "",
    if (nrow(t)) rows(t, x$labels) else "None.")
  slower <- t[!is.na(t$high) & t$high < 1 & t$ratio < 0.9, ]
  c(sprintf("%s compared with %s. Measured on %s with %s%s, in %d runs.",
            x$labels[2], x$labels[1], x$date, x$r,
            if (length(x$cpu)) paste(" and", x$cpu) else "",
            dim(x$times)[3]),
    block("Slower than before", slower[order(slower$ratio), ]),
    unlist(lapply(unique(t$section), function(s)
      block(s, t[t$section == s, ]))))
}

write_tables <- function(lines, file) {
  text <- readLines(file)
  marks <- match(c("<!-- begin -->", "<!-- end -->"), text)
  writeLines(c(text[1:marks[1]], "", lines, "", text[marks[2]:length(text)]),
             file)
  message("Written in ", file)
}

# ---- Command line ----

script <- normalizePath(sub("^--file=", "", grep(
  "^--file=", commandArgs(), value = TRUE)[1]))
args <- commandArgs(TRUE)

main <- function(args) {
  setwd(dirname(dirname(script)))
  option <- function(name, default) {
    given <- grep(paste0("^--", name, "="), args, value = TRUE)
    if (length(given)) sub("^[^=]*=", "", given[1]) else default
  }
  unknown <- grep("^--(runs=|only=|table$)", grep("^-", args, value = TRUE),
                  value = TRUE, invert = TRUE)
  refs <- grep("^-", args, value = TRUE, invert = TRUE)
  runs <- suppressWarnings(as.integer(option("runs", "10")))
  if (length(unknown) || length(refs) > 2 || is.na(runs) || runs < 3)
    stop("wrong arguments: see the first lines of tools/benchmark.R",
         call. = FALSE)
  if (length(refs) < 1)
    refs <- git("tag", "--list", "v*", "--sort=-version:refname")[1]
  if (length(refs) < 2)
    refs <- c(refs, "HEAD")

  data <- "tools/benchmark.rds"
  only <- option("only", "")
  if ("--table" %in% args) {
    x <- readRDS(data)
  } else {
    x <- measure(refs, runs, only)
    if (!nzchar(only))
      saveRDS(x, data)
  }
  if (nzchar(only) && !"--table" %in% args)
    writeLines(markdown(x))
  else
    write_tables(markdown(x), "tools/benchmark.md")
}

main(args)
