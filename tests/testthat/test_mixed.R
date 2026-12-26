test_that("mixed units work", {
   m = c(set_units(1:3, km), set_units(4:6, g), allow_mixed = TRUE)

   # print returns the same object
   expect_output(m1 <- print(m))
   expect_equal(m, m1)

   # select a subset
   expect_s3_class(m[3:4], "mixed_units")
   expect_s3_class(m[3], "mixed_units")

   # replace a subset
   m1[1:2] <- m1[5:6]
   expect_equal(m1[1:2], m1[5:6])
   expect_equal(m1[[1]], set_units(5, g))
   expect_equal(m1[[2]], set_units(6, g))
   m1[1:2] <- m1[[5]]
   expect_equal(m1[[1]], set_units(5, g))
   expect_equal(m1[[2]], set_units(5, g))

   # select a single units object:
   expect_s3_class(m[[3]], "units")

   m <- set_units(m, c(rep(c("m", "kg"), each = 3)))
   expect_s3_class(m, "mixed_units")
   units(m) = rep(c("mm", "mg"), each = 3)
   expect_s3_class(m, "mixed_units")
   # does the value get recycled?
   expect_s3_class(set_units(m[1:3], "m"), "mixed_units")

   # convert to units:
   expect_s3_class(as_units( m[1:3] ), "units")

   # round-trip via units:
   m0 <- mixed_units(as_units(m[1:3]))
   expect_identical(m[1:3], m0)

   # Ops with a single unit, which may have either class
   for (mm in list(set_units(1, mm), mixed_units(set_units(1, mm)))) {
      expect_s3_class(m[1:3] * mm, "mixed_units")
      expect_s3_class(mm / m[1:3], "mixed_units")
      expect_s3_class(m[1:3] + mm, "mixed_units")
      expect_s3_class(m[1:3] - mm, "mixed_units")
      expect_type(m[1:3] == mm, "logical")
      expect_type(m[1:3] != mm, "logical")
      expect_error(m[1:3] ^ mm)
   }

   expect_s3_class(units(m), "mixed_symbolic_units")
   expect_type(format(m), "character")
   expect_type(as.character(units(m)), "character")
   expect_equal(drop_units(m), sapply(m, as.numeric))

   units_options(allow_mixed = TRUE)
   m = c(set_units(1:3, km), set_units(4:6, g))
   expect_s3_class(m, "mixed_units")
   expect_equal(m, mixed_units(1:6, c(rep("km", 3), rep("g", 3))))
   units_options(allow_mixed = FALSE)
})

test_that("order is preserved", {
   x <- 1:10
   u <- rep(c("m", "l"), 5)
   m <- mixed_units(x, u)
   m <- set_units(m, paste0("k", u), mode = "standard")

   expect_equal(as.numeric(m), x / 1000)
})

test_that("unique.mixed_units works", {
   x <- c(set_units(c(1, 1, 2), kg), set_units(c(4, 4, 5), s), allow_mixed = TRUE)
   expect_equal(unique(x), c(set_units(c(1, 2), kg), set_units(c(4, 5), s), allow_mixed = TRUE))

   y <- c(set_units(c(1, 1, 1), m/s), set_units(c(1, 1, 1), kg/s), allow_mixed = TRUE)
   expect_equal(unique(y), c(set_units(1, m/s), set_units(1, kg/s), allow_mixed = TRUE))

   z <- c(set_units(c(1, 2), kg), set_units(c(3, 4), s), set_units(c(2, 3), kg), allow_mixed = TRUE)
   expect_equal(unique(z), c(set_units(c(1, 2), kg), set_units(c(3, 4), s), set_units(3, kg), allow_mixed = TRUE))
})

test_that("as.data.frame.mixed_units works", {
  x <- 1:3
  x_units <- set_units(x, "m")
  x_mixed <- mixed_units(x_units)

  df1 <- data.frame(x)
  df1$x_units <- x_units
  df1$x_mixed <- x_mixed
  df2 <- data.frame(x, x_units, x_mixed)

  expect_equal(df1, df2)
})

test_that("mixed_units() matches units made one by one", {
  cases <- list(list(c(1, 2, 3, 4), c("m/s", "km/h", "mg/L", "g")),
                list(c(a = 1, b = 2, c = 3), c("m", "m", "km")),
                list(1:6, c("100 m", "2 km/h", "1", "%", "degC", "100 m")),
                list(5, c("m", "ft", "m")),
                list(c(1, NA, 3), "kg"))
  for (a in cases)
    expect_equal(as.list(mixed_units(a[[1]], a[[2]])),
                 mapply(set_units, a[[1]], a[[2]], mode = "standard", SIMPLIFY = FALSE))
})

test_that("set_units() converts mixed units in order", {
  x <- c(1, 1000, 2, 1, 3000)
  from <- c("m", "mm", "m", "km", "mm")
  s <- set_units(mixed_units(x, from), "m")
  expect_equal(as.numeric(s), c(1, 1, 2, 1000, 3))
  expect_identical(as.character(units(s)), rep("m", 5))

  set.seed(1)
  x <- rnorm(1000)
  from <- sample(c("m", "mm", "km", "cm", "in", "ft"), 1000, replace = TRUE)
  s <- set_units(mixed_units(x, from), "km")
  expect_identical(as.numeric(s), ud_convert(x, from, "km"))
  expect_identical(as.character(units(s)), rep("km", 1000))
})

test_that("mixed units print names above their formatted values", {
  x <- mixed_units(c(1.234, 2), c("m", "s"))
  values <- c("1.2 [m]", "2 [s]")
  for (labels in list(c("distance", "time"), c("distance", ""), c("", ""))) {
    names(x) <- labels
    output <- capture.output(result <- withVisible(print(x, digits = 2)))
    expect_identical(output[-1], capture.output(print(setNames(values, labels), quote = FALSE)))
    expect_identical(result, list(value = x, visible = FALSE))
  }

  for (labels in list(NULL)) {
    names(x) <- labels
    expect_identical(trimws(capture.output(print(x, digits = 2))[-1]), "1.2 [m], 2 [s]")
  }
})

# element by element, with the operators of "units" objects
elementwise <- function(a, b, op) {
  n <- max(length(a), length(b))
  out <- lapply(seq_len(n) - 1, function(i)
    do.call(op, list(a[[i %% length(a) + 1]], b[[i %% length(b) + 1]])))
  if (op %in% c("+", "-", "*", "/")) do.call(c, lapply(out, mixed_units))
  else unlist(out)
}

test_that("mixed operations match those of each element", {
  set.seed(42)
  labels <- rep(c("m", "s", "kg", "L", "degC", "m/km"), 8)
  x <- mixed_units(runif(48), labels)
  y <- mixed_units(runif(48), rep(c("cm", "min", "g", "mL", "K", "%"), 8))
  z <- mixed_units(runif(32), rep(c("m", "km/s", "1/kg", "mL"), each = 8))
  for (op in c("+", "-", "==", "!=", "<", ">", "<=", ">="))
    expect_equal(do.call(op, list(x, y)), elementwise(x, y, op))
  x <- mixed_units(runif(32), rep(c("m", "s", "kg", "L"), 8))
  for (op in c("*", "/")) for (b in list(z, 2, 2L, c(2, 3), set_units(3, mm))) {
    expect_equal(do.call(op, list(x, b)), elementwise(x, b, op))
    expect_equal(do.call(op, list(b, x)), elementwise(b, x, op))
  }

  missing <- mixed_units(c(NA_real_, NaN, Inf, 1, -Inf), "m")
  for (op in c("+", "-", "*", "/", "==", "!="))
    expect_equal(do.call(op, list(missing, missing)),
                 elementwise(missing, missing, op))

  x <- mixed_units(1:4, c("m", "s", "m", "s"))
  expect_warning(x[1:3] * c(2, 3), "longer object")
  expect_error(x + 1, "both operands")
  expect_error(x * TRUE, "non-NA logical not supported")
  expect_error(x + x[4:1], "convert")
  expect_identical(x[FALSE] * 2, x[FALSE])
  expect_true(is.na((x[c(1, NA, 3)] * 2)[[2]]))
  expect_identical(-x, -1 * x)
  names(x) <- letters[1:4]
  expect_named(x * 2, letters[1:4])
})

test_that("mixed units with the same contents are identical", {
  x <- mixed_units(1:4, c("m", "s", "m", "kg"))
  expect_identical(mixed_units(2:1, c("s", "m")), x[2:1])
  expect_identical(c(x[1:2], x[3:4]), x)
  expect_identical(x * 2 / 2, x)
  y <- set_units(x, c("cm", "min", "km", "g"))
  expect_equal(set_units(y, c("m", "s", "m", "kg")), x)
  y <- x
  y[4] <- set_units(4, m)
  expect_identical(attr(y, "units"), c("m", "s"))
  expect_identical(mixed_units(1, "meter"), mixed_units(set_units(1, m)))
  expect_identical(unserialize(serialize(x, NULL)), x)
})

test_that("mixed units behave as vectors", {
  x <- mixed_units(c(a = 1, b = 2, c = 3), c("m", "s", "m"))
  expect_identical(x[["b"]], set_units(2, s))
  expect_identical(names(x[c("c", "a")]), c("c", "a"))
  expect_identical(length(rep(x, 2)), 6L)
  expect_identical(names(as.list(x)), names(x))
  expect_identical(drop_units(x), c(a = 1, b = 2, c = 3))
  expect_identical(drop_units(x[FALSE]), setNames(numeric(0), character(0)))
  expect_false(is.numeric(x))
  x[["b"]] <- set_units(5, kg)
  expect_identical(x[["b"]], set_units(5, kg))
  expect_error(x[[9]])
  expect_length(split(x, c(1, 1, 2)), 2)
  expect_output(str(x), "Mixed units")
})

test_that("summaries of mixed units are errors", {
  x <- mixed_units(1:3, c("m", "s", "m"))
  for (f in list(sum, max, range, mean, median, quantile, abs, cumsum, sort))
    expect_error(f(x), "not available for mixed units")
  expect_equal(sum(as_units(x[c(1, 3)])), set_units(4, m))
})

test_that("conversions of mixed units are checked", {
  x <- mixed_units(1:4, "m")
  expect_error(set_units(x, rep("cm", 8)))
  expect_error(set_units(x, rep("cm", 3)))
  expect_error(set_units(x, character()))
  expect_error(set_units(x, "s"), "cannot convert m into s")
  expect_equal(as.numeric(set_units(mixed_units(c(0, 32), c("degC", "degF")), "K")),
               c(273.15, 273.15))
  expect_error(mixed_units(1, "foo"), "Unknown unit")
  expect_error(mixed_units(set_units(1, m), "cm"), "missing\\(values\\)")
})

test_that("vctrs and dplyr handle mixed units", {
  skip_if_not_installed("dplyr")
  x <- mixed_units(1:4, c("m", "s", "m", "kg"))
  df <- dplyr::tibble(g = c(1, 1, 2, 2), x = x)
  expect_identical(dplyr::filter(df, g == 2)$x, x[3:4])
  expect_identical(dplyr::bind_rows(df[1:2, ], df[3:4, ])$x, x)
  expect_identical(vctrs::vec_c(x[1], x[4]), x[c(1, 4)])
})

test_that("missing values need no unit", {
  x <- mixed_units(c(a = 1, b = 2), c("m", "s"))
  y <- c(x, NA)
  expect_s3_class(y, "mixed_units")
  expect_equal(as.numeric(y), c(1, 2, NA))
  expect_identical(as.character(units(y)), c("m", "s", NA))
  expect_identical(y, c(x, NA_real_))
  expect_identical(c(x, c(d = NA))["d"], setNames(y, c("a", "b", "d"))["d"])
  expect_true(is.na((y * 2)[[3]]))

  z <- x
  z[3] <- NA
  expect_identical(unname(z), unname(y))
  z <- x
  z[["a"]] <- NA
  expect_identical(is.na(z), c(a = TRUE, b = FALSE))
  expect_identical(as.character(units(z)), c(NA, "s"))
  z["a"] <- set_units(3, kg)
  expect_identical(z, mixed_units(c(a = 3, b = 2), c("kg", "s")))
  is.na(z) <- "b"
  expect_equal(as.numeric(z), c(3, NA))

  df <- rbind(data.frame(x = unname(x)), data.frame(x = NA))
  expect_identical(df$x, unname(y))
  expect_error(c(x, 3))
  expect_error(x[1] <- 3)
})

test_that("elements of mixed units are found by position and by name", {
  x <- mixed_units(c(a = 1, b = 2, c = 3), c("km", "s", "km"))
  x["d"] <- NA
  expect_identical(x[["b"]], set_units(2, s))
  expect_identical(x[[3]], set_units(3, km))
  expect_identical(x[[4]], NA_real_)
  expect_error(x[["z"]], "subscript out of bounds")
  expect_error(x[[5]], "subscript out of bounds")
  expect_identical(as.list(x), list(a = x[[1]], b = x[[2]], c = x[[3]],
                                    d = NA_real_))
  expect_identical(as.character(units(x[c("c", "b")])), c("km", "s"))
})

test_that("vectors with mixed units are combined", {
  x <- mixed_units(c(a = 1, b = 2), c("km", "s"))
  y <- mixed_units(3:5, c("s", "kg", "km"))
  expect_identical(c(x, y), mixed_units(c(a = 1, b = 2, 3, 4, 5),
                                        c("km", "s", "s", "kg", "km")))
  expect_identical(rep(x, 2), c(x, x))
  expect_identical(rep(y, each = 2), y[c(1, 1, 2, 2, 3, 3)])
  y[2:3] <- set_units(6, "s")
  expect_identical(y, mixed_units(c(3, 6, 6), "s"))
})

test_that("duplicates have the same value and the same unit", {
  x <- mixed_units(c(1, 1, 1, 2, 1, NA, NA), c("km", "s", "km", "s", "s", "s", "s"))
  x[7] <- NA
  expect_identical(duplicated(x), c(FALSE, FALSE, TRUE, FALSE, TRUE, FALSE, FALSE))
  expect_identical(duplicated(x, fromLast = TRUE),
                   c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
  expect_identical(unique(x), x[c(1, 2, 4, 6, 7)])
})

test_that("elements of mixed units are read and changed with $", {
  x <- mixed_units(c(Q = 1, yc = 2, y = 3), c("m^3/s", "m", "m"))
  expect_identical(x$y, set_units(3, "m"))
  expect_null(x$z)
  expect_null(mixed_units(1, "m")$y)
  x$y <- set_units(5, "km")
  expect_identical(
    x, mixed_units(c(Q = 1, yc = 2, y = 5), c("m^3/s", "m", "km")))
  x$z <- set_units(1, "s")
  expect_identical(x[["z"]], set_units(1, "s"))
  expect_error(x$y <- NULL)
})

test_that("each of the units of a vector with mixed units is a unit", {
  x <- mixed_units(c(a = 1, b = 2, c = 3), c("m/s", "kg", "m/s"))
  x["d"] <- NA
  u <- units(x)
  speed <- units(set_units(1, "m/s"))
  expect_identical(names(u), names(x))
  expect_identical(u[[1]], speed)
  expect_identical(u[["c"]], speed)
  expect_identical(u$a, speed)
  expect_identical(u$a$denominator, "s")
  expect_null(u$z)
  expect_null(u[["d"]])
  expect_error(u[["z"]], "subscript out of bounds")
  expect_identical(u[2:3], units(x[2:3]))
  expect_identical(u["b"], units(x["b"]))
  expect_identical(as.list(u), lapply(x, function(e) if (!is.na(e)) units(e)))
  expect_identical(set_units(x[1:3], u[1:3]), x[1:3])
  expect_identical(units(unname(x))[[2]], units(set_units(1, "kg")))
})
