stat_fun <- function(id) {
  Filter(function(s) s$id == id, stat_registry())[[1]]$fun
}

test_that("the registry is well formed", {
  reg <- stat_registry()
  ids <- vapply(reg, `[[`, character(1), "id")
  expect_false(anyDuplicated(ids) > 0)
  for (s in reg) {
    expect_true(is.function(s$fun))
    expect_true(nzchar(s$label) && nzchar(s$description))
    expect_true(is.logical(s$default))
  }
  expect_true(all(c("data_points", "n", "q1", "q3", "min", "max", "mean", "variance",
                    "kurtosis", "outliers_iqr") %in% ids))
})

test_that("counts separate data points, values and missing", {
  x <- c(1, NA, 3, NA, 5)
  expect_equal(stat_fun("data_points")(x), 5)
  expect_equal(stat_fun("n")(x), 3)
  expect_equal(stat_fun("missing")(x), 2)
})

test_that("location and spread match base R, ignoring missing values", {
  x <- c(4, 8, 15, 16, 23, 42, NA)
  v <- x[!is.na(x)]
  expect_equal(stat_fun("mean")(x), mean(v))
  expect_equal(stat_fun("median")(x), median(v))
  expect_equal(stat_fun("min")(x), 4)
  expect_equal(stat_fun("max")(x), 42)
  expect_equal(stat_fun("q1")(x), unname(quantile(v, 0.25)))
  expect_equal(stat_fun("q3")(x), unname(quantile(v, 0.75)))
  expect_equal(stat_fun("iqr")(x), IQR(v))
  expect_equal(stat_fun("sd")(x), sd(v))
  expect_equal(stat_fun("variance")(x), var(v))
})

test_that("skewness and excess kurtosis match hand-worked values", {
  # symmetric: no skew
  expect_equal(stat_fun("skewness")(c(1, 2, 3, 4, 5)), 0)
  # 1, 2, 3, 4, 5: m2 = 2, m4 = 6.8, so g2 = 6.8 / 4 - 3 = -1.3
  expect_equal(stat_fun("kurtosis")(1:5), -1.3)
  # right-skewed data has positive skewness
  expect_gt(stat_fun("skewness")(c(1, 1, 1, 2, 10)), 0)
  # a large normal sample has excess kurtosis near 0
  set.seed(1)
  expect_lt(abs(stat_fun("kurtosis")(rnorm(1e5))), 0.05)
})

test_that("statistics that cannot be computed are NA", {
  expect_true(is.na(stat_fun("mean")(c(NA_real_, NA_real_))))
  expect_true(is.na(stat_fun("min")(numeric(0))))
  expect_true(is.na(stat_fun("sd")(5)))
  expect_true(is.na(stat_fun("skewness")(c(1, 2))))
  expect_true(is.na(stat_fun("kurtosis")(c(1, 2, 3))))
  # constant values have no shape
  expect_true(is.na(stat_fun("skewness")(rep(2, 10))))
  expect_true(is.na(stat_fun("kurtosis")(rep(2, 10))))
  expect_equal(stat_fun("data_points")(numeric(0)), 0)
})

test_that("outlier rules count the right values", {
  x <- c(1:20, 100)
  # IQR rule: Q1 = 6, Q3 = 16, fences -9 and 31
  expect_equal(stat_fun("outliers_iqr")(x), 1)
  expect_equal(stat_fun("outliers_mad")(x), 1)
  expect_equal(stat_fun("outliers_z")(x), 1)

  expect_equal(stat_fun("outliers_iqr")(1:20), 0)
  # robust z needs spread around the median
  expect_true(is.na(stat_fun("outliers_mad")(c(rep(5, 10), 6))))
  expect_true(is.na(stat_fun("outliers_z")(rep(1, 5))))
})

test_that("a z-score outlier can hide itself; the robust rules still find it", {
  # with few points the outlier inflates the sd so |z| stays under 3
  x <- c(1, 2, 3, 4, 100)
  expect_equal(stat_fun("outliers_z")(x), 0)
  expect_equal(stat_fun("outliers_iqr")(x), 1)
  expect_equal(stat_fun("outliers_mad")(x), 1)
})

test_that("only plain numeric columns can have statistics", {
  df <- prepare_data(data.frame(
    a = 1:3, b = c(1.5, 2, 3), txt = c("x", "y", "z"),
    day = as.Date("2024-01-01") + 0:2, f = factor(c("u", "v", "u")),
    flag = c(TRUE, FALSE, TRUE)
  ))
  expect_equal(numeric_columns(df), c("a", "b"))
})

test_that("compute_stats gives one row per variable and statistic, in registry order", {
  df <- prepare_data(data.frame(a = c(1, 2, 3, NA), b = c(10, 20, 30, 40)))
  out <- compute_stats(df, c("b", "a"), c("mean", "data_points", "n"))
  expect_equal(out$variable, rep(c("b", "a"), each = 3))
  expect_equal(out$statistic, rep(c("data_points", "n", "mean"), 2))
  expect_equal(out$label[1:3], c("Data points", "n", "Mean"))
  expect_equal(out$value, c(4, 4, 25, 4, 3, 2))

  expect_equal(nrow(compute_stats(df, character(0), "mean")), 0)
  expect_equal(nrow(compute_stats(df, "a", character(0))), 0)
})

test_that("stats_table compares the full data with the data after removals", {
  full <- prepare_data(data.frame(a = c(2, 4, 6, 100)))
  after <- full[1:3, ]
  t <- stats_table(full, after, "a", c("data_points", "mean", "max"))
  expect_equal(t$statistic, c("Data points", "Mean", "Max"))
  expect_equal(t$full_data, c(4, 28, 100))
  expect_equal(t$after_removals, c(3, 4, 6))
  expect_equal(t$change, c(-1, -24, -94))
  expect_equal(t$pct_change, c(-25, -24 / 28 * 100, -94))
})

test_that("without removals the after-removal columns are blank", {
  full <- prepare_data(data.frame(a = c(2, 4, 6)))
  t <- stats_table(full, full, "a", c("data_points", "mean"), removals_made = FALSE)
  expect_equal(t$full_data, c(3, 4))
  expect_true(all(is.na(t$after_removals)))
  expect_true(all(is.na(t$change)))
  expect_true(all(is.na(t$pct_change)))
})

test_that("percent change is blank when the full value is zero or missing", {
  # full mean is 0
  full <- prepare_data(data.frame(a = c(-1, 0, 1)))
  zero <- stats_table(full, full[2:3, ], "a", "mean")
  expect_equal(zero$change, 0.5)
  expect_true(is.na(zero$pct_change))

  # full skewness of constant values is NA
  flat <- prepare_data(data.frame(a = c(2, 2, 2, 9)))
  missing <- stats_table(flat[1:3, ], flat, "a", "skewness")
  expect_true(is.na(missing$full_data))
  expect_true(is.na(missing$pct_change))

  # negative full values: the change's sign is kept
  neg <- prepare_data(data.frame(a = c(-4, -2)))
  expect_equal(stats_table(neg, neg[2, ], "a", "mean")$pct_change, 100 / 3)
})

test_that("the display table rounds, adds separators and leaves blanks", {
  t <- data.frame(variable = "a", statistic = "Mean", full_data = 1234567.891,
                  after_removals = 0.000123456, change = NA_real_, pct_change = -12.3456)
  shown <- format_stats_table(t)
  expect_equal(names(shown), c("Variable", "Statistic", "Full data", "After removals",
                               "Change", "% change"))
  expect_equal(shown$`Full data`, "1,235,000")
  expect_equal(shown$`After removals`, "0.0001235")
  expect_equal(shown$Change, "")
  expect_equal(shown$`% change`, "-12.35%")
})
