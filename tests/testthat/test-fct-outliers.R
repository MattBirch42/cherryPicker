# ---- cut-offs ----

test_that("IQR fences match Tukey's rule", {
  # Q1 = 2.75, Q3 = 6.25, IQR = 3.5
  expect_equal(iqr_cutoffs(1:8, 1.5), c(2.75 - 5.25, 6.25 + 5.25))
  expect_equal(iqr_cutoffs(1:8, 3), c(2.75 - 10.5, 6.25 + 10.5))
  expect_null(iqr_cutoffs(c(NA, NA), 1.5))
})

test_that("robust z cut-offs use the median and MAD", {
  # median 3, MAD = median(2, 1, 0, 1, 97) = 1
  expect_equal(mad_cutoffs(c(1, 2, 3, 4, 100), 3.5), 3 + c(-1, 1) * 3.5 / 0.6745)
  expect_null(mad_cutoffs(c(5, 5, 5, 9), 3.5))   # MAD 0
})

test_that("z cut-offs use the mean and standard deviation", {
  v <- c(1, 2, 3, 4, 10)
  expect_equal(z_cutoffs(v, 2), mean(v) + c(-2, 2) * sd(v))
  expect_null(z_cutoffs(c(3, 3, 3), 3))
  expect_null(z_cutoffs(1, 3))
})

test_that("the Statistics tab's outlier counts use the same cut-offs", {
  v <- c(1:20, 60, -40)
  expect_equal(count_iqr_outliers(v), sum(outside_cutoffs(v, iqr_cutoffs(v, 1.5))))
  expect_equal(count_mad_outliers(v), sum(outside_cutoffs(v, mad_cutoffs(v, 3.5))))
  expect_equal(count_z_outliers(c(rep(0, 30), 10)), 1)
  expect_true(is.na(count_mad_outliers(c(5, 5, 5, 9))))
})

test_that("cut-offs flag one or both sides and never missing values", {
  v <- c(-10, 0, NA, 10)
  expect_equal(outside_cutoffs(v, c(-5, 5)), c(TRUE, FALSE, FALSE, TRUE))
  expect_equal(outside_cutoffs(v, c(-5, 5), "high"), c(FALSE, FALSE, FALSE, TRUE))
  expect_equal(outside_cutoffs(v, c(-5, 5), "low"), c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(outside_cutoffs(v, NULL), rep(FALSE, 4))
})

# ---- the tests ----

set.seed(3)
base <- rnorm(60)

test_that("the generalised ESD test finds several outliers, even masked ones", {
  x <- c(base, 9, 9.2)   # two similar outliers would mask each other in Grubbs' test
  expect_equal(which(esd_flags(x, 0.05, 5)), 61:62)
  expect_equal(which(esd_flags(x, 0.05, 1)), 62)
  expect_equal(which(esd_flags(c(x, -9), 0.05, 5, side = "low")), 63)
  expect_false(any(esd_flags(base, 0.05, 5)))
  expect_false(any(esd_flags(c(1, 2), 0.05, 5)))   # too few values
  expect_equal(which(esd_flags(c(NA, x), 0.05, 5)), 62:63)
})

test_that("the Hampel filter flags spikes in the order of a column", {
  x <- sin(seq(0, 6, length.out = 60))
  x[30] <- 5
  shuffle <- sample(60)
  flags <- hampel_flags(x[shuffle], order_by = seq_len(60)[shuffle], window = 5, t = 3)
  expect_equal(shuffle[flags], 30)
  expect_false(any(hampel_flags(x, seq_len(60), 5, 3, side = "low")))
  expect_false(any(hampel_flags(c(1, 2), 1:2, 5, 3)))
})

test_that("regression residuals flag points off the line, on either side", {
  x <- 1:50
  y <- 2 * x + base[1:50] / 5
  y[25] <- y[25] + 15
  y[40] <- y[40] - 15
  expect_equal(which(residual_flags(x, y, 3)), c(25, 40))
  expect_equal(which(residual_flags(x, y, 3, "high")), 25)
  expect_equal(which(residual_flags(x, y, 3, "low")), 40)
  expect_false(any(residual_flags(rep(1, 5), 1:5, 3)))   # x has no spread
})

test_that("Mahalanobis distance flags points off the x-y pattern", {
  x <- base
  y <- x + rnorm(60, sd = 0.1)
  x <- c(x, 1.5)
  y <- c(y, -1.5)   # normal on each axis alone, far from the pattern
  flags <- mahalanobis_flags(x, y, 0.999)
  expect_equal(which(flags), 61)
  expect_false(any(outside_cutoffs(x, iqr_cutoffs(x, 1.5)) & seq_along(x) == 61))
  m <- cbind(x, y)
  expect_equal(flags, unname(stats::mahalanobis(m, colMeans(m), cov(m)) > qchisq(0.999, 2)))
  expect_false(any(mahalanobis_flags(1:10, 2 * (1:10), 0.99)))   # a perfect line: no spread across
})

# ---- rules ----

d <- prepare_data(data.frame(t = 1:62, x = c(base, 9, 9.2), y = c(base, 0, 0), g = "a"))

test_that("rules fill in defaults, including from the data", {
  r <- new_rule("iqr", "x")
  expect_s3_class(r, "cherry_rule")
  expect_equal(r$params, list(k = 1.5))
  b <- new_rule("bounds", "x", data = d)
  expect_equal(b$params, list(min = min(d$x), max = max(d$x)))
  expect_equal(new_rule("bounds", "x", list(min = 0, max = NA), data = d)$params$max, max(d$x))
  expect_equal(new_rule("mahalanobis", c("x", "y"), side = "high")$side, "both")   # not sided
  expect_null(new_rule("iqr", "x", order = "t")$order)
})

test_that("rules refuse impossible settings", {
  expect_error(new_rule("nope", "x"), "Unknown outlier test")
  expect_error(new_rule("iqr", c("x", "y")), "needs one variable")
  expect_error(new_rule("residuals", "x"), "needs two variables")
  expect_error(new_rule("residuals", c("x", "x")), "two different")
  expect_error(new_rule("hampel", "x"), "column to order by")
  expect_error(new_rule("percentile", "x", list(lower = 90, upper = 10)), "lower percentile")
  expect_error(new_rule("bounds", "x", list(min = 5, max = 1)), "minimum")
  expect_error(new_rule("bounds", "x"), "needs a value")
  expect_error(new_rule("iqr", "x", side = "up"))
})

test_that("rules describe themselves", {
  expect_equal(describe_rule(new_rule("iqr", "x")), "x: IQR fences (Tukey), k = 1.5")
  expect_equal(describe_rule(new_rule("zscore", "x", list(z = 2.5), side = "high")),
               "x: z-score, z = 2.5, high only")
  expect_equal(describe_rule(new_rule("residuals", c("x", "y"), side = "low")),
               "y on x: Regression residuals, z = 3, below only")
  expect_equal(describe_rule(new_rule("hampel", "x", order = "t")),
               "x: Hampel filter, window = 5, t = 3, ordered by t")
  expect_match(describe_rule(new_rule("esd", "x")), "max outliers = 10")
})

test_that("rules combine by any or all, and say which rules flag a row", {
  rules <- list(new_rule("bounds", "x", list(min = -100, max = 9.1)),   # row 62
                new_rule("esd", "x"))                                    # rows 61, 62
  any <- flag_rules(d, rules, "any")
  expect_equal(any$ids, 61:62)
  expect_equal(any$counts, c(1, 2))
  expect_equal(any$by, c("2", "1, 2"))
  all <- flag_rules(d, rules, "all")
  expect_equal(all$ids, 62)
  expect_equal(all$by, "1, 2")
  expect_null(flag_rules(d, list())$ids)
  expect_null(flag_rules(d[0, ], rules)$ids)
})

test_that("rules on missing or non-numeric columns flag nothing", {
  expect_false(any(rule_flags(d[c("t", ROW_ID)], new_rule("iqr", "x"))))
  expect_false(any(rule_flags(d, new_rule("iqr", "g"))))
  expect_error(check_rule_columns(list(new_rule("iqr", "zz")), d), "zz, which is not in the data")
  expect_error(check_rule_columns(list(new_rule("iqr", "g")), d), "g is not")
  expect_silent(check_rule_columns(list(new_rule("iqr", "x")), d))
})

test_that("every test runs quickly on large data", {
  skip_on_cran()
  n <- 100000
  big <- prepare_data(data.frame(t = seq_len(n), x = rnorm(n), y = rnorm(n)))
  for (t in outlier_tests()) {
    r <- new_rule(t$id, if (t$n_vars == 2) c("x", "y") else "x", order = "t", data = big)
    took <- system.time(rule_flags(big, r))[["elapsed"]]
    expect_lt(took, 3, label = paste(t$label, "seconds"))
  }
})

# ---- guides ----

test_that("guides draw cut-offs, the regression band and the ellipse", {
  iqr <- rule_guides(d, new_rule("iqr", "x"))
  expect_equal(iqr[[1]]$values, iqr_cutoffs(d$x, 1.5))
  expect_length(rule_guides(d, new_rule("iqr", "x", side = "high"))[[1]]$values, 1)
  expect_length(rule_guides(d, new_rule("esd", "x")), 0)
  expect_length(rule_guides(d, new_rule("iqr", "zz")), 0)

  line <- rule_guides(d, new_rule("residuals", c("x", "y")))[[1]]
  expect_equal(c(line$intercept, line$slope), unname(coef(lm(y ~ x, d))))

  ellipse <- rule_guides(d, new_rule("mahalanobis", c("x", "y"), list(p = 0.9)))[[1]]
  pts <- cbind(ellipse$px, ellipse$py)
  m <- cbind(d$x, d$y)
  # every point of the outline is exactly at the cut-off distance
  expect_equal(unname(stats::mahalanobis(pts, colMeans(m), cov(m))), rep(qchisq(0.9, 2), 73))
})

test_that("guide shapes follow the plotted axes", {
  guides <- c(rule_guides(d, new_rule("iqr", "x")), rule_guides(d, new_rule("iqr", "y")),
              rule_guides(d, new_rule("iqr", "t")))
  shapes <- guide_shapes(guides, d, "x", "y")
  expect_length(shapes, 4)   # two lines each for x and y; t is not plotted
  expect_equal(shapes[[1]]$xref, "x")
  expect_equal(shapes[[3]]$yref, "y2")

  line <- rule_guides(d, new_rule("residuals", c("x", "y")))
  expect_length(guide_shapes(line, d, "x", "y"), 3)
  swapped <- guide_shapes(line, d, "y", "x")
  expect_equal(c(swapped[[1]]$y0, swapped[[1]]$y1), range(d$x))   # x is on the y axis
  expect_length(guide_shapes(line, d, "x", "t"), 0)

  ellipse <- guide_shapes(rule_guides(d, new_rule("mahalanobis", c("x", "y"))), d, "x", "y")
  expect_match(ellipse[[1]]$path, "^M .* Z$")
})

test_that("view-only plots cannot select", {
  p <- make_marginal_scatter(d, "x", "y", selectable = FALSE,
                             shapes = guide_shapes(rule_guides(d, new_rule("iqr", "x")), d, "x", "y"))
  built <- plotly::plotly_build(p)$x
  expect_equal(built$layout$dragmode, "zoom")
  expect_length(built$layout$shapes, 2)
  expect_true(all(c("select2d", "lasso2d") %in% unlist(built$config$modeBarButtonsToRemove)))
  expect_equal(plotly::plotly_build(make_marginal_scatter(d, "x", "y"))$x$layout$dragmode, "select")
})
