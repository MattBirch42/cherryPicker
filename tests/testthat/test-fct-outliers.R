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
               "x: Hampel filter, window = 7, t = 3.5, ordered by t")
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
  # k = 0.5 keeps every fence inside the data, where it is drawn
  half <- function(v) rule_guides(d, new_rule("iqr", v, list(k = 0.5)))
  guides <- c(half("x"), half("y"), half("t"))
  shapes <- guide_shapes(guides, d, "x", "y")
  expect_length(shapes, 4)   # two lines each for x and y; t is not plotted
  expect_equal(shapes[[1]]$xref, "x")
  expect_equal(shapes[[3]]$yref, "y2")

  line <- rule_guides(d, new_rule("residuals", c("x", "y")))
  # the fitted line is drawn solid; its band runs past these data and is cut
  expect_equal(guide_shapes(line, d, "x", "y")[[1]]$line$dash, "solid")
  swapped <- guide_shapes(line, d, "y", "x")
  # x is on the y axis: the line starts at the lowest x, and is cut where it leaves the plot
  expect_equal(swapped[[1]]$y0, min(d$x))
  expect_lte(swapped[[1]]$y1, max(d$x))
  expect_length(guide_shapes(line, d, "x", "t"), 0)

  ellipse <- guide_shapes(rule_guides(d, new_rule("mahalanobis", c("x", "y"))), d, "x", "y")
  expect_match(ellipse[[1]]$path, "^M .* Z$")
})

test_that("view-only plots cannot select", {
  p <- make_marginal_scatter(d, "x", "y", selectable = FALSE,
                             shapes = guide_shapes(rule_guides(d, new_rule("iqr", "x", list(k = 0.5))), d, "x", "y"))
  built <- plotly::plotly_build(p)$x
  expect_equal(built$layout$dragmode, "zoom")
  expect_length(built$layout$shapes, 2)
  expect_true(all(c("select2d", "lasso2d") %in% unlist(built$config$modeBarButtonsToRemove)))
  expect_equal(plotly::plotly_build(make_marginal_scatter(d, "x", "y"))$x$layout$dragmode, "select")
})


# ---- added in 0.7.1 ----

# A direct version of Rosner's procedure, to check the fast one against
naive_esd <- function(x, alpha, r, side = "both") {
  flags <- rep(FALSE, length(x))
  rest_at <- which(!is.na(x))
  removed <- integer(0)
  exceeds <- logical(0)
  for (i in seq_len(min(r, length(rest_at) - 2))) {
    rest <- x[rest_at]
    m <- length(rest)
    dev <- switch(side, both = abs(rest - mean(rest)), high = rest - mean(rest), low = mean(rest) - rest)
    j <- which.max(dev)
    t <- qt(if (side == "both") 1 - alpha / (2 * m) else 1 - alpha / m, m - 2)
    exceeds[i] <- dev[j] / sd(rest) > (m - 1) * t / sqrt((m - 2 + t^2) * m)
    removed[i] <- rest_at[j]
    rest_at <- rest_at[-j]
  }
  k <- if (any(exceeds)) max(which(exceeds)) else 0
  flags[removed[seq_len(k)]] <- TRUE
  flags
}

test_that("the fast ESD test gives the same answer as Rosner's procedure", {
  set.seed(11)
  for (i in 1:20) {
    x <- c(rnorm(80, sd = runif(1, 0.5, 3)), rnorm(sample(0:6, 1), mean = 8), rexp(5) * 6)
    x[sample(length(x), 3)] <- NA
    for (side in c("both", "high", "low")) {
      expect_equal(esd_flags(x, 0.05, 15, side), naive_esd(x, 0.05, 15, side),
                   label = paste("data set", i, side))
    }
  }
  expect_false(any(esd_flags(rep(4, 20), 0.05, 5)))   # no spread
})

test_that("ESD stays fast when testing for thousands of outliers", {
  skip_on_cran()
  x <- c(rnorm(100000), rnorm(500, mean = 10))
  took <- system.time(flags <- esd_flags(x, 0.05, 5000))[["elapsed"]]
  expect_lt(took, 2)
  expect_gte(sum(flags), 490)
})

test_that("the Hampel filter can be ordered by dates, and by a column with ties", {
  x <- sin(seq(0, 6, length.out = 40))
  x[20] <- 6
  dates <- as.Date("2024-01-01") + 0:39
  shuffle <- sample(40)
  expect_equal(shuffle[hampel_flags(x[shuffle], dates[shuffle], 4, 3)], 20)
  expect_equal(which(rule_flags(prepare_data(data.frame(x = x, when = dates)),
                                new_rule("hampel", "x", order = "when"))), 20)
  tied <- rep(1:20, each = 2)   # two rows per order value
  expect_equal(which(hampel_flags(x, tied, 4, 3)), 20)
})

test_that("two-variable tests and their guides skip rows missing x or y", {
  set.seed(5)
  x <- c(rnorm(50), 1.5, NA, 2)
  y <- c(x[1:50] + rnorm(50, sd = 0.1), -1.5, 3, NA)
  dd <- prepare_data(data.frame(x = x, y = y))
  for (test in c("residuals", "mahalanobis")) {
    flags <- rule_flags(dd, new_rule(test, c("x", "y")))
    expect_false(any(flags[52:53]), label = test)
    expect_true(flags[51], label = test)
    expect_length(guide_shapes(rule_guides(dd, new_rule(test, c("x", "y"))), dd, "x", "y"),
                  if (test == "residuals") 3 else 1)
  }
})

test_that("guides are clipped to the plotted data", {
  dd <- prepare_data(data.frame(x = 1:100, y = (1:100) / 10))
  box <- list(x = padded_range(dd$x), y = padded_range(dd$y))
  expect_equal(box$x, c(1 - 4.95, 100 + 4.95))

  # cut-offs beyond the data are not drawn
  far <- rule_guides(dd, new_rule("bounds", "x", list(min = -1e6, max = 50)))
  shapes <- guide_shapes(far, dd, "x", "y")
  expect_length(shapes, 1)
  expect_equal(shapes[[1]]$x0, 50)

  within <- function(s) {
    xs <- c(s$x0, s$x1); ys <- c(s$y0, s$y1)
    all(xs >= box$x[1] - 1e-9 & xs <= box$x[2] + 1e-9 & ys >= box$y[1] - 1e-9 & ys <= box$y[2] + 1e-9)
  }
  # a regression band far wider than the data is cut at the edges, or left out
  wide <- list(list(kind = "line", x = "x", y = "y", intercept = 0, slope = 0.1, band = 1000))
  lines <- guide_shapes(wide, dd, "x", "y")
  expect_length(lines, 1)   # only the fitted line itself is inside
  expect_true(all(vapply(lines, within, logical(1))))
  steep <- list(list(kind = "line", x = "x", y = "y", intercept = 0, slope = 5, band = 0))
  expect_true(within(guide_shapes(steep, dd, "x", "y")[[1]]))

  # an ellipse is flattened against the edges
  big <- list(list(kind = "ellipse", x = "x", y = "y", px = c(-1e5, 1e5, 0), py = c(0, 0, 1e5)))
  path <- guide_shapes(big, dd, "x", "y")[[1]]$path
  numbers <- as.numeric(unlist(regmatches(path, gregexpr("-?[0-9.]+(e[+-]?[0-9]+)?", path))))
  expect_true(all(abs(numbers) <= max(abs(unlist(box)))))

  # an axis of text cannot clip: cut-offs on the other axis are still drawn
  text_axis <- prepare_data(data.frame(x = 1:10, g = letters[1:10]))
  expect_length(guide_shapes(rule_guides(text_axis, new_rule("iqr", "x", list(k = 0))), text_axis, "x", "g"), 2)
})

test_that("segments are clipped to a box", {
  box <- list(x = c(0, 10), y = c(0, 10))
  expect_equal(clip_segment(c(-10, 20), c(5, 5), box), c(0, 5, 10, 5))
  expect_equal(clip_segment(c(2, 3), c(2, 3), box), c(2, 2, 3, 3))
  expect_null(clip_segment(c(-5, 20), c(20, 30), box))
  expect_equal(clip_segment(c(-10, 20), c(-10, 20), box), c(0, 0, 10, 10))
})

test_that("selected and flagged points are red crosses", {
  built <- plotly::plotly_build(make_marginal_scatter(d, "x", "y", highlight_ids = 1:3))$x
  marker <- built$data[[HIGHLIGHT_TRACE + 1]]$marker
  expect_equal(marker$symbol, "x")
  expect_equal(marker$color, "red")
})

test_that("removal records say the round and the rules that flagged each row", {
  rules <- list(new_rule("iqr", "x"), new_rule("bounds", "x", list(min = 0, max = 1)))
  rec <- flag_record(list(ids = c(4L, 9L), by = c("1", "1, 2")), rules, 2)
  expect_equal(rec[[ROW_ID]], c(4L, 9L))
  expect_equal(rec$Round, c(2L, 2L))
  expect_equal(rec$`Flagged by`, c("x: IQR fences (Tukey), k = 1.5",
                                   "x: IQR fences (Tukey), k = 1.5; x: Fixed bounds, min = 0, max = 1"))
  expect_equal(nrow(flag_record(list(), list(), 1)), 0)
})

test_that("rules that silently flag everything or nothing are explained", {
  counts <- prepare_data(data.frame(n = c(rep(0, 16), 2, 3, 8, 40), few = c(1:5, rep(NA, 15)),
                                    same = 7))
  expect_equal(rule_warning(counts, new_rule("iqr", "n")),
               "80% of the n values are 0, so the IQR is 0 and every other value is flagged.")
  expect_equal(sum(rule_flags(counts, new_rule("iqr", "n"))), 4)   # what the warning says
  expect_equal(rule_warning(counts, new_rule("mad", "n")),
               "80% of the n values are 0, so the MAD is 0 and this test flags nothing.")
  expect_equal(rule_warning(counts, new_rule("zscore", "few")),
               "With 5 few values, no z-score can exceed 3, so this test flags nothing.")
  expect_null(rule_warning(counts, new_rule("zscore", "few", list(z = 1.5))))
  expect_match(rule_warning(counts, new_rule("zscore", "same")), "no spread")
  expect_match(rule_warning(counts, new_rule("residuals", c("same", "n"))), "need at least 3 rows")
  expect_match(rule_warning(counts, new_rule("mahalanobis", c("n", "same"))), "need at least 3 rows")
  expect_match(rule_warning(prepare_data(data.frame(x = c(1, 2, NA))), new_rule("esd", "x")),
               "at least 3 values")
  expect_null(rule_warning(d, new_rule("iqr", "x")))
  expect_null(rule_warning(d, new_rule("percentile", "x")))
  expect_null(rule_warning(d, new_rule("iqr", "zz")))
})

test_that("the z-score limit in small data is real", {
  # the most extreme value possible: one value away from n - 1 equal ones
  for (n in c(5, 10, 11)) {
    x <- c(rep(0, n - 1), 1)
    expect_equal(max(abs(x - mean(x)) / sd(x)), (n - 1) / sqrt(n))
  }
  expect_lt((10 - 1) / sqrt(10), 3)
})

test_that("every test except fixed bounds has a caution", {
  for (t in outlier_tests()) {
    if (t$id == "bounds") expect_null(t$caution) else expect_type(t$caution, "character")
  }
})

test_that("the Hampel defaults do not flag plain noise", {
  set.seed(8)
  noise <- prepare_data(data.frame(t = 1:500, x = rnorm(500)))
  flagged <- sum(rule_flags(noise, new_rule("hampel", "x", order = "t")))
  expect_lte(flagged, 5)   # about 1%, against about 7% with 5 neighbours and 3
})