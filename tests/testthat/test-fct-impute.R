df <- prepare_data(data.frame(
  t = 1:10,
  g = rep(c("a", "b"), 5),
  x = c(2, 4, 6, 8, 10, 12, 14, 16, 18, 100),
  y = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10),
  stringsAsFactors = FALSE
))

impute_one <- function(method, removed, var = "x", ..., data = df) {
  impute_data(data, removed, list(new_recipe(var, method, ...)))$details
}

test_that("every method in the registry is well formed and offered", {
  methods <- impute_methods()
  ids <- vapply(methods, `[[`, character(1), "id")
  expect_false(anyDuplicated(ids) > 0)
  expect_setequal(unname(impute_method_choices()), ids)
  for (m in methods) expect_true(is.function(m$fun) && nzchar(m$description))
  expect_error(get_impute_method("nope"), "Unknown imputation method")
})

test_that("recipes check their settings and describe themselves", {
  expect_error(new_recipe("x", "group_mean"), "grouping column")
  expect_error(new_recipe("x", "regression", predictors = "x"), "predictor")
  expect_error(new_recipe("x", "interpolate"), "column to order by")
  expect_error(new_recipe("x", "locf", order = "x"), "column to order by")

  r <- new_recipe("x", "mean", groups = "g", order = "t")
  expect_null(r$groups)
  expect_null(r$order)
  expect_equal(describe_recipe(new_recipe("x", "group_mean", groups = c("g", "x"))), "Grouped mean by g")
  expect_equal(describe_recipe(new_recipe("x", "regression", predictors = "y")), "Linear regression on y")
  expect_equal(describe_recipe(new_recipe("x", "interpolate", order = "t")), "Linear interpolation by t")
  expect_equal(describe_recipe(new_recipe("x", "hot_deck", seed = 7)), "Random draw (hot deck) (seed 7)")
  expect_equal(describe_recipe(new_recipe("x", "hot_deck", groups = "g", seed = NA)),
               "Random draw (hot deck) within g (seed 1)")
})

test_that("mean and median learn from the kept rows only", {
  d <- impute_one("mean", c(2, 10))
  kept <- df$x[-c(2, 10)]
  expect_equal(d$imputed, rep(mean(kept), 2))
  expect_equal(d$original, c(4, 100))
  expect_equal(d$row_id, c(2, 10))
  expect_match(d$note[1], "Mean of 8 kept rows")
  expect_equal(impute_one("median", c(2, 10))$imputed, rep(median(kept), 2))
})

test_that("grouped means use each row's group, falling back to the overall mean", {
  d <- impute_one("group_mean", c(1, 2), groups = "g")
  # group a (odd t): 6, 10, 14, 18 ; group b (even t): 8, 12, 16, 100
  expect_equal(d$imputed, c(mean(c(6, 10, 14, 18)), mean(c(8, 12, 16, 100))))
  expect_match(d$note[1], "g = a")
  expect_false(any(d$fallback))
  expect_equal(impute_one("group_median", 2, groups = "g")$imputed, median(c(8, 12, 16, 100)))

  # every "b" row removed: no kept rows in that group
  b_rows <- df$.row_uid[df$g == "b"]
  d <- impute_one("group_mean", b_rows, groups = "g")
  expect_true(all(d$fallback))
  expect_equal(d$imputed, rep(mean(df$x[df$g == "a"]), 5))
  expect_match(d$note[1], "No kept rows with g = b: overall mean used")
})

test_that("regression predicts from predictors, with fallbacks", {
  # without row 10's outlier, x = 2y exactly
  d <- impute_one("regression", c(3, 4), predictors = "y", data = df[1:9, ])
  expect_equal(d$imputed, c(6, 8), tolerance = 1e-8)
  expect_match(d$note[1], "Linear regression on y")

  # a missing predictor falls back to the mean for that row
  with_na <- df
  with_na$y[4] <- NA
  d <- impute_one("regression", c(3, 4), predictors = "y", data = with_na)
  expect_equal(d$fallback, c(FALSE, TRUE))
  expect_equal(d$imputed[2], mean(with_na$x[-c(3, 4)]))

  # too few kept rows to fit
  d <- impute_one("regression", 1:9, predictors = "y")
  expect_true(all(d$fallback))
  expect_match(d$note[1], "Too few kept rows")

  # non-numeric predictors cannot be used
  expect_true(all(impute_one("regression", 3, predictors = "g")$fallback))
})

test_that("interpolation draws a line between the neighbours in order", {
  d <- impute_one("interpolate", c(4, 5), order = "t")
  expect_equal(d$imputed, c(8, 10))  # between rows 3 (6) and 6 (12)
  expect_equal(d$note, c("Between rows 3 and 6", "Between rows 3 and 6"))

  # before the first or after the last kept value: the nearest is used
  d <- impute_one("interpolate", c(1, 10), order = "t")
  expect_equal(d$imputed, c(4, 18))
  expect_true(all(d$fallback))

  # dates order too
  dated <- df
  dated$t <- as.Date("2024-01-01") + c(0, 1, 2, 3, 4, 5, 6, 7, 8, 9)
  expect_equal(impute_one("interpolate", 4, order = "t", data = dated)$imputed, 8)

  # a kept row at the same position is used directly
  tied <- df
  tied$t[5] <- 4
  expect_equal(impute_one("interpolate", 4, order = "t", data = tied)$imputed, 10)
})

test_that("values are carried forward or back in order", {
  d <- impute_one("locf", c(4, 5), order = "t")
  expect_equal(d$imputed, c(6, 6))
  expect_match(d$note[1], "Carried forward from row 3")
  d <- impute_one("nocb", c(4, 5), order = "t")
  expect_equal(d$imputed, c(12, 12))
  expect_match(d$note[1], "Carried back from row 6")

  expect_true(impute_one("locf", 1, order = "t")$fallback)
  expect_equal(impute_one("locf", 1, order = "t")$imputed, 4)
  expect_true(impute_one("nocb", 10, order = "t")$fallback)

  # a target without an order value gets the mean
  no_t <- df
  no_t$t[4] <- NA
  d <- impute_one("locf", 4, order = "t", data = no_t)
  expect_true(d$fallback)
  expect_match(d$note, "No t value")
})

test_that("random draws copy kept values, repeatably, within groups when asked", {
  a <- impute_one("hot_deck", c(1, 2, 3), seed = 5)
  b <- impute_one("hot_deck", c(1, 2, 3), seed = 5)
  expect_equal(a, b)
  expect_true(all(a$imputed %in% df$x[-(1:3)]))
  expect_match(a$note[1], "Copied from row")

  d <- impute_one("hot_deck", c(1, 2), groups = "g", seed = 3)
  expect_true(d$imputed[1] %in% df$x[df$g == "a"][-1])
  expect_true(d$imputed[2] %in% df$x[df$g == "b"][-1])

  # the session's random numbers are left alone
  set.seed(99)
  expected <- runif(1)
  set.seed(99)
  impute_one("hot_deck", 1, seed = 1)
  expect_equal(runif(1), expected)
})

test_that("no kept values gives NA, flagged", {
  d <- impute_one("mean", df$.row_uid)
  expect_true(all(is.na(d$imputed)))
  expect_true(all(d$fallback))
})

test_that("impute_data returns kept rows plus filled-in removed rows", {
  recipes <- list(new_recipe("x", "mean"), new_recipe("y", "nocb", order = "t"))
  res <- impute_data(df, c(2, 5), recipes)
  expect_equal(res$data$.row_uid, 1:10)
  expect_equal(res$data$x[c(2, 5)], rep(mean(df$x[-c(2, 5)]), 2))
  expect_equal(res$data$y[c(2, 5)], c(3, 6))
  # other columns of the removed rows keep their values
  expect_equal(res$data$g, df$g)
  expect_equal(res$data$x[-c(2, 5)], df$x[-c(2, 5)])
  expect_equal(nrow(res$details), 4)

  # nothing removed, or no recipes: just the kept rows
  expect_equal(nrow(impute_data(df, NULL, recipes)$details), 0)
  only_kept <- impute_data(df, c(2, 5), list())
  expect_equal(only_kept$data$.row_uid, setdiff(1:10, c(2, 5)))

  # recipes for columns that no longer exist are ignored
  gone <- impute_data(df, 2, list(new_recipe("missing_col", "mean")))
  expect_length(gone$recipes, 0)
})

test_that("accuracy compares imputed values with the originals", {
  res <- impute_data(df, c(2, 10), list(new_recipe("x", "mean")))
  acc <- imputation_accuracy(res)
  m <- mean(df$x[-c(2, 10)])
  expect_equal(acc$variable, "x")
  expect_equal(acc$method, "Mean")
  expect_equal(acc$imputed, 2)
  expect_equal(acc$mae, mean(abs(c(m - 4, m - 100))))
  expect_equal(acc$bias, mean(c(m - 4, m - 100)))
  expect_equal(acc$fallbacks, 0)
  expect_equal(nrow(imputation_accuracy(impute_data(df, 2, list()))), 0)

  # missing originals are left out of the errors
  na_x <- df
  na_x$x[2] <- NA
  acc <- imputation_accuracy(impute_data(na_x, 2, list(new_recipe("x", "mean"))))
  expect_true(is.na(acc$mae))
})

test_that("exports flag imputed values beside their columns", {
  res <- impute_data(df, c(2, 5), list(new_recipe("x", "mean")))
  flagged <- add_imputed_flags(res)
  expect_equal(names(flagged), c("t", "g", "x", "x_imputed", "y", ".row_uid"))
  expect_equal(which(flagged$x_imputed), c(2, 5))

  clash <- df
  clash$x_imputed <- 1
  res <- impute_data(clash, 2, list(new_recipe("x", "mean")))
  expect_true("x_imputed_1" %in% names(add_imputed_flags(res)))
})

test_that("plot data splits kept and imputed points, with shared bins", {
  res <- impute_data(df, c(2, 5), list(new_recipe("x", "mean")))
  pd <- imputation_plot_data(res, "x", "y")
  expect_equal(pd$kept$.row_uid, setdiff(1:10, c(2, 5)))
  expect_equal(pd$imputed$.row_uid, c(2, 5))
  expect_equal(pd$bins$y$size, 0.5)

  # imputed only on another variable: not shown on these axes
  pd <- imputation_plot_data(res, "t", "y")
  expect_equal(nrow(pd$imputed), 0)
  expect_equal(nrow(pd$kept), 8)

  expect_null(histogram_bins(letters))
  expect_null(histogram_bins(c(NA_real_, NA_real_)))
  expect_equal(histogram_bins(c(3, 3)), list(start = 2.5, end = 3.5, size = 1))
  b <- histogram_bins(c(0.3, 97))
  expect_lte(b$start, 0.3)
  expect_gt(b$end, 97)
})

test_that("the imputation plot has grey and blue points and stacked bars, without selecting", {
  res <- impute_data(df, c(2, 5), list(new_recipe("x", "mean")))
  p <- make_imputation_scatter(imputation_plot_data(res, "x", "y"), "x", "y", source = "s")
  built <- plotly::plotly_build(p)$x
  types <- vapply(built$data, `[[`, character(1), "type")
  expect_equal(types[unlist(IMPUTE_TRACES) + 1], c("histogram", "histogram", "scattergl",
                                                   "scattergl", "histogram", "histogram"))
  expect_equal(built$data[[IMPUTE_TRACES$imputed + 1]]$marker$color, IMPUTED_COLOUR)
  expect_equal(as.numeric(built$data[[IMPUTE_TRACES$imputed + 1]]$customdata), c(2, 5))
  expect_equal(built$layout$barmode, "stack")
  expect_equal(built$layout$dragmode, "zoom")
  expect_true("plotly_hover" %in% p$x$shinyEvents)
  expect_true(all(c("select2d", "lasso2d") %in% built$config$modeBarButtonsToRemove))
  # plotly's own hover labels are off on every trace (repeated per point)
  for (t in built$data[unlist(IMPUTE_TRACES) + 1]) expect_true(all(t$hoverinfo == "none"))
})

test_that("every method stays fast with tens of thousands of removed rows", {
  skip_on_cran()
  set.seed(1)
  n <- 100000
  big <- prepare_data(data.frame(
    t = seq_len(n), g = sample(letters, n, replace = TRUE),
    x = rnorm(n), y = rnorm(n), stringsAsFactors = FALSE
  ))
  removed <- sample(n, 50000)
  for (m in impute_methods()) {
    recipe <- new_recipe("x", m$id, groups = "g", predictors = "y", order = "t", seed = 1)
    took <- system.time(res <- impute_data(big, removed, list(recipe)))[["elapsed"]]
    expect_equal(nrow(res$details), 50000)
    # about 0.1 to 1.5 seconds each on a laptop; the limit leaves room for slow machines
    expect_lt(took, 3, label = paste(m$label, "seconds"))
  }
})

test_that("text, factor, logical and date columns can be imputed by copying methods", {
  d <- prepare_data(data.frame(
    t = 1:8,
    g = c("a", "a", "a", "b", "b", "b", "b", "a"),
    colour = c("red", "red", "blue", "green", "green", "blue", "green", "red"),
    size = factor(c("S", "M", "M", "L", "L", "M", "L", "S"), levels = c("S", "M", "L")),
    ok = c(TRUE, TRUE, FALSE, TRUE, FALSE, FALSE, FALSE, TRUE),
    day = as.Date("2024-01-01") + c(0, 1, 1, 3, 4, 5, 5, 5),
    stringsAsFactors = FALSE
  ))
  removed <- c(2, 6)

  res <- impute_data(d, removed, list(
    new_recipe("colour", "mode"),
    new_recipe("size", "mode", groups = "g"),
    new_recipe("ok", "locf", order = "t"),
    new_recipe("day", "nocb", order = "t")
  ))
  out <- res$data
  # types are kept
  expect_type(out$colour, "character")
  expect_equal(levels(out$size), c("S", "M", "L"))
  expect_type(out$ok, "logical")
  expect_s3_class(out$day, "Date")
  # most common kept colour: red and green tie on 2 each; sorted first wins
  expect_equal(out$colour[c(2, 6)], c("green", "green"))
  # most common size within the group (a: S, M, S -> S; b: L, L, L -> L)
  expect_equal(as.character(out$size[c(2, 6)]), c("S", "L"))
  expect_equal(out$ok[c(2, 6)], c(TRUE, FALSE))      # from rows 1 and 5
  expect_equal(out$day[c(2, 6)], as.Date(c("2024-01-02", "2024-01-06")))  # rows 3 and 7

  det <- res$details[res$details$variable == "colour", ]
  expect_equal(det$original_label, c("red", "blue"))
  expect_equal(det$imputed_label, c("green", "green"))
  expect_true(all(is.na(det$imputed)))

  acc <- imputation_accuracy(res)
  expect_equal(acc$matched[acc$variable == "colour"], 0)
  # both removed sizes were "M": S and L are both wrong
  expect_equal(acc$matched[acc$variable == "size"], 0)
  expect_true(is.na(acc$mae[acc$variable == "colour"]))

  # random draws copy text too, and the mode works for numbers
  hd <- impute_data(d, removed, list(new_recipe("colour", "hot_deck", seed = 2)))
  expect_true(all(hd$data$colour[removed] %in% d$colour[-removed]))
  num <- impute_data(prepare_data(data.frame(x = c(1L, 2L, 2L, 3L, 9L))), 5,
                     list(new_recipe("x", "mode")))
  expect_identical(num$data$x[5], 2L)

  # numeric-only methods are refused for text, and skipped if forced
  expect_error(check_recipe_types(list(new_recipe("colour", "mean")), d), "needs a numeric column")
  expect_silent(check_recipe_types(list(new_recipe("colour", "mode")), d))
  expect_length(impute_data(d, removed, list(new_recipe("colour", "mean")))$recipes, 0)
})

test_that("a regression on an imputed predictor is flagged", {
  recipes <- list(x = new_recipe("x", "regression", predictors = c("y", "t")),
                  y = new_recipe("y", "mean"))
  expect_match(recipe_warnings(recipes), "regression for x uses the original values of y, which is also imputed")
  expect_length(recipe_warnings(recipes["x"]), 0)
  both <- list(x = new_recipe("x", "regression", predictors = c("y", "t")),
               y = new_recipe("y", "mean"), t = new_recipe("t", "mean"))
  expect_match(recipe_warnings(both), "y, t, which are also imputed")
})