df <- prepare_data(data.frame(x = 1:20, y = (1:20)^2))

test_that("the plot carries its source and registered selection events", {
  p <- make_marginal_scatter(df, "x", "y", source = "my-plot")
  expect_s3_class(p, "plotly")
  expect_equal(p$x$source, "my-plot")
  expect_true(all(c("plotly_click", "plotly_selected") %in% p$x$shinyEvents))
})

test_that("box select is the default drag mode, with lasso available", {
  built <- plotly::plotly_build(make_marginal_scatter(df, "x", "y"))$x
  expect_equal(built$layout$dragmode, "select")
  expect_equal(built$config$modeBarButtonsToAdd[1:2], c("select2d", "lasso2d"))
})

test_that("selected rows are drawn as an extra red trace", {
  count_red <- function(p) {
    built <- plotly::plotly_build(p)$x$data
    sum(vapply(built, function(t) identical(t$marker$color, "red"), logical(1)))
  }
  expect_equal(count_red(make_marginal_scatter(df, "x", "y")), 0)
  expect_equal(count_red(make_marginal_scatter(df, "x", "y", highlight_ids = c(1, 5))), 1)
  # ids not in the data are ignored
  expect_equal(count_red(make_marginal_scatter(df, "x", "y", highlight_ids = 99)), 0)
})

test_that("points carry their row ids for selection events", {
  built <- plotly::plotly_build(make_marginal_scatter(df, "x", "y"))$x$data
  scatter <- Filter(function(t) identical(t$type, "scattergl"), built)[[1]]
  expect_equal(as.numeric(scatter$customdata), df[[ROW_ID]])
})
