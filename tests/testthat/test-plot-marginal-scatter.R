df <- prepare_data(data.frame(x = 1:20, y = (1:20)^2))

built_traces <- function(p) plotly::plotly_build(p)$x$data

test_that("the plot carries its source and registered events", {
  p <- make_marginal_scatter(df, "x", "y", source = "my-plot")
  expect_s3_class(p, "plotly")
  expect_equal(p$x$source, "my-plot")
  expect_true(all(c("plotly_click", "plotly_selected", "plotly_relayout") %in% p$x$shinyEvents))
})

test_that("box select is the default drag mode, with lasso available", {
  built <- plotly::plotly_build(make_marginal_scatter(df, "x", "y"))$x
  expect_equal(built$layout$dragmode, "select")
  expect_equal(built$config$modeBarButtonsToAdd[1:2], c("select2d", "lasso2d"))
})

test_that("the red highlight trace is always at HIGHLIGHT_TRACE, holding the selection", {
  for (ids in list(NULL, c(1, 5), 99)) {
    traces <- built_traces(make_marginal_scatter(df, "x", "y", highlight_ids = ids))
    red <- traces[[HIGHLIGHT_TRACE + 1]]
    expect_equal(red$marker$color, "red")
    expect_equal(as.numeric(red$customdata), as.numeric(intersect(ids, df[[ROW_ID]])))
  }
})

test_that("grey points carry their row ids for selection events", {
  traces <- built_traces(make_marginal_scatter(df, "x", "y"))
  grey <- Filter(function(t) identical(t$marker$color, "gray"), traces)[[1]]
  expect_equal(as.numeric(grey$customdata), df[[ROW_ID]])
})

test_that("histograms carry row ids, and bar clicks are reported when asked", {
  traces <- built_traces(make_marginal_scatter(df, "x", "y"))
  hists <- Filter(function(t) identical(t$type, "histogram"), traces)
  expect_length(hists, 2)
  for (h in hists) expect_equal(as.numeric(h$customdata), df[[ROW_ID]])
  # trace order the module relies on
  expect_equal(traces[[1]]$type, "histogram")
  expect_equal(traces[[SCATTER_TRACES[1] + 1]]$marker$color, "gray")
  expect_equal(traces[[5]]$type, "histogram")

  expect_null(make_marginal_scatter(df, "x", "y")$jsHooks$render)
  p <- make_marginal_scatter(df, "x", "y", bar_click_input = "my-bars")
  hook <- p$jsHooks$render[[1]]
  expect_equal(hook$data$input, "my-bars")
  expect_match(as.character(hook$code), "pointNumbers")
})

test_that("a starting zoom is applied to the scatter axes", {
  built <- plotly::plotly_build(make_marginal_scatter(df, "x", "y", ranges = list(x = c(2, 5))))$x
  expect_equal(built$layout$xaxis$range, c(2, 5))
  expect_null(built$layout$yaxis2$range)
})

test_that("highlight updates send the selected points as arrays", {
  u <- highlight_update(df, "x", "y", 4)
  expect_equal(unclass(u$x[[1]]), 4L)
  expect_equal(unclass(u$customdata[[1]]), 4L)
  # a single point must stay an array when sent to the browser
  expect_match(as.character(jsonlite::toJSON(u, auto_unbox = TRUE)), '"x":\\[\\[4\\]\\]')
  expect_length(highlight_update(df, "x", "y", NULL)$x[[1]], 0)
})

test_that("zoom ranges follow relayout events", {
  z <- zoom_ranges(list("xaxis.range[0]" = 1, "xaxis.range[1]" = 5))
  expect_equal(z, list(x = c(1, 5), y = NULL))
  z <- zoom_ranges(list("yaxis2.range" = list(0, 9)), z)
  expect_equal(z, list(x = c(1, 5), y = c(0, 9)))
  # double-click resets both axes
  expect_equal(zoom_ranges(list("xaxis.autorange" = TRUE, "yaxis2.autorange" = TRUE), z),
               list(x = NULL, y = NULL))
  # unrelated events change nothing
  expect_equal(zoom_ranges(list(dragmode = "lasso"), z), z)
})
