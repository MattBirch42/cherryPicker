# End-to-end tests in a real (headless) browser: real plotly drawing and
# real mouse events. They need shinytest2 and Chrome, and are skipped
# without them and on CRAN. Helpers are in helper-browser.R.

test_that("a real box drag selects points, and clicks toggle them", {
  skip_if_no_browser()
  app <- start_picker()
  expect_match(counter(app), "Selected: 0 / 50")

  drag_everything(app)
  expect_match(counter(app), "Selected: 50 / 50")

  # click a selected (red) point to deselect it, then click it again
  click_point(app, 15, 15 %% 7)
  expect_match(counter(app), "Selected: 49 / 50")
  click_point(app, 15, 15 %% 7)
  expect_match(counter(app), "Selected: 50 / 50")
})

test_that("selecting keeps the zoom", {
  skip_if_no_browser()
  app <- start_picker()

  app$run_js("Plotly.relayout(document.getElementById('picker-scatter-plot'), {'xaxis.range': [10.5, 20.5]})")
  app$wait_for_idle(duration = 1000)

  drag_everything(app)
  # only the ten points inside the zoomed range are selected
  expect_match(counter(app), "Selected: 10 / 50")

  range <- app$get_js("document.getElementById('picker-scatter-plot').layout.xaxis.range")
  expect_equal(unlist(range), c(10.5, 20.5))
})

test_that("the zoom survives a redraw after removing points", {
  skip_if_no_browser()
  app <- start_picker()

  app$run_js("Plotly.relayout(document.getElementById('picker-scatter-plot'), {'xaxis.range': [10.5, 20.5]})")
  app$wait_for_idle(duration = 1000)
  drag_everything(app)
  app$click("picker-remove-remove")
  app$wait_for_idle(duration = 1500)

  expect_match(counter(app), "Selected: 0 / 40")
  range <- app$get_js("document.getElementById('picker-scatter-plot').layout.xaxis.range")
  expect_equal(unlist(range), c(10.5, 20.5))
})

test_that("clicking a histogram bar selects its points, and again deselects them", {
  skip_if_no_browser()
  app <- start_picker()

  # the top histogram's bar holding x = 15, clicked at half the height of one point
  bar <- app$get_js("(() => {
    const gd = document.getElementById('picker-scatter-plot');
    const xa = gd._fullLayout.xaxis, ya = gd._fullLayout.yaxis;
    const r = gd.getBoundingClientRect();
    const bin = gd.calcdata[0].find(b => b.p0 <= 15 && 15 < b.p1);
    return {x: r.left + xa._offset + xa.l2p(15), y: r.top + ya._offset + ya.l2p(0.5), n: bin.s};
  })()")
  click_at <- function() {
    mouse(app, "mouseMoved", bar$x, bar$y)
    app$wait_for_idle(duration = 300)
    mouse(app, "mousePressed", bar$x, bar$y)
    mouse(app, "mouseReleased", bar$x, bar$y)
    app$wait_for_idle(duration = 1000)
  }

  click_at()
  expect_gt(bar$n, 0)
  expect_match(counter(app), sprintf("Selected: %d / 50", bar$n))
  red <- app$get_js("document.getElementById('picker-scatter-plot').data[3].customdata")
  expect_true(15 %in% unlist(red))

  click_at()
  expect_match(counter(app), "Selected: 0 / 50")
})

test_that("imputed points are blue, and hovering one fills the information box", {
  skip_if_no_browser()
  app <- start_picker()

  # remove x = 41..50 on the picker
  app$run_js("Plotly.relayout(document.getElementById('picker-scatter-plot'), {'xaxis.range': [40.5, 50.5]})")
  app$wait_for_idle(duration = 1000)
  drag_everything(app)
  app$click("picker-remove-remove")
  app$wait_for_idle(duration = 1000)

  app$click(selector = "a[data-value='impute']")
  app$wait_for_idle(duration = 1000)
  app$set_inputs(`impute-controls-vars-vars` = "y", `impute-controls-method` = "mean")
  app$click("impute-controls-apply")
  app$wait_for_js("document.querySelector('#impute-plot-plot .nsewdrag[data-subplot=\"xy2\"]') !== null")
  app$set_inputs(`impute-plot-x` = "x", `impute-plot-y` = "y")
  app$wait_for_idle(duration = 1500)

  blue <- app$get_js("document.getElementById('impute-plot-plot').data[4]")
  expect_equal(blue$marker$color, IMPUTED_COLOUR)
  expect_equal(sort(unlist(blue$customdata)), 41:50)
  expect_match(app$get_text("#impute-summary-summary"), "Mean")

  # a real mouse over the imputed point for row 45
  pos <- app$get_js("(() => {
    const gd = document.getElementById('impute-plot-plot');
    const xa = gd._fullLayout.xaxis, ya = gd._fullLayout.yaxis2;
    const i = gd.data[4].customdata.indexOf(45);
    const r = gd.getBoundingClientRect();
    return {x: r.left + xa._offset + xa.l2p(gd.data[4].x[i]), y: r.top + ya._offset + ya.l2p(gd.data[4].y[i])};
  })()")
  mouse(app, "mouseMoved", pos$x - 2, pos$y - 2)
  mouse(app, "mouseMoved", pos$x, pos$y)
  app$wait_for_idle(duration = 1000)
  info <- app$get_text("#impute-plot-info")
  expect_match(info, "Row 45")
  # y = 45 %% 7 = 3; the mean of the kept y values replaces it
  expected <- format_value(mean((1:40) %% 7))
  expect_match(info, paste0("original 3, imputed ", expected), fixed = TRUE)
})

test_that("the Statistics tab shows the effect of removals made on the Picker tab", {
  skip_if_no_browser()
  app <- start_picker()

  app$run_js("Plotly.relayout(document.getElementById('picker-scatter-plot'), {'xaxis.range': [40.5, 50.5]})")
  app$wait_for_idle(duration = 1000)
  drag_everything(app)
  app$click("picker-remove-remove")
  app$wait_for_idle(duration = 1000)

  # a real click on the tab
  app$click(selector = "a[data-value='stats']")
  app$wait_for_idle(duration = 1500)
  expect_true(app$get_js("document.getElementById('stats-stats-stats').offsetParent !== null"))
  expect_false(app$get_js("document.getElementById('picker-remove-remove').offsetParent !== null"))

  note <- app$get_text("#stats-table-note")
  expect_match(note, "Full data: 50 rows")
  expect_match(note, "10 rows removed")
  table <- app$get_text("#stats-table-table")
  # x is 1..50: mean 25.5 before, 20.5 after removing 41..50
  expect_match(table, "25.5")
  expect_match(table, "20.5")

  # back on the picker, the plot is still there
  app$click(selector = "a[data-value='picker']")
  app$wait_for_idle(duration = 1000)
  expect_match(counter(app), "Selected: 0 / 40")
})

test_that("remove mode deselects with a box", {
  skip_if_no_browser()
  app <- start_picker()

  drag_everything(app)
  expect_match(counter(app), "Selected: 50 / 50")

  app$set_inputs(`picker-scatter-mode` = "remove")
  drag_everything(app)
  expect_match(counter(app), "Selected: 0 / 50")
})


# ---- cherry_picker_stats(): the Outliers tab ----

test_that("outlier rules flag points on a view-only plot, with their cut-offs", {
  skip_if_no_browser()
  app <- start_stats()
  expect_match(flagged_counter(app), "Flagged: 0 / 50")
  expect_equal(outlier_plot(app)$dragmode, "zoom")

  # hovering a test in the dropdown shows its description and caution
  tip <- app$get_js("(() => {
    const s = document.getElementById('outliers-rules-test').selectize;
    // selectize fills its list when focused
    s.focus(); s.refreshOptions(false); s.open();
    const option = document.querySelector('.selectize-dropdown [data-value=\"percentile\"][title]');
    const title = option ? option.getAttribute('title') : null;
    s.close(); s.blur();
    return title;
  })()")
  expect_match(tip, "Always flags about this share of rows", fixed = TRUE)

  # "iqr" is already chosen, so nothing on the page changes: do not wait for it
  app$set_inputs(`outliers-rules-test` = "iqr", wait_ = FALSE)
  app$set_inputs(`outliers-rules-var1` = "y")
  app$click("outliers-rules-add")
  app$wait_for_idle(duration = 1000)
  expect_match(flagged_counter(app), "Flagged: 2 / 50")
  shown <- outlier_plot(app)
  expect_equal(sort(unlist(shown$red)), c(150, 200))
  # the upper IQR fence across y; the lower one is below every point, so not drawn
  expect_equal(shown$shapes, 1)
  expect_equal(app$get_js("document.getElementById('outliers-scatter-plot').data[3].marker.symbol"), "x")

  # a drag zooms; it never changes which points are flagged
  drag_box(app, unlist(point_position(app, 1, 1, "outliers-scatter-plot")),
           unlist(point_position(app, 25, 25, "outliers-scatter-plot")))
  expect_match(flagged_counter(app), "Flagged: 2 / 50")
})

test_that("editing a threshold moves the flags live, and removal starts a new round", {
  skip_if_no_browser()
  app <- start_stats()
  app$set_inputs(`outliers-rules-test` = "bounds")
  app$set_inputs(`outliers-rules-var1` = "y")
  app$wait_for_idle(duration = 500)
  app$set_inputs(`outliers-rules-param_min` = 0, `outliers-rules-param_max` = 160)
  app$click("outliers-rules-add")
  app$wait_for_idle(duration = 1000)
  expect_match(flagged_counter(app), "Flagged: 1 / 50")

  app$run_js("Shiny.setInputValue('outliers-rules-edit', 1, {priority: 'event'})")
  app$wait_for_idle(duration = 1000)
  app$set_inputs(`outliers-rules-param_max` = 40)
  app$wait_for_idle(duration = 1000)
  expect_match(flagged_counter(app), "Flagged: 10 / 50")
  expect_length(unlist(outlier_plot(app)$red), 10)

  app$click("outliers-rules-done")
  app$click("outliers-remove-remove")
  app$wait_for_idle(duration = 1500)
  expect_match(flagged_counter(app), "Flagged: 0 / 40")
  expect_match(app$get_text("#outliers-rules-round"), "Round 2")
})
test_that("upload mode opens on Import; data and filters are set up there", {
  skip_if_no_browser()
  dev <- requireNamespace("pkgload", quietly = TRUE) && pkgload::is_dev_package("cherryPicker")
  withr::local_envvar(CHERRYPICKER_DEV_PATH = if (dev) normalizePath(test_path("..", "..")) else "")
  app <- shinytest2::AppDriver$new(test_path("apps", "upload"), name = "upload",
                                   width = 1300, height = 1000, load_timeout = 60000)
  withr::defer(app$stop())

  expect_equal(app$get_value(input = "tab"), "import")
  # the Picker tab asks for data; the filters wait for it too
  expect_false(app$get_js("$('#filter-apply').is(':visible')"))
  app$set_inputs(tab = "picker")
  expect_true(app$get_js("$('.alert:contains(\"Import data first\")').is(':visible')"))
  app$set_inputs(tab = "import")

  path <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(data.frame(a = 1:20, g = rep(c("x", "y"), 10)), path, row.names = FALSE)
  app$upload_file(`data-file` = path)
  app$wait_for_js("$('#filter-apply').is(':visible')")
  expect_match(app$get_text("#data-note"), "Loaded")
  expect_match(app$get_text("#filter-counter"), "Rows kept: 20 / 20")
  expect_match(app$get_text("#import_columns"), "integer")

  app$set_inputs(`filter-filter_1_2` = "x")
  app$click("filter-apply")
  app$wait_for_idle(duration = 300)
  expect_match(app$get_text("#filter-counter"), "Rows kept: 10 / 20")

  app$click("continue")
  app$wait_for_idle(duration = 300)
  expect_equal(app$get_value(input = "tab"), "picker")
  expect_match(app$get_text("#filter_status"), "Filtered: 10 / 20 rows")
  expect_match(app$get_text("#picker-counter-counter"), "/ 10")
})

test_that("data passed from R opens on the tool's tab, with a note on Import", {
  skip_if_no_browser()
  app <- start_picker()
  expect_equal(app$get_value(input = "tab"), "picker")
  app$set_inputs(tab = "import")
  expect_match(app$get_text("#data-note"), "Data already imported from R")
})