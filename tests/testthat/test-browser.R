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

  app$run_js("Plotly.relayout(document.getElementById('tool-scatter-plot'), {'xaxis.range': [10.5, 20.5]})")
  app$wait_for_idle(duration = 1000)

  drag_everything(app)
  # only the ten points inside the zoomed range are selected
  expect_match(counter(app), "Selected: 10 / 50")

  range <- app$get_js("document.getElementById('tool-scatter-plot').layout.xaxis.range")
  expect_equal(unlist(range), c(10.5, 20.5))
})

test_that("the zoom survives a redraw after removing points", {
  skip_if_no_browser()
  app <- start_picker()

  app$run_js("Plotly.relayout(document.getElementById('tool-scatter-plot'), {'xaxis.range': [10.5, 20.5]})")
  app$wait_for_idle(duration = 1000)
  drag_everything(app)
  app$click("tool-remove-remove")
  app$wait_for_idle(duration = 1500)

  expect_match(counter(app), "Selected: 0 / 40")
  range <- app$get_js("document.getElementById('tool-scatter-plot').layout.xaxis.range")
  expect_equal(unlist(range), c(10.5, 20.5))
})

test_that("remove mode deselects with a box", {
  skip_if_no_browser()
  app <- start_picker()

  drag_everything(app)
  expect_match(counter(app), "Selected: 50 / 50")

  app$set_inputs(`tool-scatter-mode` = "remove")
  drag_everything(app)
  expect_match(counter(app), "Selected: 0 / 50")
})
