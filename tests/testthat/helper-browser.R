# Helpers for the browser tests in test-browser.R: start the test app in
# headless Chrome and drive it with real mouse events.

skip_if_no_browser <- function() {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if_not_installed("chromote")
  skip_if(is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)),
          "Chrome not found")
}

start_picker <- function(env = parent.frame()) {
  dev <- requireNamespace("pkgload", quietly = TRUE) && pkgload::is_dev_package("cherryPicker")
  withr::local_envvar(
    CHERRYPICKER_DEV_PATH = if (dev) normalizePath(test_path("..", "..")) else "",
    .local_envir = env
  )
  app <- shinytest2::AppDriver$new(
    test_path("apps", "picker"), name = "picker",
    width = 1300, height = 1000, load_timeout = 60000
  )
  withr::defer(app$stop(), envir = env)
  app$set_inputs(`picker-vars-x` = "x", `picker-vars-y` = "y", wait_ = FALSE)
  app$wait_for_js("document.querySelector('#picker-scatter-plot .nsewdrag[data-subplot=\"xy2\"]') !== null")
  app$wait_for_idle(duration = 500)
  app
}

counter <- function(app) app$get_text("#picker-counter-counter")

# The cherry_picker_stats() test app, with x and y plotted
start_stats <- function(env = parent.frame()) {
  dev <- requireNamespace("pkgload", quietly = TRUE) && pkgload::is_dev_package("cherryPicker")
  withr::local_envvar(
    CHERRYPICKER_DEV_PATH = if (dev) normalizePath(test_path("..", "..")) else "",
    .local_envir = env
  )
  app <- shinytest2::AppDriver$new(
    test_path("apps", "stats"), name = "stats",
    width = 1300, height = 1400, load_timeout = 60000
  )
  withr::defer(app$stop(), envir = env)
  app$set_inputs(`outliers-vars-x` = "x", `outliers-vars-y` = "y", wait_ = FALSE)
  app$wait_for_js("document.querySelector('#outliers-scatter-plot .nsewdrag[data-subplot=\"xy2\"]') !== null")
  app$wait_for_idle(duration = 500)
  app
}

flagged_counter <- function(app) app$get_text("#outliers-counter-counter")

# What the Outliers plot shows: red points' y values and the guide shapes
outlier_plot <- function(app) {
  app$get_js("(() => {
    const gd = document.getElementById('outliers-scatter-plot');
    return {red: gd.data[3].y || [], shapes: (gd.layout.shapes || []).length,
            dragmode: gd.layout.dragmode};
  })()")
}

# Page coordinates of the scatter plot's drawing area
scatter_area <- function(app) {
  app$get_js("(() => {
    const el = document.querySelector('#picker-scatter-plot .nsewdrag[data-subplot=\"xy2\"]');
    el.scrollIntoView({block: 'center'});
    const r = el.getBoundingClientRect();
    return {left: r.left, top: r.top, right: r.right, bottom: r.bottom};
  })()")
}

# Page coordinates of a data point on the scatter plot
point_position <- function(app, x, y, plot = "picker-scatter-plot") {
  app$get_js(sprintf("(() => {
    const gd = document.getElementById('%s');
    const xa = gd._fullLayout.xaxis, ya = gd._fullLayout.yaxis2;
    const r = gd.getBoundingClientRect();
    return {x: r.left + xa._offset + xa.l2p(%s), y: r.top + ya._offset + ya.l2p(%s)};
  })()", plot, x, y))
}

mouse <- function(app, type, x, y) {
  app$get_chromote_session()$Input$dispatchMouseEvent(
    type = type, x = x, y = y, button = if (type == "mouseMoved") "none" else "left",
    clickCount = 1
  )
}

# A real mouse drag from one corner to the other
drag_box <- function(app, from, to) {
  mouse(app, "mouseMoved", from[1], from[2])
  mouse(app, "mousePressed", from[1], from[2])
  for (step in seq(0.2, 1, by = 0.2)) {
    mouse(app, "mouseMoved", from[1] + (to[1] - from[1]) * step, from[2] + (to[2] - from[2]) * step)
  }
  mouse(app, "mouseReleased", to[1], to[2])
  app$wait_for_idle(duration = 1000)
}

drag_everything <- function(app) {
  a <- scatter_area(app)
  drag_box(app, c(a$left + 3, a$top + 3), c(a$right - 3, a$bottom - 3))
}

click_point <- function(app, x, y) {
  pos <- point_position(app, x, y)
  # plotly finds the clicked point from the hover, so move there first
  mouse(app, "mouseMoved", pos$x, pos$y)
  app$wait_for_idle(duration = 300)
  mouse(app, "mousePressed", pos$x, pos$y)
  mouse(app, "mouseReleased", pos$x, pos$y)
  app$wait_for_idle(duration = 1000)
}
