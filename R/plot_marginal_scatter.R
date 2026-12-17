#' Scatter plot with marginal histograms
#'
#' Scatter plot of two columns with a histogram of each along the top and
#' right edges. Selected rows are drawn in red on top, in a trace that is
#' always present (see `HIGHLIGHT_TRACE`) so it can be updated in place with
#' `highlight_update()`. Every point, grey or red, carries its row id
#' (`ROW_ID`) as `customdata`, so click and box/lasso events report which
#' rows were picked.
#'
#' @param df Data frame to plot.
#' @param xvar,yvar Column names for the x and y axes.
#' @param highlight_ids Row ids to draw in red.
#' @param source plotly source id. Must be unique per plot on a page, so that
#'   click and selection events can be told apart.
#' @param ranges Optional zoom to start at: a list with `x` and/or `y`, each a
#'   two-value axis range.
#' @return A plotly object.
#' @noRd
make_marginal_scatter <- function(df, xvar, yvar, highlight_ids = NULL,
                                  source = "scatterplot", ranges = NULL) {
  hi <- selected_rows(df, highlight_ids)
  scatter <- plotly::plot_ly(
    data = df,
    x = ~.data[[xvar]], y = ~.data[[yvar]],
    type = "scattergl", mode = "markers",
    marker = list(size = 7, opacity = 0.6, color = "gray"),
    customdata = ~.data[[ROW_ID]]
  ) %>% plotly::add_trace(
    data = hi,
    x = ~.data[[xvar]], y = ~.data[[yvar]],
    type = "scattergl", mode = "markers",
    marker = list(size = 7, color = "red", opacity = 0.9),
    customdata = ~.data[[ROW_ID]],
    inherit = FALSE, showlegend = FALSE
  )

  x_axis <- visible_axis(xvar)
  y_axis <- visible_axis(yvar)
  if (!is.null(ranges$x)) x_axis$range <- ranges$x
  if (!is.null(ranges$y)) y_axis$range <- ranges$y

  p <- plotly::subplot(
    marginal_histogram(df, xvar, "x"), plotly::plotly_empty(type = "scatter", mode = "markers"),
    scatter, marginal_histogram(df, yvar, "y"),
    nrows = 2, shareX = TRUE, shareY = TRUE,
    widths = c(0.8, 0.2), heights = c(0.2, 0.8),
    which_layout = "merge"
  ) %>% plotly::layout(
    showlegend = FALSE,
    dragmode = "select",  # box select by default; lasso is in the toolbar
    xaxis = x_axis,
    yaxis2 = y_axis
  ) %>% plotly::config(modeBarButtonsToAdd = c("select2d", "lasso2d"))

  p$x$source <- source
  p <- plotly::event_register(p, "plotly_click")
  p <- plotly::event_register(p, "plotly_selected")
  plotly::event_register(p, "plotly_relayout")
}

# Position (0-based, as plotly counts) of the red highlight trace: after the
# top histogram, the empty corner and the grey points.
HIGHLIGHT_TRACE <- 3

#' Arguments for a plotly "restyle" that redraws the red highlight trace
#'
#' @return A list of the trace's new `x`, `y` and `customdata`, ready for
#'   `plotly::plotlyProxyInvoke(proxy, "restyle", update, HIGHLIGHT_TRACE)`.
#' @noRd
highlight_update <- function(df, xvar, yvar, highlight_ids) {
  hi <- selected_rows(df, highlight_ids)
  # I() keeps one-point selections as arrays when sent to the browser
  list(
    x = list(I(hi[[xvar]])),
    y = list(I(hi[[yvar]])),
    customdata = list(I(hi[[ROW_ID]]))
  )
}

#' Zoom ranges from a plotly relayout event
#'
#' @param event Relayout event data, e.g. `list("xaxis.range[0]" = 1, ...)`.
#' @param current Current ranges, `list(x = , y = )`.
#' @return Updated ranges. Resetting an axis (autorange, e.g. double-click)
#'   forgets its range.
#' @noRd
zoom_ranges <- function(event, current = list()) {
  axis_range <- function(axis, key) {
    if (isTRUE(event[[paste0(axis, ".autorange")]])) return(NULL)
    lo <- event[[paste0(axis, ".range[0]")]]
    hi <- event[[paste0(axis, ".range[1]")]]
    if (!is.null(lo) && !is.null(hi)) return(c(lo, hi))
    if (length(event[[paste0(axis, ".range")]]) == 2) return(unlist(event[[paste0(axis, ".range")]]))
    current[[key]]
  }
  list(x = axis_range("xaxis", "x"), y = axis_range("yaxis2", "y"))
}

#' Bare histogram of one column, for the edge of the scatter plot
#'
#' @param axis `"x"` for the top histogram, `"y"` for the right one.
#' @noRd
marginal_histogram <- function(df, var, axis = c("x", "y")) {
  axis <- match.arg(axis)
  marker <- list(color = "lightgray", line = list(color = "darkgray", width = 1))
  h <- if (axis == "x") {
    plotly::plot_ly(df, x = ~.data[[var]], type = "histogram", nbinsx = 30, marker = marker)
  } else {
    plotly::plot_ly(df, y = ~.data[[var]], type = "histogram", nbinsy = 30, marker = marker)
  }
  hidden <- list(showticklabels = FALSE, title = "", showgrid = FALSE, zeroline = FALSE)
  plotly::layout(h, xaxis = hidden, yaxis = hidden)
}

#' Axis style for the scatter plot's labelled axes
#' @noRd
visible_axis <- function(title) {
  list(
    title = title,
    showline = TRUE, zeroline = FALSE,
    showgrid = TRUE, ticks = "outside",
    showticklabels = TRUE
  )
}
