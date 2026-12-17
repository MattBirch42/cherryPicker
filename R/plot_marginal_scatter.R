#' Scatter plot with marginal histograms
#'
#' Scatter plot of two columns with a histogram of each along the top and
#' right edges. Selected rows are drawn in red. Each point carries its row id
#' (`ROW_ID`) as `customdata`, so click and lasso events report which rows
#' were picked.
#'
#' @param df Data frame to plot.
#' @param xvar,yvar Column names for the x and y axes.
#' @param highlight_ids Row ids to draw in red.
#' @param source plotly source id. Must be unique per plot on a page, so that
#'   click and lasso events can be told apart.
#' @return A plotly object.
#' @noRd
make_marginal_scatter <- function(df, xvar, yvar, highlight_ids = NULL,
                                  source = "scatterplot") {
  scatter <- plotly::plot_ly(
    data = df,
    x = ~.data[[xvar]], y = ~.data[[yvar]],
    type = "scattergl", mode = "markers",
    marker = list(size = 7, opacity = 0.6, color = "gray"),
    customdata = ~.data[[ROW_ID]]
  )

  if (length(highlight_ids) > 0) {
    hi <- selected_rows(df, highlight_ids)
    if (nrow(hi) > 0) {
      scatter <- scatter %>% plotly::add_trace(
        data = hi,
        x = ~.data[[xvar]], y = ~.data[[yvar]],
        type = "scattergl", mode = "markers",
        marker = list(size = 7, color = "red", opacity = 0.9),
        inherit = FALSE, showlegend = FALSE
      )
    }
  }

  p <- plotly::subplot(
    marginal_histogram(df, xvar, "x"), plotly::plotly_empty(type = "scatter", mode = "markers"),
    scatter, marginal_histogram(df, yvar, "y"),
    nrows = 2, shareX = TRUE, shareY = TRUE,
    widths = c(0.8, 0.2), heights = c(0.2, 0.8),
    which_layout = "merge"
  ) %>% plotly::layout(
    showlegend = FALSE,
    dragmode = "select",  # box select by default; lasso is in the toolbar
    xaxis = visible_axis(xvar),
    yaxis2 = visible_axis(yvar)
  ) %>% plotly::config(modeBarButtonsToAdd = c("select2d", "lasso2d"))

  p$x$source <- source
  p <- plotly::event_register(p, "plotly_click")
  plotly::event_register(p, "plotly_selected")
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
