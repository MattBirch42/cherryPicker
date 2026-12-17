#' Points and bins for the imputation plot
#'
#' Splits the imputed data into kept rows (grey) and rows imputed on the
#' plotted variables (blue). Removed rows imputed only on other variables are
#' left out: on these axes they are still removed.
#'
#' A removed row imputed on one axis keeps its original value on the other.
#'
#' @param result An `impute_data()` result.
#' @param xvar,yvar Plotted columns.
#' @return A list with `kept` and `imputed` data frames, and `bins`: the
#'   histogram bins for each axis (see `histogram_bins()`), shared by the
#'   grey and blue parts of each bar.
#' @noRd
imputation_plot_data <- function(result, xvar, yvar) {
  data <- result$data
  details <- result$details
  removed <- data[[ROW_ID]] %in% details$row_id
  on_axes <- details$row_id[details$variable %in% c(xvar, yvar)]
  kept <- data[!removed, , drop = FALSE]
  imputed <- data[data[[ROW_ID]] %in% on_axes, , drop = FALSE]
  both <- rbind(kept, imputed)
  list(
    kept = kept,
    imputed = imputed,
    bins = list(x = histogram_bins(both[[xvar]]), y = histogram_bins(both[[yvar]]))
  )
}

#' Histogram bins for a numeric column
#'
#' About `n` bins of a round width, so the grey and blue parts of a stacked
#' bar line up.
#'
#' @return `list(start, end, size)`, or `NULL` for non-numeric columns or
#'   columns without values.
#' @noRd
histogram_bins <- function(values, n = 30) {
  if (!is.numeric(values) || is.object(values)) return(NULL)
  values <- values[is.finite(values)]
  if (length(values) == 0) return(NULL)
  lo <- min(values)
  hi <- max(values)
  if (lo == hi) return(list(start = lo - 0.5, end = hi + 0.5, size = 1))
  size <- diff(pretty(c(lo, hi), n))[1]
  start <- floor(lo / size) * size
  list(start = start, end = start + (floor((hi - start) / size) + 1) * size, size = size)
}

# Positions (0-based) of the imputation plot's traces.
IMPUTE_TRACES <- list(x_hist = c(0, 1), kept = 3, imputed = 4, y_hist = c(5, 6))

IMPUTED_COLOUR <- "#1f6fd1"
KEPT_COLOUR <- "gray"

#' Scatter plot of kept and imputed values, with stacked histograms
#'
#' Kept points are grey and imputed ones blue; each histogram bar is split
#' the same way. plotly's own hover labels are off: hovering is reported as
#' a `plotly_hover` event, for an information box beside the plot. Points
#' cannot be selected.
#'
#' @param pd An `imputation_plot_data()` result.
#' @param xvar,yvar Plotted columns.
#' @param source plotly source id.
#' @param ranges Optional zoom to start at, as in `make_marginal_scatter()`.
#' @return A plotly object.
#' @noRd
make_imputation_scatter <- function(pd, xvar, yvar, source = "imputation", ranges = NULL) {
  points <- function(p, df, colour, opacity) {
    plotly::add_trace(
      p, type = "scattergl", mode = "markers",
      x = I(df[[xvar]]), y = I(df[[yvar]]), customdata = I(df[[ROW_ID]]),
      marker = list(size = 7, color = colour, opacity = opacity),
      hoverinfo = "none", showlegend = FALSE
    )
  }
  scatter <- plotly::plot_ly() %>%
    points(pd$kept, KEPT_COLOUR, 0.6) %>%
    points(pd$imputed, IMPUTED_COLOUR, 0.9)

  x_axis <- visible_axis(xvar)
  y_axis <- visible_axis(yvar)
  if (!is.null(ranges$x)) x_axis$range <- ranges$x
  if (!is.null(ranges$y)) y_axis$range <- ranges$y

  p <- plotly::subplot(
    stacked_histogram(pd, xvar, "x"), plotly::plotly_empty(type = "scatter", mode = "markers"),
    scatter, stacked_histogram(pd, yvar, "y"),
    nrows = 2, shareX = TRUE, shareY = TRUE,
    widths = c(0.8, 0.2), heights = c(0.2, 0.8),
    which_layout = "merge"
  ) %>% plotly::layout(
    showlegend = FALSE,
    barmode = "stack",
    dragmode = "zoom",
    hovermode = "closest",
    xaxis = x_axis,
    yaxis2 = y_axis,
    # see make_marginal_scatter(): redraw in place, keeping the zoom
    uirevision = paste(xvar, yvar, sep = "\r"),
    transition = list(duration = 0)
  ) %>% plotly::config(modeBarButtonsToRemove = c("select2d", "lasso2d"))

  p$x$source <- source
  p <- plotly::event_register(p, "plotly_hover")
  plotly::event_register(p, "plotly_relayout")
}

#' Histogram of kept values with imputed values stacked on top
#' @noRd
stacked_histogram <- function(pd, var, axis = c("x", "y")) {
  axis <- match.arg(axis)
  bins <- pd$bins[[axis]]
  bar <- function(p, df, colour) {
    args <- list(p, type = "histogram", marker = list(color = colour, line = list(color = "darkgray", width = 1)),
                 hoverinfo = "none", showlegend = FALSE)
    args[[axis]] <- I(df[[var]])
    if (!is.null(bins)) args[[paste0(axis, "bins")]] <- bins
    do.call(plotly::add_trace, args)
  }
  h <- plotly::plot_ly() %>%
    bar(pd$kept, "lightgray") %>%
    bar(pd$imputed, IMPUTED_COLOUR)
  hidden <- list(showticklabels = FALSE, title = "", showgrid = FALSE, zeroline = FALSE)
  plotly::layout(h, xaxis = hidden, yaxis = hidden, barmode = "stack")
}
