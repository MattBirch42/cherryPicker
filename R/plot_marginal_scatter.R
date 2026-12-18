#' Scatter plot with marginal histograms
#'
#' Scatter plot of two columns with a histogram of each along the top and
#' right edges. Selected rows are drawn as red crosses on top (a shape as
#' well as a colour, for colour-blind users), in a trace that is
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
#' @param bar_click_input Optional Shiny input id. When given, clicking a
#'   histogram bar sends the row ids of the points in that bar to this input
#'   (see `bar_click_js()`).
#' @param selectable `FALSE` for a view-only plot: zoom instead of box
#'   select, no box or lasso tools, no click events.
#' @param shapes Optional plotly shapes to draw, e.g. from `guide_shapes()`.
#' @return A plotly object.
#' @noRd
make_marginal_scatter <- function(df, xvar, yvar, highlight_ids = NULL,
                                  source = "scatterplot", ranges = NULL,
                                  bar_click_input = NULL, selectable = TRUE,
                                  shapes = NULL) {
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
    marker = list(size = 9, color = "red", opacity = 0.9, symbol = "x"),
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
    # box select by default (lasso is in the toolbar); zoom when view-only
    dragmode = if (selectable) "select" else "zoom",
    xaxis = x_axis,
    yaxis2 = y_axis
  )
  # set directly: subplot() keeps its own (empty) shapes over layout(shapes =)
  if (length(shapes)) p$x$layout$shapes <- shapes
  p <- if (selectable) {
    plotly::config(p, modeBarButtonsToAdd = c("select2d", "lasso2d"))
  } else {
    plotly::config(p, modeBarButtonsToRemove = c("select2d", "lasso2d"))
  }

  p$x$source <- source
  if (selectable) {
    p <- plotly::event_register(p, "plotly_click")
    p <- plotly::event_register(p, "plotly_selected")
  }
  p <- plotly::event_register(p, "plotly_relayout")
  if (!is.null(bar_click_input)) {
    p <- htmlwidgets::onRender(p, bar_click_js(), data = list(input = bar_click_input))
  }
  p
}

#' plotly shapes for outlier rule guides (see `rule_guides()`)
#'
#' Draws each guide on the scatter part of the plot when its variables are
#' on the axes: cut-off lines across the plot, the regression line with its
#' band, the Mahalanobis ellipse. A guide for variables in the other order
#' is drawn with its axes swapped; guides for other variables are left out.
#'
#' Guides are clipped to the plotted data (plus a small margin), because
#' plotly widens the axes to fit every shape: a far-off cut-off would
#' otherwise squash the points into a corner. Cut-offs beyond the data are
#' not drawn; they flag nothing there anyway.
#'
#' @param guides A list of guides from `rule_guides()`.
#' @param df The plotted data, for the extent of lines.
#' @param xvar,yvar Plotted columns.
#' @return A list of plotly shapes.
#' @noRd
guide_shapes <- function(guides, df, xvar, yvar) {
  if (length(guides) == 0 || !all(c(xvar, yvar) %in% names(df))) return(list())
  box <- list(x = padded_range(df[[xvar]]), y = padded_range(df[[yvar]]))
  # an axis without numbers (e.g. text) cannot clip; its guides are drawn whole
  inside <- function(v, r) if (anyNA(r)) rep(TRUE, length(v)) else v >= r[1] & v <= r[2]
  style <- list(color = GUIDE_COLOUR, width = 1.5, dash = "dash")
  segment <- function(s, dash = "dash") {
    list(type = "line", xref = "x", yref = "y2", x0 = s[1], y0 = s[2], x1 = s[3], y1 = s[4],
         line = utils::modifyList(style, list(dash = dash)))
  }
  shapes <- lapply(guides, function(g) {
    if (g$kind == "cutoffs") {
      c(
        if (g$variable == xvar) lapply(g$values[inside(g$values, box$x)], function(v) {
          list(type = "line", xref = "x", yref = "y2 domain", x0 = v, x1 = v, y0 = 0, y1 = 1,
               line = style)
        }),
        if (g$variable == yvar) lapply(g$values[inside(g$values, box$y)], function(v) {
          list(type = "line", xref = "x domain", yref = "y2", x0 = 0, x1 = 1, y0 = v, y1 = v,
               line = style)
        })
      )
    } else {
      swapped <- identical(c(g$x, g$y), c(yvar, xvar))
      if (!identical(c(g$x, g$y), c(xvar, yvar)) && !swapped) return(NULL)
      to_axes <- function(px, py) if (swapped) list(px = py, py = px) else list(px = px, py = py)
      if (g$kind == "line") {
        ends <- range(df[[g$x]], na.rm = TRUE)
        offsets <- c(0, switch(if (is.null(g$side)) "both" else g$side,
                               both = c(-1, 1), high = 1, low = -1) * g$band)
        lapply(offsets, function(o) {
          p <- to_axes(ends, g$intercept + g$slope * ends + o)
          s <- clip_segment(p$px, p$py, box)
          if (!is.null(s)) segment(s, dash = if (o == 0) "solid" else "dash")
        })
      } else {
        p <- to_axes(g$px, g$py)
        # the outline is flattened against the plot's edges where it runs past them
        px <- pmin(pmax(p$px, box$x[1]), box$x[2])
        py <- pmin(pmax(p$py, box$y[1]), box$y[2])
        path <- paste0("M ", paste(px, py, sep = ",", collapse = " L "), " Z")
        list(list(type = "path", xref = "x", yref = "y2", path = path, line = style))
      }
    }
  })
  Filter(Negate(is.null), unlist(shapes, recursive = FALSE))
}

#' Range of a column widened by 5% on each side, or NA without values
#' @noRd
padded_range <- function(v) {
  v <- suppressWarnings(as.numeric(v))
  v <- v[is.finite(v)]
  if (length(v) == 0) return(c(NA_real_, NA_real_))
  r <- range(v)
  pad <- if (diff(r) > 0) diff(r) * 0.05 else max(abs(r[1]) * 0.05, 1)
  r + c(-pad, pad)
}

#' Clip a line segment to a box (Liang-Barsky)
#'
#' @param px,py The segment's two ends.
#' @param box `list(x = range, y = range)`.
#' @return `c(x0, y0, x1, y1)` of the part inside, or `NULL` if none is.
#' @noRd
clip_segment <- function(px, py, box) {
  dx <- px[2] - px[1]
  dy <- py[2] - py[1]
  p <- c(-dx, dx, -dy, dy)
  q <- c(px[1] - box$x[1], box$x[2] - px[1], py[1] - box$y[1], box$y[2] - py[1])
  t0 <- 0
  t1 <- 1
  for (k in 1:4) {
    if (p[k] == 0) {
      if (q[k] < 0) return(NULL)
    } else {
      t <- q[k] / p[k]
      if (p[k] < 0) t0 <- max(t0, t) else t1 <- min(t1, t)
    }
  }
  if (t0 > t1) return(NULL)
  c(px[1] + t0 * dx, py[1] + t0 * dy, px[1] + t1 * dx, py[1] + t1 * dy)
}

GUIDE_COLOUR <- "#d62728"

# Positions (0-based, as plotly counts) of the traces: the top histogram,
# the empty corner, the grey points, the red highlighted points and the right
# histogram.
HIGHLIGHT_TRACE <- 3
SCATTER_TRACES <- c(2, HIGHLIGHT_TRACE)

#' JavaScript that reports clicks on histogram bars
#'
#' plotly reports a bar click with the positions of the bar's points in its
#' trace (`pointNumbers`), which plotly's R events leave out. This handler
#' turns them into row ids, using the histogram's `customdata`, and sends
#' them to a Shiny input. The input id is stored on the plot so that redraws
#' (which run this again) update it without adding a second listener.
#' @noRd
bar_click_js <- function() {
  "function(el, x, data) {
    el._cherryBarInput = data.input;
    if (el._cherryBarListener) return;
    el._cherryBarListener = true;
    el.on('plotly_click', function(event) {
      var bars = event.points.filter(function(p) {
        return p.data.type === 'histogram' && Array.isArray(p.pointNumbers) && p.data.customdata;
      });
      if (bars.length === 0 || !window.Shiny) return;
      var bar = bars[0];
      var ids = bar.pointNumbers.map(function(i) { return bar.data.customdata[i]; });
      Shiny.setInputValue(el._cherryBarInput, ids, {priority: 'event'});
    });
  }"
}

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
#' Carries the row ids as `customdata`, so a click on a bar can tell which
#' rows it holds.
#'
#' @param axis `"x"` for the top histogram, `"y"` for the right one.
#' @noRd
marginal_histogram <- function(df, var, axis = c("x", "y")) {
  axis <- match.arg(axis)
  marker <- list(color = "lightgray", line = list(color = "darkgray", width = 1))
  h <- if (axis == "x") {
    plotly::plot_ly(df, x = ~.data[[var]], type = "histogram", nbinsx = 30, marker = marker,
                    customdata = ~.data[[ROW_ID]])
  } else {
    plotly::plot_ly(df, y = ~.data[[var]], type = "histogram", nbinsy = 30, marker = marker,
                    customdata = ~.data[[ROW_ID]])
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
