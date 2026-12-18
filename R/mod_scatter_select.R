#' Scatter plot with point selection
#'
#' Shows `make_marginal_scatter()` and changes a shared selection (see
#' `new_selection()`):
#'
#' - clicking a point selects it, or deselects it if it is already selected
#' - clicking a histogram bar selects every point in it, or deselects them
#'   if they are all already selected
#' - box or lasso adds the points to the selection, or removes them when
#'   "Remove from selection" is chosen above the plot
#'
#' With `selectable = FALSE` the plot is view-only: the selection is shown
#' (for example the rows flagged by outlier rules) but cannot be changed on
#' the plot, and dragging zooms. Guides (outlier cut-offs, a regression
#' band, an ellipse) can be drawn on it.
#'
#' @param id Module id.
#' @param selectable Must match the server's `selectable`.
#' @noRd
mod_scatter_select_ui <- function(id, selectable = TRUE) {
  ns <- shiny::NS(id)
  shiny::tagList(
    if (selectable) {
      shiny::radioButtons(
        ns("mode"), "Box / lasso:",
        choices = c("Add to selection" = "add", "Remove from selection" = "remove"),
        inline = TRUE
      )
    },
    plotly::plotlyOutput(ns("plot"))
  )
}

#' @param data Reactive data frame to plot.
#' @param vars Reactive named list with `x` and `y` column names (from
#'   `mod_var_select_server()`).
#' @param selection Shared selection from `new_selection()`.
#' @param selectable `FALSE` for a view-only plot.
#' @param guides Optional reactive list of guides from `rule_guides()`,
#'   drawn on the plot and updated in place when they change.
#' @noRd
mod_scatter_select_server <- function(id, data, vars, selection, selectable = TRUE,
                                      guides = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    # unique per module instance, so several plots can live on one page
    source <- session$ns("plot")
    # plotly only accepts event listeners once the plot has been drawn
    # (drawing registers its events), so listeners wait for this flag
    drawn <- shiny::reactiveVal(FALSE)
    # the user's zoom, reapplied when the plot is redrawn for new data
    zoom <- shiny::reactiveVal(list())

    # the axes, once they are columns of the data: after a new upload the
    # old axes linger until the variable pickers catch up
    axes <- function() {
      v <- vars()
      shiny::req(data(), v$x, v$y, all(c(v$x, v$y) %in% names(data())))
      v
    }

    shapes <- shiny::reactive({
      if (is.null(guides)) return(list())
      v <- axes()
      guide_shapes(guides(), data(), v$x, v$y)
    })

    # The plot is redrawn only when the data or the axes change. Selection
    # and guide changes update the plot in place (below), which keeps the
    # zoom and avoids sending every point again.
    output$plot <- plotly::renderPlotly({
      v <- vars()
      shiny::req(data())
      shiny::validate(
        shiny::need(length(plot_columns(data())) >= 2,
                    "This dataset needs at least two columns to plot."),
        shiny::need(nrow(data()) > 0, "No rows to show. Clear filters or restore removed rows.")
      )
      shiny::req(v$x, v$y)
      p <- make_marginal_scatter(
        data(), v$x, v$y,
        highlight_ids = shiny::isolate(selection$ids()),
        source = source,
        ranges = shiny::isolate(zoom()),
        bar_click_input = if (selectable) session$ns("bar_click"),
        selectable = selectable,
        shapes = shiny::isolate(shapes())
      )
      drawn(TRUE)
      p
    })

    proxy <- function() plotly::plotlyProxy("plot", session)
    shiny::observeEvent(selection$ids(), {
      shiny::req(drawn())
      v <- axes()
      plotly::plotlyProxyInvoke(
        proxy(), "restyle",
        highlight_update(data(), v$x, v$y, selection$ids()), list(HIGHLIGHT_TRACE)
      )
    }, ignoreNULL = FALSE, ignoreInit = TRUE)
    if (!is.null(guides)) {
      shiny::observeEvent(shapes(), {
        shiny::req(drawn())
        plotly::plotlyProxyInvoke(proxy(), "relayout", list(shapes = shapes()))
      }, ignoreInit = TRUE)
    }

    shiny::observeEvent(vars(), zoom(list()))
    shiny::observeEvent(plot_event("plotly_relayout"), {
      zoom(zoom_ranges(plot_event("plotly_relayout"), zoom()))
    })

    # priority "event" reports every event, even one identical to the last,
    # so the same box can be added and then removed
    plot_event <- function(event) {
      shiny::req(drawn())
      plotly::event_data(event, source = source, priority = "event")
    }
    if (!selectable) return(invisible(NULL))

    event_ids <- function(ed) {
      if (is.null(ed) || is.null(ed$customdata)) return(NULL)
      clean_ids(ed$customdata)
    }

    shiny::observeEvent(plot_event("plotly_click"), {
      ed <- plot_event("plotly_click")
      # histogram bars also report clicks; they are handled below
      ed <- ed[ed$curveNumber %in% SCATTER_TRACES, , drop = FALSE]
      selection$toggle(event_ids(ed))
    })
    # sent by the plot's bar_click_js()
    shiny::observeEvent(input$bar_click, {
      ids <- clean_ids(unlist(input$bar_click))
      if (length(ids) == 0) return()
      if (all(ids %in% selection$ids())) selection$remove(ids) else selection$add(ids)
    })
    shiny::observeEvent(plot_event("plotly_selected"), {
      ids <- event_ids(plot_event("plotly_selected"))
      if (identical(input$mode, "remove")) selection$remove(ids) else selection$add(ids)
    })
  })
}
