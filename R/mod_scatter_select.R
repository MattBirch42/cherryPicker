#' Scatter plot with point selection
#'
#' Shows `make_marginal_scatter()` and lets the user click or lasso points to
#' add them to the selection. The selection lives here; other modules read it
#' from the returned reactive.
#'
#' @param id Module id.
#' @noRd
mod_scatter_select_ui <- function(id) {
  plotly::plotlyOutput(shiny::NS(id)("plot"))
}

#' @param data Reactive data frame to plot.
#' @param vars Reactive named list with `x` and `y` column names (from
#'   `mod_var_select_server()`).
#' @return A list with `selected`, a reactive returning the selected row ids,
#'   and `clear()`, a function that empties the selection.
#' @noRd
mod_scatter_select_server <- function(id, data, vars) {
  shiny::moduleServer(id, function(input, output, session) {
    # unique per module instance, so several plots can live on one page
    source <- session$ns("plot")
    selected <- shiny::reactiveVal(NULL)
    # plotly only accepts event listeners once the plot has been drawn
    # (drawing registers its events), so listeners wait for this flag
    drawn <- shiny::reactiveVal(FALSE)

    output$plot <- plotly::renderPlotly({
      v <- vars()
      shiny::req(v$x, v$y, data())
      p <- make_marginal_scatter(data(), v$x, v$y, selected(), source = source)
      drawn(TRUE)
      p
    })

    plot_event <- function(event) {
      shiny::req(drawn())
      plotly::event_data(event, source = source)
    }
    add_from_event <- function(event) {
      ed <- plot_event(event)
      if (!is.null(ed) && !is.null(ed$customdata)) {
        selected(add_to_selection(selected(), ed$customdata))
      }
    }
    shiny::observeEvent(plot_event("plotly_click"), add_from_event("plotly_click"))
    shiny::observeEvent(plot_event("plotly_selected"), add_from_event("plotly_selected"))

    list(
      selected = shiny::reactive(selected()),
      clear = function() selected(NULL)
    )
  })
}
