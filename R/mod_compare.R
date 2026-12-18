#' "Without selected points" module
#'
#' A button that opens a dialog with the same scatter plot, minus the
#' selected rows, and its own variable picker.
#'
#' @param id Module id.
#' @param what Which points are left out, for the button's label.
#' @noRd
mod_compare_ui <- function(id, what = "Selected") {
  shiny::actionButton(
    shiny::NS(id)("open"),
    shiny::HTML(paste0("Visualize Dataset<br>Without ", what, " Points"))
  )
}

#' @param data Reactive data frame being shown.
#' @param selected Reactive vector of selected row ids.
#' @noRd
mod_compare_server <- function(id, data, selected) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    remaining <- shiny::reactive({
      shiny::req(data())
      drop_rows(data(), selected())
    })
    vars <- mod_var_select_server("vars")

    shiny::observeEvent(input$open, {
      shiny::showModal(shiny::modalDialog(
        title = "Scatter Plot Without Selected Points",
        mod_var_select_ui(ns("vars"), choices = plot_columns(remaining())),
        plotly::plotlyOutput(ns("plot")),
        easyClose = TRUE,
        size = "l"
      ))
    })

    output$plot <- plotly::renderPlotly({
      v <- vars()
      shiny::req(v$x, v$y)
      make_marginal_scatter(remaining(), v$x, v$y, source = ns("plot"))
    })
  })
}
