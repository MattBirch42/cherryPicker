#' The Cherry Picker tool
#'
#' Scatter plot with marginal histograms. Users pick two variables, select
#' points by clicking or lassoing, view the data without them, and download the
#' selected rows.
#'
#' @return A `cherry_tool` (see `new_tool()`).
#' @noRd
picker_tool <- function() {
  new_tool(
    id = "picker",
    title = "Cherry Picker",
    ui = picker_ui,
    server = picker_server
  )
}

#' @noRd
picker_ui <- function(id) {
  ns <- shiny::NS(id)
  list(
    sidebar = shiny::tagList(
      shiny::div(style = "margin: 20px 0;", mod_selection_counter_ui(ns("counter"))),
      mod_var_select_ui(ns("vars")),
      shiny::actionButton(ns("clear"), "Clear Selected Points"),
      shiny::div(style = "margin-top: 5px;", mod_compare_ui(ns("compare"))),
      shiny::div(
        style = "margin-top: 20px;",
        mod_download_ui(ns("download"), "Download Selected Data")
      )
    ),
    main = mod_scatter_select_ui(ns("scatter"))
  )
}

#' @noRd
picker_server <- function(id, data) {
  shiny::moduleServer(id, function(input, output, session) {
    vars <- mod_var_select_server("vars", data = data$filtered)
    scatter <- mod_scatter_select_server("scatter", data$filtered, vars)

    shiny::observeEvent(input$clear, scatter$clear())
    # row ids restart at 1 for every file, so a new dataset starts unselected
    shiny::observeEvent(data$raw(), scatter$clear())

    mod_selection_counter_server("counter", data$filtered, scatter$selected)
    mod_compare_server("compare", data$filtered, scatter$selected)
    mod_download_server("download", shiny::reactive({
      shiny::req(data$filtered())
      selected_rows(data$filtered(), scatter$selected())
    }))
  })
}
