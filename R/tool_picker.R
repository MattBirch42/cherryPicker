#' The Cherry Picker tool
#'
#' Scatter plot with marginal histograms. Users pick two variables, select
#' points by clicking or lassoing, see the selected rows in a table, view the
#' data without them, and export them to R or CSV.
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
picker_ui <- function(id, options = app_options()) {
  ns <- shiny::NS(id)
  list(
    sidebar = shiny::tagList(
      shiny::div(style = "margin: 20px 0;", mod_selection_counter_ui(ns("counter"))),
      mod_var_select_ui(ns("vars")),
      export_buttons_ui(ns, can_export_to_r(options)),
      shiny::actionButton(ns("clear"), "Clear Selected Points"),
      shiny::div(style = "margin-top: 5px;", mod_compare_ui(ns("compare")))
    ),
    main = shiny::tagList(
      mod_scatter_select_ui(ns("scatter")),
      mod_selected_table_ui(ns("table"))
    )
  )
}

#' @noRd
picker_server <- function(id, data, options = app_options()) {
  shiny::moduleServer(id, function(input, output, session) {
    vars <- mod_var_select_server("vars", data = data$filtered)
    scatter <- mod_scatter_select_server("scatter", data$filtered, vars)

    shiny::observeEvent(input$clear, scatter$clear())
    # row ids restart at 1 for every file, so a new dataset starts unselected
    shiny::observeEvent(data$raw(), scatter$clear())

    # the full selected rows, as shown in the plot and counter
    selection <- shiny::reactive({
      shiny::req(data$filtered())
      selected_rows(data$filtered(), scatter$selected())
    })

    mod_selection_counter_server("counter", data$filtered, scatter$selected)
    mod_selected_table_server("table", selection)
    mod_compare_server("compare", data$filtered, scatter$selected)
    mod_export_csv_server("export_csv", selection, local = options$local)
    if (can_export_to_r(options)) {
      mod_export_r_server("export_r", selection, env = options$export_env)
    }
  })
}

#' Export buttons, side by side; CSV only when R export is unavailable
#' @noRd
export_buttons_ui <- function(ns, to_r) {
  csv <- mod_export_csv_ui(ns("export_csv"))
  buttons <- if (to_r) {
    shiny::fluidRow(
      shiny::column(6, mod_export_r_ui(ns("export_r"))),
      shiny::column(6, csv)
    )
  } else {
    csv
  }
  shiny::div(style = "margin: 10px 0;", buttons)
}

#' @noRd
can_export_to_r <- function(options) {
  isTRUE(options$local) && is.environment(options$export_env)
}
