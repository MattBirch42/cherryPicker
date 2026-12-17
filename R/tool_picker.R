#' The Cherry Picker tool
#'
#' Scatter plot with marginal histograms. Users pick two variables, select
#' points by clicking or lassoing, see the selected rows in a table, view the
#' data without them, export them to R or CSV, and remove them from the
#' session (and restore them later).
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
      shiny::div(style = "margin-top: 5px;", mod_compare_ui(ns("compare"))),
      shiny::div(style = "margin-top: 20px;", mod_remove_rows_ui(ns("remove")))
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
    # Data flow: filtered data -> minus removed rows ("working") -> plot,
    # counter, table, exports. The selection is shared by all of them.
    selection <- new_selection()
    removal <- mod_remove_rows_server("remove", data$filtered, selection)
    working <- removal$data

    vars <- mod_var_select_server("vars", data = working)
    mod_scatter_select_server("scatter", working, vars, selection)

    shiny::observeEvent(input$clear, selection$clear())
    # row ids restart at 1 for every file, so a new dataset starts with no
    # selection and nothing removed
    shiny::observeEvent(data$raw(), {
      selection$clear()
      removal$reset()
    })

    # the full selected rows, as shown in the plot and counter
    selected <- shiny::reactive(selected_rows(working(), selection$ids()))
    context <- shiny::reactive(export_context(
      dataset = data$name(),
      variables = vars(),
      filters = data$filters(),
      rows_removed = length(removal$removed())
    ))

    mod_selection_counter_server("counter", working, selection$ids)
    mod_selected_table_server("table", selected)
    mod_compare_server("compare", working, selection$ids)
    mod_export_csv_server("export_csv", selected, local = options$local)
    if (can_export_to_r(options)) {
      mod_export_r_server("export_r", selected, env = options$export_env, context = context)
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
