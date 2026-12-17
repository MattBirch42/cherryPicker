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
    tab_label = "Picker",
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
    # Data flow: working data (filtered, minus removed rows) -> plot,
    # counter, table, exports. The selection is shared by all of them;
    # removals are shared with the other tabs, through the shell.
    selection <- new_selection()
    working <- data$working
    mod_remove_rows_server("remove", data$filtered, selection, data$removals)

    vars <- mod_var_select_server("vars", data = working)
    mod_scatter_select_server("scatter", working, vars, selection)

    shiny::observeEvent(input$clear, selection$clear())
    # row ids restart at 1 for every file, so a new dataset starts with no
    # selection
    shiny::observeEvent(data$raw(), selection$clear())

    # the full selected rows, as shown in the plot and counter
    selected <- shiny::reactive(selected_rows(working(), selection$ids()))
    context <- shiny::reactive(export_context(
      dataset = data$name(),
      variables = vars(),
      filters = data$filters(),
      rows_removed = length(data$removals$removed())
    ))

    mod_selection_counter_server("counter", working, selection$ids)
    mod_selected_table_server("table", selected)
    mod_compare_server("compare", working, selection$ids)
    export_buttons_server(selected, options, context)
  })
}

