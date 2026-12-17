#' The Statistics tool
#'
#' Descriptive statistics for the numeric columns the user chooses, for the
#' full data (after filters) and after the rows removed on the Picker tab,
#' side by side. The table can be exported to R (`STATS_EXPORT_OBJECT_NAME`)
#' or CSV.
#'
#' @return A `cherry_tool` (see `new_tool()`).
#' @noRd
stats_tool <- function() {
  new_tool(
    id = "stats",
    title = "Cherry Picker Statistics",
    tab_label = "Statistics",
    ui = stats_ui,
    server = stats_server
  )
}

#' @noRd
stats_ui <- function(id, options = app_options()) {
  ns <- shiny::NS(id)
  list(
    sidebar = shiny::tagList(
      shiny::div(style = "margin-top: 20px;",
                 mod_var_multi_select_ui(ns("vars"), "Variables (numeric)")),
      mod_stat_select_ui(ns("stats")),
      export_buttons_ui(ns, can_export_to_r(options))
    ),
    main = mod_stats_table_ui(ns("table"))
  )
}

#' @noRd
stats_server <- function(id, data, options = app_options()) {
  shiny::moduleServer(id, function(input, output, session) {
    vars <- mod_var_multi_select_server("vars", data$filtered, columns = numeric_columns)
    stats <- mod_stat_select_server("stats")

    imputed_vars <- shiny::reactive(unique(data$imputed()$details$variable))
    rows <- shiny::reactive({
      shiny::req(data$filtered(), data$working())
      list(full = nrow(data$filtered()), after = nrow(data$working()),
           imputed_vars = imputed_vars())
    })
    # "Full data" is after filters, before removals; the after-removal
    # columns stay blank until a removal changes the data, and the imputation
    # columns show only for imputed variables
    table <- shiny::reactive({
      n <- rows()
      stats_table(data$filtered(), data$working(), vars(), stats(),
                  removals_made = n$after < n$full,
                  imputed = data$imputed()$data, imputed_vars = imputed_vars())
    })

    context <- shiny::reactive(export_context(
      dataset = data$name(),
      variables = vars(),
      filters = data$filters(),
      rows_removed = length(data$removals$removed())
    ))

    mod_stats_table_server("table", table, rows)
    export_buttons_server(table, options, context, spec = stats_export_spec())
  })
}
