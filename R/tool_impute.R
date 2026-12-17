#' The Imputation tool
#'
#' Fills in new values for rows removed on the Picker tab. Users choose
#' variables and one method per variable; values are learned from the kept
#' rows only. The tab lists the active imputations with how close they came
#' to the original values, plots kept (grey) and imputed (blue) points with
#' an information box, and exports the imputed data to R
#' (`IMPUTED_EXPORT_OBJECT_NAME`) or CSV.
#'
#' @return A `cherry_tool` (see `new_tool()`).
#' @noRd
impute_tool <- function() {
  new_tool(
    id = "impute",
    title = "Cherry Picker Imputation",
    tab_label = "Imputation",
    ui = impute_ui,
    server = impute_server
  )
}

#' @noRd
impute_ui <- function(id, options = app_options()) {
  ns <- shiny::NS(id)
  list(
    sidebar = shiny::tagList(
      shiny::div(style = "margin-top: 20px;", mod_impute_controls_ui(ns("controls"))),
      export_buttons_ui(ns, can_export_to_r(options))
    ),
    main = shiny::tagList(
      mod_impute_summary_ui(ns("summary")),
      shiny::div(style = "margin-top: 15px;", mod_impute_plot_ui(ns("plot")))
    )
  )
}

#' @noRd
impute_server <- function(id, data, options = app_options()) {
  shiny::moduleServer(id, function(input, output, session) {
    imputations <- data$imputations
    removed <- data$removals$removed
    result <- data$imputed

    mod_impute_controls_server("controls", data$filtered, imputations, removed)
    mod_impute_summary_server("summary", result, imputations, removed)
    mod_impute_plot_server("plot", result)

    # imputed values are recomputed when removals or filters change; say so
    shiny::observeEvent(list(removed(), data$filters()), {
      if (length(imputations$recipes()) > 0) {
        shiny::showNotification("Imputed values were updated for the changed data.", type = "message")
      }
    }, ignoreInit = TRUE)

    context <- shiny::reactive(export_context(
      dataset = data$name(),
      variables = names(result()$recipes),
      filters = data$filters(),
      rows_removed = length(removed())
    ))
    export_buttons_server(result, options, context, spec = imputed_export_spec())
  })
}
