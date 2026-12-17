#' Statistics table module
#'
#' Shows a `stats_table()`: one row per variable and statistic, with the
#' value for the full data (after filters), after removals, and the change.
#' The after-removal columns are blank until rows have been removed.
#'
#' @param id Module id.
#' @noRd
mod_stats_table_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("note")),
    # numbers right-aligned; the CSS keeps the first two columns on the left
    shiny::div(class = "stats-table", style = "overflow-x: auto;", shiny::tableOutput(ns("table")))
  )
}

#' @param table Reactive returning a `stats_table()`.
#' @param rows Reactive returning `list(full =, after =)`, the row counts
#'   before and after removals.
#' @noRd
mod_stats_table_server <- function(id, table, rows) {
  shiny::moduleServer(id, function(input, output, session) {
    output$note <- shiny::renderUI({
      n <- rows()
      removed <- n$full - n$after
      text <- if (removed > 0) {
        sprintf("Full data: %s (after filters). After removals: %s, so %s removed.",
                rows_label(n$full), rows_label(n$after), rows_label(removed))
      } else {
        sprintf("Full data: %s (after filters). No rows removed yet: remove points on the Picker tab to compare.",
                rows_label(n$full))
      }
      if (length(n$imputed_vars) > 0) {
        text <- paste0(text, " With imputation: removed rows filled in for ",
                       toString(n$imputed_vars), ".")
      }
      shiny::helpText(text)
    })

    output$table <- shiny::renderTable(
      {
        t <- table()
        shiny::validate(shiny::need(
          nrow(t) > 0, "Choose at least one variable and one statistic."
        ))
        format_stats_table(t)
      },
      striped = TRUE, hover = TRUE, spacing = "s", align = "r"
    )
  })
}
