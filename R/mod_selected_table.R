#' Selected rows table
#'
#' Shows the full rows of the current selection, updating as points are
#' picked. Row names are the rows' numbers in the original data.
#'
#' @param id Module id.
#' @param title Heading above the table.
#' @noRd
mod_selected_table_ui <- function(id, title = "Selected rows") {
  ns <- shiny::NS(id)
  shiny::div(
    style = "margin-top: 20px;",
    shiny::h4(title),
    shiny::uiOutput(ns("note")),
    shiny::div(style = "overflow-x: auto;", shiny::tableOutput(ns("table")))
  )
}

#' @param rows Reactive data frame of the selected rows (with `ROW_ID`).
#' @param max_rows Most rows to show.
#' @param empty_text Shown when there are no rows.
#' @param noun What the rows are, for the "Showing the first" note.
#' @noRd
mod_selected_table_server <- function(id, rows, max_rows = SELECTED_TABLE_MAX_ROWS,
                                      empty_text = "Click or lasso points on the plot to see their rows here.",
                                      noun = "selected") {
  shiny::moduleServer(id, function(input, output, session) {
    view <- shiny::reactive(display_rows(rows(), max_rows))

    output$note <- shiny::renderUI({
      v <- view()
      if (v$total == 0) {
        shiny::helpText(empty_text)
      } else if (v$total > nrow(v$data)) {
        shiny::helpText(sprintf(
          "Showing the first %d of %d %s rows. Exports include all of them.",
          nrow(v$data), v$total, noun
        ))
      }
    })

    output$table <- shiny::renderTable(
      {
        v <- view()
        shiny::req(v$total > 0)
        v$data
      },
      rownames = TRUE, striped = TRUE, hover = TRUE, spacing = "s"
    )
  })
}
