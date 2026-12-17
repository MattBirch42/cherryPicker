#' Active imputations module
#'
#' One row per imputed variable: its method, how many values were imputed,
#' how close they came to the original values (mean absolute error and
#' bias) and how many fell back to a simpler method, with a link to remove
#' each and one to clear them all. Below, a table of the imputed values.
#'
#' @param id Module id.
#' @noRd
mod_impute_summary_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("summary")),
    shiny::uiOutput(ns("values_heading")),
    shiny::div(style = "overflow-x: auto; max-height: 300px; overflow-y: auto;",
               shiny::tableOutput(ns("values")))
  )
}

#' @param result Reactive `impute_data()` result.
#' @param imputations Shared imputations from `new_imputations()`.
#' @param removed Reactive removed row ids.
#' @noRd
mod_impute_summary_server <- function(id, result, imputations, removed) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$summary <- shiny::renderUI({
      res <- result()
      n_removed <- length(removed())
      intro <- if (n_removed == 0) {
        "No rows removed yet. Imputed values are made only for rows removed on the Picker tab."
      } else {
        sprintf("%s removed. Imputed values are made for these rows only, learning from the kept rows.",
                rows_label(n_removed))
      }
      if (length(res$recipes) == 0) {
        return(shiny::tagList(shiny::helpText(intro),
                              shiny::helpText("No imputations yet: choose variables and a method, then Impute.")))
      }
      shiny::tagList(
        shiny::helpText(intro),
        shiny::div(
          style = "overflow-x: auto;",
          summary_table(imputation_accuracy(res), ns("remove"))
        ),
        shiny::actionLink(ns("clear"), "Clear all imputations", icon = shiny::icon("trash"))
      )
    })

    shiny::observeEvent(input$remove, imputations$remove(input$remove))
    shiny::observeEvent(input$clear, imputations$clear())

    shown_values <- shiny::reactive(display_details(result()$details))
    output$values_heading <- shiny::renderUI({
      v <- shown_values()
      if (v$total == 0) return(NULL)
      shiny::tagList(
        shiny::tags$h5("Imputed values"),
        if (v$total > nrow(v$data)) shiny::helpText(sprintf("Showing the first %d of %d.", nrow(v$data), v$total))
      )
    })
    output$values <- shiny::renderTable(
      {
        v <- shown_values()
        shiny::req(v$total > 0)
        v$data
      },
      striped = TRUE, hover = TRUE, spacing = "s"
    )
  })
}

#' The active imputations as an HTML table, with remove links
#'
#' @param accuracy An `imputation_accuracy()` table.
#' @param remove_input Input id that a remove link sets to its variable.
#' @noRd
summary_table <- function(accuracy, remove_input) {
  header <- c("Variable", "Method", "Imputed", "Mean abs. error", "Bias", "Fallbacks", "")
  rows <- lapply(seq_len(nrow(accuracy)), function(i) {
    a <- accuracy[i, ]
    remove <- shiny::tags$a(
      href = "#", title = paste("Remove the imputation of", a$variable),
      onclick = sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'}); return false;",
                        remove_input, encodeString(a$variable, quote = '"')),
      shiny::icon("xmark")
    )
    shiny::tags$tr(
      shiny::tags$td(a$variable), shiny::tags$td(a$method), shiny::tags$td(a$imputed),
      shiny::tags$td(format_value(a$mae)), shiny::tags$td(format_value(a$bias)),
      shiny::tags$td(class = if (a$fallbacks > 0) "text-warning", a$fallbacks),
      shiny::tags$td(remove)
    )
  })
  shiny::tags$table(
    class = "table table-condensed impute-summary",
    shiny::tags$thead(shiny::tags$tr(lapply(header, shiny::tags$th))),
    shiny::tags$tbody(rows)
  )
}

#' The imputed values for display: one row per value, capped
#' @noRd
display_details <- function(details, max_rows = SELECTED_TABLE_MAX_ROWS) {
  shown <- utils::head(details, max_rows)
  list(
    data = data.frame(
      Row = as.integer(shown$row_id),
      Variable = shown$variable,
      Original = vapply(shown$original, format_value, character(1)),
      Imputed = vapply(shown$imputed, format_value, character(1)),
      How = shown$note,
      stringsAsFactors = FALSE
    ),
    total = nrow(details)
  )
}
