#' Active imputations module
#'
#' One row per imputed variable: its method, how many values were imputed,
#' how close they came to the original values (mean absolute error and
#' bias; for text columns, the share matched) and how many fell back to a
#' simpler method, with a link to remove each, one to clear them all and one
#' to undo the last change. Warnings flag recipes that may surprise (see
#' `recipe_warnings()`). Below, a table of the imputed values.
#'
#' @param id Module id.
#' @noRd
mod_impute_summary_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("summary")),
    shiny::uiOutput(ns("undo")),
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
      warnings <- recipe_warnings(res$recipes)
      shiny::tagList(
        shiny::helpText(intro),
        shiny::div(
          style = "overflow-x: auto;",
          summary_table(imputation_accuracy(res), ns("remove"))
        ),
        lapply(warnings, function(w) {
          shiny::p(class = "text-warning", shiny::icon("triangle-exclamation"), w)
        }),
        shiny::actionLink(ns("clear"), "Clear all imputations", icon = shiny::icon("trash"))
      )
    })

    output$undo <- shiny::renderUI({
      if (imputations$can_undo()) {
        shiny::actionLink(ns("undo_link"), "Undo last imputation change", icon = shiny::icon("rotate-left"))
      }
    })

    shiny::observeEvent(input$remove, imputations$remove(input$remove))
    shiny::observeEvent(input$clear, imputations$clear())
    shiny::observeEvent(input$undo_link, imputations$undo())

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
  blank_na <- function(x) if (is.na(x)) "" else format_value(x)
  # "Matched" (share imputed exactly right) applies to text columns only
  text_vars <- any(!is.na(accuracy$matched))
  header <- c("Variable", "Method", "Imputed", "Mean abs. error", "Bias",
              if (text_vars) "Matched", "Fallbacks", "")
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
      shiny::tags$td(blank_na(a$mae)), shiny::tags$td(blank_na(a$bias)),
      if (text_vars) shiny::tags$td(if (is.na(a$matched)) "" else sprintf("%.0f%%", 100 * a$matched)),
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
      Original = detail_label(shown$original, shown$original_label),
      Imputed = detail_label(shown$imputed, shown$imputed_label),
      How = shown$note,
      stringsAsFactors = FALSE
    ),
    total = nrow(details)
  )
}
