#' "Export to R" module
#'
#' A button that opens a dialog asking for an optional comment, then adds the
#' selected rows and the comment to the export list in the R session (see
#' `fct_export.R`). Each export is stored at once, so it is kept even if the
#' app is closed abruptly.
#'
#' @param id Module id.
#' @noRd
mod_export_r_ui <- function(id) {
  shiny::actionButton(
    shiny::NS(id)("open"), "Export to R",
    icon = shiny::icon("r-project"), width = "100%"
  )
}

#' @param rows Reactive data frame of the selected rows (with `ROW_ID`).
#' @param env Environment the export list lives in, normally the global
#'   environment of the R session.
#' @param context Reactive returning an `export_context()`, stored with each
#'   export.
#' @noRd
mod_export_r_server <- function(id, rows, env, context = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    shiny::observeEvent(input$open, {
      n <- nrow(rows())
      if (n == 0) return(notify_nothing_selected())
      number <- tryCatch(next_export_number(env), error = notify_error)
      if (is.null(number)) return()

      shiny::showModal(shiny::modalDialog(
        title = "Export selected rows to R",
        shiny::p(shiny::HTML(sprintf(
          "%s will be added to <code>%s</code> as selection %d.",
          rows_label(n), EXPORT_OBJECT_NAME, number
        ))),
        shiny::textAreaInput(
          ns("comment"), "Comment (optional)",
          placeholder = "Why were these rows picked?",
          width = "100%", rows = 3
        ),
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(ns("confirm"), "Export", class = "btn-primary")
        ),
        easyClose = TRUE
      ))
    })

    shiny::observeEvent(input$confirm, {
      entry <- new_export_entry(rows(), input$comment, context = context())
      number <- tryCatch(add_export(entry, env), error = notify_error)
      if (is.null(number)) return()
      shiny::removeModal()
      shiny::showNotification(
        sprintf("Added selection %d (%s) to %s.",
                number, rows_label(nrow(entry$data)), EXPORT_OBJECT_NAME),
        type = "message"
      )
    })
  })
}
