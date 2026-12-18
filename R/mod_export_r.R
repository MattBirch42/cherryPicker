#' "Export to R" module
#'
#' A button that opens a dialog asking for an optional comment, then adds an
#' entry to an export list in the R session (see `fct_export.R`). What is
#' exported, and to which list, is set by an `export_spec()`: selected rows
#' by default, or a statistics table. Each export is stored at once, so it is
#' kept even if the app is closed abruptly.
#'
#' @param id Module id.
#' @noRd
mod_export_r_ui <- function(id) {
  shiny::actionButton(
    shiny::NS(id)("open"), "Export to R",
    icon = shiny::icon("r-project"), width = "100%"
  )
}

#' @param content Reactive returning what to export: the selected rows (with
#'   `ROW_ID`) for the default spec.
#' @param env Environment the export list lives in, normally the global
#'   environment of the R session.
#' @param context Reactive returning an `export_context()`, stored with each
#'   export.
#' @param spec An `export_spec()`.
#' @noRd
mod_export_r_server <- function(id, content, env, context = shiny::reactive(NULL),
                                spec = rows_export_spec()) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    shiny::observeEvent(input$open, {
      x <- content()
      if (spec$size(x) == 0) return(notify_nothing_to_export(spec))
      number <- tryCatch(next_export_number(env, spec$object_name), error = notify_error)
      if (is.null(number)) return()

      shiny::showModal(shiny::modalDialog(
        title = sprintf("Export %s to R", spec$what),
        shiny::p(shiny::HTML(sprintf(
          "%s will be kept as %s %d and returned to R when you close the app.",
          spec$describe(x), spec$item, number
        ))),
        shiny::textAreaInput(
          ns("comment"), "Comment (optional)",
          placeholder = "Notes to keep with this export",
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
      x <- content()
      # the content can change while the dialog is open
      if (spec$size(x) == 0) {
        shiny::removeModal()
        return(notify_nothing_to_export(spec))
      }
      entry <- spec$new_entry(x, input$comment, context())
      number <- tryCatch(add_export(entry, env, spec$object_name), error = notify_error)
      if (is.null(number)) return()
      shiny::removeModal()
      shiny::showNotification(
        sprintf("Kept %s %d (%s); it is returned to R when you close the app.",
                spec$item, number, tolower_first(spec$describe(x))),
        type = "message"
      )
    })
  })
}

#' Lower-case the first letter, for descriptions used mid-sentence
#' @noRd
tolower_first <- function(x) {
  paste0(tolower(substr(x, 1, 1)), substring(x, 2))
}
