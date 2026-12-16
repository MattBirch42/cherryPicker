#' Remove and restore rows module
#'
#' "Remove Selected Data from Session" hides the selected rows from the rest
#' of the tool (plot, counter, table, exports). They are kept, not deleted:
#' "Restore Original Data" brings every removed row back. Removals build up,
#' so several batches can be removed before restoring.
#'
#' Removal sits after the shell's filters: rows hidden by a filter stay hidden
#' after a restore, until the filters are cleared.
#'
#' @param id Module id.
#' @noRd
mod_remove_rows_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::actionButton(
      ns("remove"), "Remove Selected Data from Session",
      icon = shiny::icon("eye-slash"), width = "100%"
    ),
    shiny::div(
      style = "margin-top: 5px;",
      shiny::actionButton(
        ns("restore"), "Restore Original Data",
        icon = shiny::icon("rotate-left"), width = "100%"
      )
    ),
    shiny::uiOutput(ns("status"))
  )
}

#' @param data Reactive data frame (with `ROW_ID`), before removals.
#' @param selected Reactive vector of selected row ids.
#' @param on_remove Function called after rows are removed, for example to
#'   clear the selection.
#' @return A list with `data`, a reactive returning `data()` without the
#'   removed rows; `removed`, a reactive returning the removed row ids; and
#'   `reset()`, which forgets all removals without a message (for a new
#'   dataset).
#' @noRd
mod_remove_rows_server <- function(id, data, selected, on_remove = function() NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    removed <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$remove, {
      shiny::req(data())
      # only rows the user can currently see can be removed
      ids <- intersect(selected(), data()[[ROW_ID]])
      if (length(ids) == 0) return(notify_nothing_selected())
      removed(union(removed(), ids))
      on_remove()
      shiny::showNotification(
        sprintf("Removed %s. Use Restore Original Data to bring them back.",
                rows_label(length(ids))),
        type = "message"
      )
    })

    shiny::observeEvent(input$restore, {
      n <- length(removed())
      if (n == 0) {
        shiny::showNotification("No rows have been removed.", type = "warning")
        return()
      }
      removed(NULL)
      shiny::showNotification(sprintf("Restored %s.", rows_label(n)), type = "message")
    })

    output$status <- shiny::renderUI({
      n <- length(removed())
      if (n > 0) shiny::helpText(sprintf("%s removed from this session.", rows_label(n)))
    })

    list(
      data = shiny::reactive({
        shiny::req(data())
        drop_rows(data(), removed())
      }),
      removed = shiny::reactive(removed()),
      reset = function() removed(NULL)
    )
  })
}
