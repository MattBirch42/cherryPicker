#' Remove and restore rows module
#'
#' - "Remove Selected Data from Session" hides the selected rows from the rest
#'   of the tool (plot, counter, table, exports) and clears the selection.
#'   Rows are kept, not deleted; each removal is remembered as a batch.
#' - "Undo Last Removal" brings back the most recent batch.
#' - "Restore Original Data" brings back every removed row.
#' - "View removed rows" lists the removed rows.
#'
#' Removal sits after the shell's filters: rows hidden by a filter stay hidden
#' after a restore, until the filters are cleared.
#'
#' @param id Module id.
#' @noRd
mod_remove_rows_ui <- function(id) {
  ns <- shiny::NS(id)
  button <- function(input_id, label, icon) {
    shiny::div(
      style = "margin-top: 5px;",
      shiny::actionButton(ns(input_id), label, icon = shiny::icon(icon), width = "100%")
    )
  }
  shiny::tagList(
    button("remove", "Remove Selected Data from Session", "eye-slash"),
    button("undo", "Undo Last Removal", "rotate-left"),
    button("restore", "Restore Original Data", "arrows-rotate"),
    shiny::uiOutput(ns("status"))
  )
}

#' @param data Reactive data frame (with `ROW_ID`), before removals.
#' @param selection Shared selection from `new_selection()`.
#' @return A list with `data`, a reactive returning `data()` without the
#'   removed rows; `removed`, a reactive returning the removed row ids; and
#'   `reset()`, which forgets all removals without a message (for a new
#'   dataset).
#' @noRd
mod_remove_rows_server <- function(id, data, selection) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    batches <- shiny::reactiveVal(list())
    removed <- shiny::reactive({
      ids <- unlist(batches())
      if (length(ids) == 0) NULL else ids
    })

    shiny::observeEvent(input$remove, {
      shiny::req(data())
      # only rows the user can currently see can be removed
      ids <- intersect(selection$ids(), data()[[ROW_ID]])
      if (length(ids) == 0) return(notify_nothing_selected())
      batches(c(batches(), list(ids)))
      selection$clear()
      shiny::showNotification(
        sprintf("Removed %s. Use Undo or Restore to bring them back.", rows_label(length(ids))),
        type = "message"
      )
    })

    shiny::observeEvent(input$undo, {
      b <- batches()
      if (length(b) == 0) return(notify_nothing_removed())
      batches(b[-length(b)])
      shiny::showNotification(
        sprintf("Brought back %s.", rows_label(length(b[[length(b)]]))),
        type = "message"
      )
    })

    shiny::observeEvent(input$restore, {
      n <- length(removed())
      if (n == 0) return(notify_nothing_removed())
      batches(list())
      shiny::showNotification(sprintf("Restored %s.", rows_label(n)), type = "message")
    })

    output$status <- shiny::renderUI({
      n <- length(removed())
      if (n == 0) return(NULL)
      shiny::helpText(
        sprintf("%s removed from this session. ", rows_label(n)),
        shiny::actionLink(ns("view"), "View removed rows")
      )
    })

    shiny::observeEvent(input$view, {
      shiny::req(data())
      shiny::showModal(shiny::modalDialog(
        title = "Removed rows",
        shiny::uiOutput(ns("removed_note")),
        shiny::div(style = "overflow-x: auto;", shiny::tableOutput(ns("removed_table"))),
        easyClose = TRUE,
        footer = shiny::modalButton("Close"),
        size = "l"
      ))
    })

    removed_view <- shiny::reactive({
      shiny::req(data())
      display_rows(selected_rows(data(), removed()))
    })
    output$removed_note <- shiny::renderUI({
      v <- removed_view()
      hidden <- length(removed()) - v$total
      notes <- c(
        if (v$total > nrow(v$data)) sprintf("Showing the first %d of %d.", nrow(v$data), v$total),
        if (hidden > 0) sprintf("%s also hidden by the current filters.", rows_label(hidden))
      )
      if (length(notes) > 0) shiny::helpText(paste(notes, collapse = " "))
    })
    output$removed_table <- shiny::renderTable(
      {
        v <- removed_view()
        shiny::req(v$total > 0)
        v$data
      },
      rownames = TRUE, striped = TRUE, hover = TRUE, spacing = "s"
    )

    list(
      data = shiny::reactive({
        shiny::req(data())
        drop_rows(data(), removed())
      }),
      removed = removed,
      reset = function() batches(list())
    )
  })
}
