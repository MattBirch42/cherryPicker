#' Remove and restore rows module
#'
#' The buttons for the shared removals (see `new_removals()`):
#'
#' - "Remove Selected Data from Session" hides the selected rows from every
#'   tab (plot, counter, table, exports, statistics) and clears the
#'   selection. Rows are kept, not deleted; each removal is one batch.
#' - "Undo Last Removal" brings back the most recent batch.
#' - "Restore Original Data" brings back every removed row.
#' - "View removed rows" lists the removed rows.
#'
#' Removal sits after the shell's filters: rows hidden by a filter stay hidden
#' after a restore, until the filters are cleared.
#'
#' @param id Module id.
#' @param remove_label Label of the remove button.
#' @noRd
mod_remove_rows_ui <- function(id, remove_label = "Remove Selected Data from Session") {
  ns <- shiny::NS(id)
  button <- function(input_id, label, icon) {
    shiny::div(
      style = "margin-top: 5px;",
      shiny::actionButton(ns(input_id), label, icon = shiny::icon(icon), width = "100%")
    )
  }
  shiny::tagList(
    button("remove", remove_label, "eye-slash"),
    button("undo", "Undo Last Removal", "rotate-left"),
    button("restore", "Restore Original Data", "arrows-rotate"),
    shiny::uiOutput(ns("status"))
  )
}

#' @param data Reactive data frame (with `ROW_ID`), before removals.
#' @param selection Shared selection from `new_selection()`.
#' @param removals Shared removals from `new_removals()`.
#' @param details Optional reactive data frame with a `ROW_ID` column and
#'   more columns to show beside the removed rows, e.g. the round they were
#'   removed in.
#' @noRd
mod_remove_rows_server <- function(id, data, selection, removals, details = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    shiny::observeEvent(input$remove, {
      shiny::req(data())
      # only rows the user can currently see can be removed
      ids <- intersect(selection$ids(), data()[[ROW_ID]])
      if (length(ids) == 0) return(notify_nothing_selected())
      removals$remove(ids)
      selection$clear()
      shiny::showNotification(
        sprintf("Removed %s. Use Undo or Restore to bring them back.", rows_label(length(ids))),
        type = "message"
      )
    })

    shiny::observeEvent(input$undo, {
      ids <- removals$undo()
      if (length(ids) == 0) return(notify_nothing_removed())
      shiny::showNotification(sprintf("Brought back %s.", rows_label(length(ids))),
                              type = "message")
    })

    shiny::observeEvent(input$restore, {
      ids <- removals$restore()
      if (length(ids) == 0) return(notify_nothing_removed())
      shiny::showNotification(sprintf("Restored %s.", rows_label(length(ids))), type = "message")
    })

    output$status <- shiny::renderUI({
      n <- length(removals$removed())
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
      rows <- selected_rows(data(), removals$removed())
      if (!is.null(details)) {
        d <- details()
        at <- match(rows[[ROW_ID]], d[[ROW_ID]])
        for (col in setdiff(names(d), ROW_ID)) rows[[col]] <- d[[col]][at]
      }
      display_rows(rows)
    })
    output$removed_note <- shiny::renderUI({
      v <- removed_view()
      hidden <- length(removals$removed()) - v$total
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
  })
}
