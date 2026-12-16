#' "Export to CSV" module
#'
#' A button that opens a dialog for saving the selected rows as CSV, with the
#' file name `CSV_DEFAULT_NAME` suggested.
#'
#' - Locally, the user picks a folder (typed, or with a Browse button that
#'   opens the computer's folder dialog) and the file is saved there. Existing
#'   files are never overwritten.
#' - When hosted, the app cannot reach the user's folders, so the file is
#'   downloaded through the browser instead.
#'
#' @param id Module id.
#' @noRd
mod_export_csv_ui <- function(id) {
  shiny::actionButton(
    shiny::NS(id)("open"), "Export to CSV",
    icon = shiny::icon("file-csv"), width = "100%"
  )
}

#' @param rows Reactive data frame of the selected rows (with `ROW_ID`).
#' @param local `TRUE` to save into a folder on this computer, `FALSE` to
#'   download through the browser.
#' @noRd
mod_export_csv_server <- function(id, rows, local = TRUE) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    error_message <- shiny::reactiveVal(NULL)
    last_folder <- shiny::reactiveVal(getwd())

    shiny::observeEvent(input$open, {
      n <- nrow(rows())
      if (n == 0) return(notify_nothing_selected())
      error_message(NULL)
      shiny::showModal(csv_dialog(ns, n, local, last_folder()))
    })

    output$error <- shiny::renderUI({
      msg <- error_message()
      if (!is.null(msg)) shiny::p(msg, class = "text-danger", style = "margin: 0;")
    })

    # ---- local: save into a folder ----
    shiny::observeEvent(input$browse, {
      if (!folder_dialog_available()) {
        error_message("No folder dialog is available here. Type the folder path instead.")
        return()
      }
      folder <- choose_folder(input$folder)
      if (!is.null(folder)) shiny::updateTextInput(session, "folder", value = folder)
    })

    shiny::observeEvent(input$save, {
      path <- tryCatch(
        write_selection_csv(rows(), input$folder, input$file_name),
        error = function(e) {
          error_message(conditionMessage(e))
          NULL
        }
      )
      if (is.null(path)) return()
      last_folder(dirname(path))
      shiny::removeModal()
      shiny::showNotification(
        sprintf("Saved %s to %s", rows_label(nrow(rows())), path),
        type = "message"
      )
    })

    # ---- hosted: download through the browser ----
    output$download <- shiny::downloadHandler(
      filename = function() csv_file_name(input$file_name),
      content = function(file) write_rows_csv(rows(), file)
    )
  })
}

#' @noRd
csv_dialog <- function(ns, n, local, folder) {
  location <- if (local) {
    shiny::fluidRow(
      shiny::column(9, shiny::textInput(ns("folder"), "Folder", value = folder, width = "100%")),
      shiny::column(
        3,
        style = "margin-top: 25px;",
        shiny::actionButton(ns("browse"), "Browse...", icon = shiny::icon("folder-open"),
                            width = "100%")
      )
    )
  }
  action <- if (local) {
    shiny::actionButton(ns("save"), "Save", class = "btn-primary")
  } else {
    shiny::downloadButton(ns("download"), "Download", class = "btn-primary")
  }

  shiny::modalDialog(
    title = "Export selected rows to CSV",
    shiny::p(rows_label(n), " will be saved."),
    location,
    shiny::textInput(ns("file_name"), "File name", value = CSV_DEFAULT_NAME, width = "100%"),
    shiny::uiOutput(ns("error")),
    footer = shiny::tagList(shiny::modalButton("Cancel"), action),
    easyClose = TRUE
  )
}
