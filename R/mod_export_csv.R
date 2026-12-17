#' "Export to CSV" module
#'
#' A button that opens a dialog for saving an export as CSV. What is saved,
#' and the suggested file name, is set by an `export_spec()`: selected rows
#' (`CSV_DEFAULT_NAME`) by default, or a statistics table.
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

#' @param content Reactive returning what to save: the selected rows (with
#'   `ROW_ID`) for the default spec.
#' @param local `TRUE` to save into a folder on this computer, `FALSE` to
#'   download through the browser.
#' @param spec An `export_spec()`.
#' @noRd
mod_export_csv_server <- function(id, content, local = TRUE, spec = rows_export_spec()) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    error_message <- shiny::reactiveVal(NULL)
    last_folder <- shiny::reactiveVal(getwd())

    shiny::observeEvent(input$open, {
      x <- content()
      if (spec$size(x) == 0) return(notify_nothing_to_export(spec))
      error_message(NULL)
      shiny::showModal(csv_dialog(ns, spec, spec$describe(x), local, last_folder()))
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
      x <- content()
      path <- tryCatch(
        write_export_csv(x, input$folder, input$file_name, spec),
        error = function(e) {
          error_message(conditionMessage(e))
          NULL
        }
      )
      if (is.null(path)) return()
      last_folder(dirname(path))
      shiny::removeModal()
      shiny::showNotification(
        sprintf("Saved %s to %s", tolower_first(spec$describe(x)), path),
        type = "message"
      )
    })

    # ---- hosted: download through the browser ----
    output$download <- shiny::downloadHandler(
      filename = function() csv_file_name(input$file_name, default = spec$file_name),
      content = function(file) spec$write_csv(content(), file)
    )
  })
}

#' @param description What will be saved, e.g. "3 rows".
#' @noRd
csv_dialog <- function(ns, spec, description, local, folder) {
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
    title = sprintf("Export %s to CSV", spec$what),
    shiny::p(description, " will be saved."),
    location,
    shiny::textInput(ns("file_name"), "File name", value = spec$file_name, width = "100%"),
    shiny::uiOutput(ns("error")),
    footer = shiny::tagList(shiny::modalButton("Cancel"), action),
    easyClose = TRUE
  )
}
