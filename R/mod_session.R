#' Save and load session module
#'
#' "Save Session" downloads the filters, removed rows, imputations and outlier
#' rules as a
#' JSON file (see `fct_session.R`); "Load Session" restores them from such a
#' file, after checking it was saved for the same data.
#'
#' @param id Module id.
#' @noRd
mod_session_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::fluidRow(
    style = "margin-top: 5px;",
    shiny::column(6, shiny::downloadButton(ns("save"), "Save Session", style = "width: 100%;")),
    shiny::column(6, shiny::actionButton(ns("open"), "Load Session", icon = shiny::icon("folder-open"),
                                         width = "100%"))
  )
}

#' @param data Reactive data as loaded (with `ROW_ID`).
#' @param name Reactive dataset name.
#' @param filter The filter module's return value (see `mod_filter_server()`).
#' @param removals Shared removals from `new_removals()`.
#' @param imputations Shared imputations from `new_imputations()`.
#' @param outlier_rules Shared outlier rules from `new_outlier_rules()`.
#' @noRd
mod_session_server <- function(id, data, name, filter, removals, imputations,
                               outlier_rules = new_outlier_rules()) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$save <- shiny::downloadHandler(
      filename = function() SESSION_FILE_NAME,
      content = function(file) {
        state <- session_state(data(), name(), filter$applied(), removals$batches(),
                               imputations$recipes(), outlier_rules$rules(),
                               outlier_rules$combine())
        writeLines(session_to_json(state), file, useBytes = TRUE)
      }
    )

    shiny::observeEvent(input$open, {
      if (is.null(data())) {
        return(shiny::showNotification("Load the data first, then its session.", type = "warning"))
      }
      shiny::showModal(shiny::modalDialog(
        title = "Load a saved session",
        shiny::p("Restores filters, removed rows, imputations and outlier rules saved for this data. ",
                 "They replace the current ones."),
        shiny::fileInput(ns("file"), NULL, accept = c(".json", "application/json"),
                         placeholder = SESSION_FILE_NAME),
        footer = shiny::modalButton("Cancel"),
        easyClose = TRUE
      ))
    })

    shiny::observeEvent(input$file, {
      loaded <- tryCatch(
        check_session(read_session(input$file$datapath), data()),
        error = notify_error
      )
      if (is.null(loaded)) return()
      filter$set(loaded$filters)
      removals$load(loaded$batches)
      imputations$reset(loaded$recipes)
      outlier_rules$reset(loaded$rules, loaded$combine)
      shiny::removeModal()
      shiny::showNotification(describe_session(loaded), type = "message")
    })
  })
}
