#' Data source module
#'
#' Loads the dataset, either from a file the user uploads or from a data frame
#' passed in from R. Every dataset goes through `prepare_data()`.
#'
#' @param id Module id.
#' @param preloaded `TRUE` when the app was started with data from R. The
#'   upload controls are then replaced by a short note.
#' @noRd
mod_data_source_ui <- function(id, preloaded = FALSE) {
  ns <- shiny::NS(id)
  if (preloaded) {
    return(shiny::helpText("Using preloaded dataset"))
  }
  shiny::fluidRow(
    shiny::column(
      width = 8,
      shiny::fileInput(ns("file"), "Upload csv or parquet file")
    ),
    shiny::column(
      width = 4,
      shiny::checkboxInput(ns("header"), "Data has Header", TRUE)
    )
  )
}

#' @param preloaded_data Optional data frame. If given, it is the dataset and
#'   uploads are not offered.
#' @return A reactive returning the prepared data frame (`NULL` until a file
#'   is loaded). It fires on every load, even when the same file is uploaded
#'   twice, so downstream modules can reset per dataset.
#' @noRd
mod_data_source_server <- function(id, preloaded_data = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    # the load count makes each load a new value, even for identical data
    loaded <- shiny::reactiveVal(list(
      data = if (!is.null(preloaded_data)) prepare_data(preloaded_data),
      count = 0
    ))

    shiny::observeEvent(input$file, {
      df <- tryCatch(
        read_data_file(input$file$datapath, input$file$name, header = input$header),
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error")
          NULL
        }
      )
      if (is.null(df)) return()
      loaded(list(data = prepare_data(df), count = loaded()$count + 1))
    })

    shiny::reactive(loaded()$data)
  })
}
