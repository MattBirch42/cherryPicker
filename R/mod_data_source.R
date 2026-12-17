#' Data source module
#'
#' Loads the dataset, either from a file the user uploads or from a data frame
#' passed in from R. Every dataset goes through `prepare_data()`; when text
#' columns are read as dates, a notification says which and how.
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
      shiny::fileInput(ns("file"), upload_label())
    ),
    shiny::column(
      width = 4,
      shiny::checkboxInput(ns("header"), "Data has Header", TRUE)
    )
  )
}

#' @param preloaded_data Optional data frame. If given, it is the dataset and
#'   uploads are not offered.
#' @param data_name Name to record for preloaded data (uploads use the file
#'   name).
#' @param detect_dates Whether to convert date-like text columns.
#' @return A list of reactives: `data`, the prepared data frame (`NULL` until
#'   a file is loaded), and `name`, the dataset's name. `data` fires on every
#'   load, even when the same file is loaded twice, so downstream modules can
#'   reset per dataset.
#' @noRd
mod_data_source_server <- function(id, preloaded_data = NULL, data_name = NULL,
                                   detect_dates = TRUE) {
  shiny::moduleServer(id, function(input, output, session) {
    # the load count makes each load a new value, even for identical data
    loaded <- shiny::reactiveVal(list(data = NULL, name = NULL, count = 0))

    load <- function(df, name) {
      df <- prepare_data(df, detect_dates = detect_dates)
      conversions <- attr(df, "date_conversions")
      attr(df, "date_conversions") <- NULL
      loaded(list(data = df, name = name, count = shiny::isolate(loaded()$count) + 1))
      if (length(conversions) > 0) {
        shiny::showNotification(describe_date_conversions(conversions),
                                type = "message", duration = 10)
      }
    }

    read_upload <- function() {
      df <- tryCatch(
        read_data_file(input$file$datapath, input$file$name, header = input$header),
        error = notify_error
      )
      if (!is.null(df)) load(df, input$file$name)
    }

    if (!is.null(preloaded_data)) load(preloaded_data, data_name)

    shiny::observeEvent(input$file, read_upload())
    # re-read the file when the header setting changes after an upload
    shiny::observeEvent(input$header, {
      shiny::req(input$file)
      read_upload()
    }, ignoreInit = TRUE)

    list(
      data = shiny::reactive(loaded()$data),
      name = shiny::reactive(loaded()$name)
    )
  })
}
