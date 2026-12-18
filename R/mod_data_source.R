#' Data source module
#'
#' Loads the dataset, either from a file the user uploads or from a data frame
#' passed in from R. Every dataset goes through `prepare_data()`; when text
#' columns are read as dates, a notification says which and how.
#'
#' Uploads are always offered. When the data came from R, a note says so and
#' that an upload replaces it. When removed rows, imputations or outlier rules
#' would be lost, the user confirms first.
#'
#' @param id Module id.
#' @noRd
mod_data_source_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("note")),
    shiny::fluidRow(
      shiny::column(width = 8, shiny::fileInput(ns("file"), upload_label(), width = "100%")),
      shiny::column(width = 4, shiny::checkboxInput(ns("header"), "Data has Header", TRUE))
    )
  )
}

#' @param preloaded_data Optional data frame to start with.
#' @param data_name Name to record for preloaded data (uploads use the file
#'   name).
#' @param detect_dates Whether to convert date-like text columns.
#' @param work Function returning a short description of the work a new
#'   dataset would clear (e.g. "3 removed rows"), or `NULL` when there is
#'   none.
#' @return A list of reactives: `data`, the prepared data frame (`NULL` until
#'   a file is loaded), `name`, the dataset's name, and `from_r`, whether the
#'   current data was passed in from R. `data` fires on every load, even when
#'   the same file is loaded twice, so downstream modules can reset per
#'   dataset.
#' @noRd
mod_data_source_server <- function(id, preloaded_data = NULL, data_name = NULL,
                                   detect_dates = TRUE, work = function() NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    # the load count makes each load a new value, even for identical data
    loaded <- shiny::reactiveVal(list(data = NULL, name = NULL, from_r = FALSE, count = 0))

    load <- function(df, name, from_r = FALSE) {
      df <- prepare_data(df, detect_dates = detect_dates)
      conversions <- attr(df, "date_conversions")
      attr(df, "date_conversions") <- NULL
      loaded(list(data = df, name = name, from_r = from_r,
                  count = shiny::isolate(loaded()$count) + 1))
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

    # ask before an upload clears the user's work
    upload <- function() {
      lost <- work()
      if (is.null(lost)) return(read_upload())
      shiny::showModal(shiny::modalDialog(
        title = "Replace the data?",
        shiny::p(sprintf("Loading %s clears %s.", input$file$name, lost)),
        footer = shiny::tagList(
          shiny::modalButton("Keep current data"),
          shiny::actionButton(ns("replace"), "Replace", class = "btn-danger")
        ),
        easyClose = TRUE
      ))
    }

    if (!is.null(preloaded_data)) load(preloaded_data, data_name, from_r = TRUE)

    shiny::observeEvent(input$file, upload())
    shiny::observeEvent(input$replace, {
      shiny::removeModal()
      read_upload()
    })
    # re-read the file when the header setting changes after an upload
    shiny::observeEvent(input$header, {
      shiny::req(input$file)
      upload()
    }, ignoreInit = TRUE)

    output$note <- shiny::renderUI({
      l <- loaded()
      if (is.null(l$data)) return(NULL)
      size <- sprintf("%s rows \u00d7 %d columns", format(nrow(l$data), big.mark = ","),
                      length(user_columns(l$data)))
      if (l$from_r) {
        shiny::div(
          class = "alert alert-info",
          shiny::strong("Data already imported from R"),
          sprintf(" (%s, %s).", if (is.null(l$name)) "unnamed" else l$name, size),
          " Upload a CSV or Parquet file below to replace it."
        )
      } else {
        shiny::div(class = "alert alert-success",
                   shiny::strong("Loaded "), sprintf("%s (%s).", l$name, size))
      }
    })

    list(
      data = shiny::reactive(loaded()$data),
      name = shiny::reactive(loaded()$name),
      from_r = shiny::reactive(loaded()$from_r)
    )
  })
}
