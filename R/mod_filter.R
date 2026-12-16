#' Filter module
#'
#' "Filter Data" and "Clear Filters" buttons, the filter dialog with a live
#' row count, and the "filter first?" prompt for large uploads.
#'
#' @param id Module id.
#' @param compact `TRUE` for small inline buttons (used in preloaded mode),
#'   `FALSE` for full-width buttons side by side.
#' @noRd
mod_filter_ui <- function(id, compact = FALSE) {
  ns <- shiny::NS(id)
  open_label <- shiny::HTML("Optional:<br>Filter Data")
  clear_label <- shiny::HTML("Optional:<br>Clear Filters")
  if (compact) {
    return(shiny::tagList(
      shiny::actionButton(ns("open"), open_label),
      shiny::actionButton(ns("clear"), clear_label)
    ))
  }
  shiny::fluidRow(
    shiny::column(width = 6, shiny::actionButton(ns("open"), open_label, width = "100%")),
    shiny::column(width = 6, shiny::actionButton(ns("clear"), clear_label, width = "100%"))
  )
}

#' @param data Reactive returning the full dataset (from the data source).
#' @param warn_large When `TRUE`, datasets over `LARGE_DATA_ROWS` rows get a
#'   prompt to filter before anything is shown.
#' @return A reactive returning the filtered data frame (`NULL` until the user
#'   has data to show).
#' @noRd
mod_filter_server <- function(id, data, warn_large = TRUE) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    filtered <- shiny::reactiveVal(NULL)

    # the values chosen in the filter dialog, keyed by column name
    chosen_values <- function(df) {
      cols <- user_columns(df)
      stats::setNames(lapply(cols, function(col) input[[filter_input_id(col)]]), cols)
    }

    show_all <- function() filtered(data())

    # ---- new dataset ----
    shiny::observeEvent(data(), {
      df <- data()
      if (warn_large && nrow(df) > LARGE_DATA_ROWS) {
        shiny::showModal(large_data_dialog(df, ns))
      } else {
        show_all()
      }
    })

    shiny::observeEvent(input$proceed, {
      shiny::removeModal()
      show_all()
    })

    # ---- filter dialog ----
    open_dialog <- function() {
      shiny::removeModal()
      df <- data()
      shiny::showModal(filter_dialog(ns))
      output$controls <- shiny::renderUI(filter_controls(df, ns))
    }
    shiny::observeEvent(input$open, open_dialog())
    shiny::observeEvent(input$filter_first, open_dialog())

    output$counter <- shiny::renderUI({
      df <- data()
      shiny::req(df)
      shown <- nrow(apply_filters(df, chosen_values(df)))
      shiny::tags$p(
        paste0("Filtered rows: ", shown, " / ", nrow(df)),
        style = "margin: 0; font-weight: bold;"
      )
    })

    shiny::observeEvent(input$apply, {
      shiny::removeModal()
      filtered(apply_filters(data(), chosen_values(data())))
    })

    shiny::observeEvent(input$cancel, {
      shiny::removeModal()
      show_all()
    })

    shiny::observeEvent(input$clear, show_all())

    shiny::reactive(filtered())
  })
}

#' Input id of the filter control for a column (before namespacing)
#' @noRd
filter_input_id <- function(col) {
  paste0("filter_", col)
}

#' One filter control per filterable column
#' @param ns Namespace function of the filter module.
#' @noRd
filter_controls <- function(df, ns = identity) {
  specs <- filter_specs(df)
  lapply(names(specs), function(col) filter_control(specs[[col]], ns(filter_input_id(col))))
}

#' Build the Shiny input for a filter spec (see `filter_spec()`)
#' @noRd
filter_control <- function(spec, input_id) {
  switch(
    spec$type,
    date_range = shiny::dateRangeInput(
      inputId = input_id, label = spec$label,
      start = spec$min, end = spec$max
    ),
    range = shiny::sliderInput(
      inputId = input_id, label = spec$label,
      min = spec$min, max = spec$max, value = c(spec$min, spec$max)
    ),
    choices = shiny::selectizeInput(
      inputId = input_id, label = spec$label,
      choices = spec$choices, selected = spec$choices, multiple = TRUE,
      options = list(plugins = list("remove_button"))
    ),
    stop("No filter control for spec type '", spec$type, "'", call. = FALSE)
  )
}

#' @noRd
filter_dialog <- function(ns) {
  shiny::modalDialog(
    title = "Filter Data",
    shiny::uiOutput(ns("controls")),
    footer = shiny::tagList(
      shiny::div(
        style = "flex-grow: 1; text-align: left;",
        shiny::uiOutput(ns("counter"), inline = TRUE)
      ),
      shiny::div(
        style = "flex-shrink: 0;",
        shiny::actionButton(ns("apply"), "Apply Filters"),
        shiny::actionButton(ns("cancel"), "Cancel Filters")
      )
    ),
    size = "l",
    easyClose = FALSE
  )
}

#' @noRd
large_data_dialog <- function(df, ns) {
  shiny::modalDialog(
    title = "Large Data Warning",
    shiny::p(
      paste0("Your dataset has ", nrow(df), " rows and ", ncol(df),
             " columns. Larger datasets may slow down the app. ",
             "Do you want to filter the data first?")
    ),
    footer = shiny::tagList(
      shiny::actionButton(ns("proceed"), "Proceed without filtering"),
      shiny::actionButton(ns("filter_first"), "Filter data")
    ),
    easyClose = FALSE
  )
}
