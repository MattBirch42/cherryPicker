#' Filter module
#'
#' "Filter Data" and "Clear Filters" buttons, the filter dialog with a live
#' row count, and the "filter first?" prompt for large uploads.
#'
#' The dialog opens with the filters currently applied, so they can be
#' adjusted rather than rebuilt. Each opening uses fresh input ids, so values
#' left over from an earlier dialog or dataset can never leak in.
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
#' @return A list: reactives `data`, the filtered data frame (`NULL` until
#'   the user has data to show), and `applied`, the filters currently
#'   removing rows, keyed by column (see `active_filters()`); and
#'   `set(values)`, which applies filter values without the dialog.
#' @noRd
mod_filter_server <- function(id, data, warn_large = TRUE) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    filtered <- shiny::reactiveVal(NULL)
    applied <- shiny::reactiveVal(list())
    # the open dialog: its number (part of every input id) and its specs
    dialog <- shiny::reactiveVal(NULL)

    # the values chosen in the dialog, keyed by column name
    chosen_values <- function() {
      d <- dialog()
      if (is.null(d)) return(list())
      present <- names(input)
      cols <- names(d$specs)
      values <- lapply(seq_along(cols), function(i) {
        input_id <- filter_input_id(d$number, i)
        # not drawn yet: no filter
        if (!input_id %in% present) return(NULL)
        control_value(d$specs[[i]], input[[input_id]])
      })
      stats::setNames(values, cols)
    }

    show_all <- function() {
      applied(list())
      filtered(data())
    }

    # ---- new dataset ----
    shiny::observeEvent(data(), {
      df <- data()
      if (warn_large && nrow(df) > LARGE_DATA_ROWS) {
        applied(list())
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
      shiny::req(df)
      number <- if (is.null(dialog())) 1 else dialog()$number + 1
      specs <- filter_specs(df)
      dialog(list(number = number, specs = specs))
      current <- applied()
      shiny::showModal(filter_dialog(ns))
      output$controls <- shiny::renderUI(filter_controls(specs, number, ns, current))
    }
    shiny::observeEvent(input$open, open_dialog())
    shiny::observeEvent(input$filter_first, open_dialog())

    output$counter <- shiny::renderUI({
      df <- data()
      shiny::req(df)
      shown <- nrow(apply_filters(df, chosen_values()))
      shiny::tags$p(
        paste0("Filtered rows: ", shown, " / ", nrow(df)),
        style = "margin: 0; font-weight: bold;"
      )
    })

    shiny::observeEvent(input$apply, {
      shiny::removeModal()
      values <- chosen_values()
      filtered(apply_filters(data(), values))
      applied(active_filters(data(), values))
    })

    shiny::observeEvent(input$cancel, {
      shiny::removeModal()
      show_all()
    })

    shiny::observeEvent(input$clear, show_all())

    list(
      data = shiny::reactive(filtered()),
      applied = shiny::reactive(applied()),
      # apply filter values directly, e.g. from a saved session
      set = function(values) {
        df <- shiny::isolate(data())
        filtered(apply_filters(df, values))
        applied(active_filters(df, values))
      }
    )
  })
}

#' Input id of a filter control (before namespacing)
#'
#' Ids are numbered rather than named after columns, so any column name works.
#' @param number Dialog number.
#' @param i Position of the column among the dialog's filters.
#' @noRd
filter_input_id <- function(number, i) {
  paste0("filter_", number, "_", i)
}

#' Turn a control's input into a filter value (see `filter_keep()`)
#'
#' An emptied list of choices means "keep none"; a blank search means "no
#' filter".
#' @noRd
control_value <- function(spec, value) {
  switch(
    spec$type,
    choices = if (is.null(value)) character(0) else value,
    search = text_search(value),
    value
  )
}

#' One filter control per filterable column
#'
#' @param specs From `filter_specs()`.
#' @param number Dialog number.
#' @param ns Namespace function of the filter module.
#' @param current Filters currently applied, keyed by column; their controls
#'   start at those values.
#' @noRd
filter_controls <- function(specs, number = 1, ns = identity, current = list()) {
  cols <- names(specs)
  lapply(seq_along(cols), function(i) {
    filter_control(specs[[i]], ns(filter_input_id(number, i)), current[[cols[i]]])
  })
}

#' Build the Shiny input for a filter spec (see `filter_spec()`)
#'
#' @param value Optional starting value; `NULL` for "no filter".
#' @noRd
filter_control <- function(spec, input_id, value = NULL) {
  range_value <- if (is.null(value)) c(spec$min, spec$max) else value
  switch(
    spec$type,
    date_range = shiny::dateRangeInput(
      inputId = input_id, label = spec$label,
      start = range_value[1], end = range_value[2]
    ),
    datetime_range = shiny::sliderInput(
      inputId = input_id, label = spec$label,
      min = spec$min, max = spec$max, value = range_value,
      timeFormat = "%Y-%m-%d %H:%M", timezone = spec$timezone, width = "100%"
    ),
    range = shiny::sliderInput(
      inputId = input_id, label = spec$label,
      min = spec$min, max = spec$max, value = range_value
    ),
    choices = shiny::selectizeInput(
      inputId = input_id, label = spec$label,
      choices = spec$choices,
      selected = if (is.null(value)) spec$choices else value,
      multiple = TRUE,
      options = list(plugins = list("remove_button"))
    ),
    search = shiny::textInput(
      inputId = input_id,
      label = paste0(spec$label, ", ", spec$n_values, " distinct values"),
      value = if (is.null(value)) "" else value$text,
      placeholder = "Show rows containing this text (blank for all)",
      width = "100%"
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
