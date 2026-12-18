#' Filter module
#'
#' Filter controls drawn on the Import tab, one per column, with a live row
#' count and "Apply Filters" / "Clear Filters" buttons. Nothing is filtered
#' until Apply is pressed.
#'
#' The controls are redrawn for each dataset, after Clear and when a session
#' is loaded, each time with fresh input ids (`filter_<form>_<column>`), so
#' values left over from an earlier form or dataset can never leak in. They
#' start at the filters currently applied.
#'
#' @param id Module id.
#' @noRd
mod_filter_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("note")),
    shiny::uiOutput(ns("controls")),
    shiny::div(
      class = "cp-filter-bar",
      shiny::uiOutput(ns("counter"), inline = TRUE),
      shiny::actionButton(ns("apply"), "Apply Filters", class = "btn-primary"),
      shiny::actionButton(ns("clear"), "Clear Filters")
    )
  )
}

#' @param data Reactive returning the full dataset (from the data source).
#' @param warn_large When `TRUE`, datasets over `LARGE_DATA_ROWS` rows get a
#'   note suggesting filtering first.
#' @return A list: reactives `data`, the filtered data frame (`NULL` until
#'   data is loaded), and `applied`, the filters currently removing rows,
#'   keyed by column (see `active_filters()`); and `set(values)`, which
#'   applies filter values directly, e.g. from a saved session.
#' @noRd
mod_filter_server <- function(id, data, warn_large = TRUE) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    filtered <- shiny::reactiveVal(NULL)
    applied <- shiny::reactiveVal(list())
    # the drawn form: its number (part of every input id) and its specs
    form <- shiny::reactiveVal(NULL)

    draw <- function() {
      df <- shiny::isolate(data())
      old <- shiny::isolate(form())
      form(list(number = if (is.null(old)) 1 else old$number + 1, specs = filter_specs(df)))
    }

    # the values chosen in the form, keyed by column name
    chosen_values <- function() {
      f <- form()
      if (is.null(f)) return(list())
      present <- names(input)
      cols <- names(f$specs)
      values <- lapply(seq_along(cols), function(i) {
        input_id <- filter_input_id(f$number, i)
        # not drawn yet: no filter
        if (!input_id %in% present) return(NULL)
        control_value(f$specs[[i]], input[[input_id]])
      })
      stats::setNames(values, cols)
    }

    apply_values <- function(values) {
      df <- shiny::isolate(data())
      filtered(apply_filters(df, values))
      applied(active_filters(df, values))
    }

    show_all <- function() {
      applied(list())
      filtered(shiny::isolate(data()))
    }

    # ---- new dataset: everything shown, fresh controls ----
    shiny::observeEvent(data(), {
      show_all()
      draw()
    })

    output$note <- shiny::renderUI({
      df <- data()
      shiny::req(df)
      if (warn_large && nrow(df) > LARGE_DATA_ROWS) {
        shiny::div(
          class = "text-warning", style = "margin-bottom: 10px;",
          sprintf(paste("This dataset has %s rows. Larger datasets may slow down the app;",
                        "filtering first can help."), format(nrow(df), big.mark = ","))
        )
      }
    })

    output$controls <- shiny::renderUI({
      f <- form()
      shiny::req(f)
      if (length(f$specs) == 0) return(shiny::helpText("No columns can be filtered."))
      controls <- filter_controls(f$specs, f$number, ns, shiny::isolate(applied()))
      # three controls per row
      rows <- split(controls, ceiling(seq_along(controls) / 3))
      unname(lapply(rows, function(r) {
        shiny::fluidRow(unname(lapply(r, function(ctl) shiny::column(4, ctl))))
      }))
    })

    output$counter <- shiny::renderUI({
      df <- data()
      shiny::req(df)
      shown <- nrow(apply_filters(df, chosen_values()))
      shiny::tags$span(
        sprintf("Rows kept: %s / %s", format(shown, big.mark = ","),
                format(nrow(df), big.mark = ",")),
        style = "font-weight: bold; margin-right: 10px;"
      )
    })

    shiny::observeEvent(input$apply, {
      shiny::req(data())
      apply_values(chosen_values())
    })

    shiny::observeEvent(input$clear, {
      shiny::req(data())
      show_all()
      draw()
    })

    list(
      data = shiny::reactive(filtered()),
      applied = shiny::reactive(applied()),
      set = function(values) {
        apply_values(values)
        draw()
      }
    )
  })
}

#' Input id of a filter control (before namespacing)
#'
#' Ids are numbered rather than named after columns, so any column name works.
#' @param number Form number.
#' @param i Position of the column among the form's filters.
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
#' @param number Form number.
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
      min = spec$min, max = spec$max, value = range_value, width = "100%"
    ),
    choices = shiny::selectizeInput(
      inputId = input_id, label = spec$label,
      choices = spec$choices,
      selected = if (is.null(value)) spec$choices else value,
      multiple = TRUE, width = "100%",
      options = list(plugins = list("remove_button"))
    ),
    search = shiny::textInput(
      inputId = input_id,
      label = paste0(spec$label, ", ", spec$n_values, " distinct values"),
      value = if (is.null(value)) "" else value$text,
      placeholder = "Rows containing this text (blank for all)",
      width = "100%"
    ),
    stop("No filter control for spec type '", spec$type, "'", call. = FALSE)
  )
}
