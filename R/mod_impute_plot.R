#' Imputation plot module
#'
#' The scatter plot with histograms, kept points grey and imputed ones blue
#' (see `make_imputation_scatter()`), with its own axis choices and an
#' information box to its right. Hovering over a point shows its row number
#' and, for imputed values, the original and imputed value and how it was
#' made; hovering over a bar shows its range and counts. The box keeps the
#' last thing hovered. Points cannot be selected here.
#'
#' @param id Module id.
#' @noRd
mod_impute_plot_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::checkboxInput(ns("show"), "Show plot", value = TRUE),
    shiny::conditionalPanel(
      "input.show", ns = ns,
      shiny::fluidRow(
        shiny::column(6, shiny::selectInput(ns("x"), "X-axis variable", choices = NULL)),
        shiny::column(6, shiny::selectInput(ns("y"), "Y-axis variable", choices = NULL))
      ),
      shiny::div(
        class = "impute-legend",
        shiny::span(class = "dot", style = sprintf("background: %s;", KEPT_COLOUR)), "Kept",
        shiny::span(class = "dot", style = sprintf("background: %s;", IMPUTED_COLOUR)), "Imputed"
      ),
      shiny::fluidRow(
        shiny::column(8, plotly::plotlyOutput(ns("plot"))),
        shiny::column(4, shiny::div(class = "impute-info", shiny::uiOutput(ns("info"))))
      )
    )
  )
}

#' @param result Reactive `impute_data()` result.
#' @noRd
mod_impute_plot_server <- function(id, result) {
  shiny::moduleServer(id, function(input, output, session) {
    source <- session$ns("plot")
    drawn <- shiny::reactiveVal(FALSE)
    zoom <- shiny::reactiveVal(list())
    hovered <- shiny::reactiveVal(NULL)

    # axis choices: numeric columns; imputed variables first by default
    shown_columns <- NULL
    shiny::observe({
      res <- result()
      choices <- numeric_columns(res$data)
      if (identical(choices, shown_columns)) return()
      shown_columns <<- choices
      preferred <- unique(c(intersect(names(res$recipes), choices), choices))
      for (axis in c("x", "y")) {
        current <- shiny::isolate(input[[axis]])
        default <- preferred[min(if (axis == "x") 1 else 2, length(preferred))]
        keep <- !is.null(current) && current %in% choices
        shiny::updateSelectInput(session, axis, choices = choices,
                                 selected = if (keep) current else default)
      }
    })
    # when a variable is first imputed, show it
    shiny::observeEvent(names(result()$recipes), {
      new <- setdiff(names(result()$recipes), c(input$x, input$y))
      if (length(new) > 0 && new[1] %in% shown_columns) {
        shiny::updateSelectInput(session, "x", selected = new[1])
      }
    }, ignoreInit = TRUE)

    plot_data <- shiny::reactive({
      shiny::req(input$x, input$y, input$x %in% names(result()$data),
                 input$y %in% names(result()$data))
      imputation_plot_data(result(), input$x, input$y)
    })

    output$plot <- plotly::renderPlotly({
      pd <- plot_data()
      shiny::validate(shiny::need(nrow(pd$kept) + nrow(pd$imputed) > 0, "No rows to show."))
      p <- make_imputation_scatter(pd, input$x, input$y, source = source,
                                   ranges = shiny::isolate(zoom()))
      drawn(TRUE)
      p
    })

    plot_event <- function(event, priority = "input") {
      shiny::req(drawn())
      plotly::event_data(event, source = source, priority = priority)
    }
    shiny::observeEvent(list(input$x, input$y), {
      zoom(list())
      hovered(NULL)
    })
    shiny::observeEvent(plot_event("plotly_relayout", "event"), {
      zoom(zoom_ranges(plot_event("plotly_relayout", "event"), zoom()))
    })

    # hovering sends many events; only the one the mouse settles on matters
    hover <- shiny::debounce(shiny::reactive(plot_event("plotly_hover")), 100)
    shiny::observeEvent(hover(), hovered(hover()))

    output$info <- shiny::renderUI({
      hover_info(hovered(), plot_data(), result()$details, input$x, input$y)
    })
  })
}

#' Contents of the information box for a hover event
#'
#' @param event plotly hover event data, or `NULL` before any hover.
#' @param pd The plot's `imputation_plot_data()`.
#' @param details `impute_data()` details.
#' @param xvar,yvar Plotted columns.
#' @return Tags for the box.
#' @noRd
hover_info <- function(event, pd, details, xvar, yvar) {
  if (is.null(event) || NROW(event) == 0) {
    return(shiny::helpText("Hover over a point to see its values."))
  }
  curve <- event$curveNumber[1]
  if (curve %in% c(IMPUTE_TRACES$kept, IMPUTE_TRACES$imputed)) {
    return(point_info(event$customdata[1], details, unique(c(xvar, yvar))))
  }
  if (curve %in% IMPUTE_TRACES$x_hist) return(bar_info(pd, xvar, "x", event$x[1]))
  if (curve %in% IMPUTE_TRACES$y_hist) return(bar_info(pd, yvar, "y", event$y[1]))
  NULL
}

#' Box contents for one point: row number, then original and imputed values
#' @noRd
point_info <- function(row_id, details, vars) {
  d <- details[details$row_id == row_id & details$variable %in% vars, , drop = FALSE]
  title <- shiny::tags$h5(paste("Row", row_id))
  if (nrow(d) == 0) return(shiny::tagList(title, shiny::p("Not imputed")))
  shiny::tagList(title, lapply(seq_len(nrow(d)), function(i) {
    shiny::div(
      class = "impute-value",
      shiny::tags$strong(d$variable[i]),
      shiny::div(sprintf("original %s, imputed %s",
                         detail_label(d$original[i], d$original_label[i]),
                         detail_label(d$imputed[i], d$imputed_label[i]))),
      shiny::div(class = if (d$fallback[i]) "text-warning" else "text-muted",
                 shiny::tags$small(d$note[i]))
    )
  }))
}

#' Box contents for one histogram bar: its range and counts
#' @param value The bar's centre, or its category.
#' @noRd
bar_info <- function(pd, var, axis, value) {
  bins <- pd$bins[[axis]]
  in_bar <- if (is.null(bins)) {
    function(v) as.character(v) %in% as.character(value)
  } else {
    lo <- bins$start + floor((as.numeric(value) - bins$start) / bins$size) * bins$size
    hi <- lo + bins$size
    function(v) !is.na(v) & v >= lo & v < hi
  }
  label <- if (is.null(bins)) as.character(value) else paste(format_value(lo), "to", format_value(hi))
  shiny::tagList(
    shiny::tags$h5(paste0(var, ": ", label)),
    shiny::p(sprintf("%d kept, %d imputed",
                     sum(in_bar(pd$kept[[var]])), sum(in_bar(pd$imputed[[var]]))))
  )
}

#' A number for the box: 6 significant digits, "missing" for NA
#' @noRd
format_value <- function(x) {
  if (is.na(x)) return("missing")
  format(signif(x, 6), big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
}
