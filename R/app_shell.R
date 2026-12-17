# The shell is the frame every tool runs in: title, data loading, filtering,
# footer and styling. It hands the tool its data and leaves the rest to it.
#
#   data source -> filter -> tool
#   (raw data)     (filtered data)

#' Build a Shiny app for a tool
#'
#' @param tool A `cherry_tool` (see `new_tool()`).
#' @param data Optional data frame. If given, the app starts with it and does
#'   not offer uploads.
#' @param options App options, see `app_options()`.
#' @param data_name Name recorded for `data` in exports.
#' @return A Shiny app object.
#' @noRd
build_app <- function(tool, data = NULL, options = app_options(), data_name = NULL) {
  shiny::shinyApp(
    ui = app_ui(tool, preloaded = !is.null(data), options = options),
    server = app_server(tool, preloaded_data = data, options = options, data_name = data_name)
  )
}

#' Options passed to every tool
#'
#' @param local `TRUE` when the app runs on the user's own computer, in their
#'   R session. Enables exporting to R and saving CSVs straight into a folder.
#'   `FALSE` when hosted; CSVs are then downloaded through the browser.
#' @param export_env Environment that "Export to R" writes to.
#' @param detect_dates Whether date-like text columns are converted to dates.
#' @noRd
app_options <- function(local = interactive(), export_env = if (local) globalenv(),
                        detect_dates = TRUE) {
  list(local = local, export_env = export_env, detect_dates = detect_dates)
}

#' @noRd
app_ui <- function(tool, preloaded = FALSE, options = app_options()) {
  tool_ui <- tool$ui("tool", options)
  shiny::fluidPage(
    theme = shinythemes::shinytheme("flatly"),
    shiny::tags$head(shiny::includeCSS(app_file("www", "cherrypicker.css"))),
    shiny::titlePanel(tool$title),
    shiny::sidebarLayout(
      shiny::sidebarPanel(
        mod_data_source_ui("data", preloaded = preloaded),
        mod_filter_ui("filter", compact = preloaded),
        tool_ui$sidebar
      ),
      shiny::mainPanel(
        tool_ui$main,
        footer_ui(tool$title, preloaded)
      )
    )
  )
}

#' Server for a tool inside the shell
#'
#' The tool's server receives `data`, a list of reactives:
#' `raw` (as loaded), `filtered` (after filters), `filters` (the filters
#' removing rows) and `name` (the dataset's name).
#' @noRd
app_server <- function(tool, preloaded_data = NULL, options = app_options(), data_name = NULL) {
  function(input, output, session) {
    source <- mod_data_source_server("data", preloaded_data, data_name = data_name,
                                     detect_dates = !isFALSE(options$detect_dates))
    filter <- mod_filter_server("filter", source$data, warn_large = is.null(preloaded_data))
    tool$server(
      "tool",
      list(raw = source$data, filtered = filter$data, filters = filter$applied, name = source$name),
      options
    )
  }
}

#' Copyright and link line under the plot
#' @noRd
footer_ui <- function(title, preloaded = FALSE) {
  credit <- if (preloaded) {
    paste(title, COPYRIGHT)
  } else {
    paste(title, "(Powered by cherryPicker Package)", COPYRIGHT)
  }
  line_style <- "font-size: 0.7em; color: gray; margin: 0;"
  shiny::tags$div(
    style = "margin-top:20px;",
    shiny::tags$p(credit, style = line_style),
    shiny::tags$p(GITHUB_URL, style = line_style)
  )
}

#' Path to a file shipped in the package's inst/ folder
#' @noRd
app_file <- function(...) {
  system.file(..., package = "cherryPicker", mustWork = TRUE)
}
