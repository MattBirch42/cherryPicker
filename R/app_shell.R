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
#' @return A Shiny app object.
#' @noRd
build_app <- function(tool, data = NULL, options = app_options()) {
  shiny::shinyApp(
    ui = app_ui(tool, preloaded = !is.null(data), options = options),
    server = app_server(tool, preloaded_data = data, options = options)
  )
}

#' Options passed to every tool
#'
#' @param local `TRUE` when the app runs on the user's own computer, in their
#'   R session. Enables exporting to R and saving CSVs straight into a folder.
#'   `FALSE` when hosted; CSVs are then downloaded through the browser.
#' @param export_env Environment that "Export to R" writes to.
#' @noRd
app_options <- function(local = interactive(), export_env = if (local) globalenv()) {
  list(local = local, export_env = export_env)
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
        footer_ui(preloaded)
      )
    )
  )
}

#' @noRd
app_server <- function(tool, preloaded_data = NULL, options = app_options()) {
  function(input, output, session) {
    raw <- mod_data_source_server("data", preloaded_data)
    filtered <- mod_filter_server("filter", raw, warn_large = is.null(preloaded_data))
    tool$server("tool", list(raw = raw, filtered = filtered), options)
  }
}

#' Copyright and link line under the plot
#' @noRd
footer_ui <- function(preloaded = FALSE) {
  credit <- if (preloaded) {
    "Cherry Picker \u00a9 2025 Matt Birch"
  } else {
    "Cherry Picker (Powered by cherryPicker Package) \u00a9 2025 Matt Birch"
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
