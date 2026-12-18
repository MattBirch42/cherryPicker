# The shell is the frame the tools run in: title, data loading, filtering,
# removed rows, tabs, footer and styling. It hands each tool its data and
# leaves the rest to it.
#
#   data source -> filter -> removals -> imputations -> each tool (one tab each)
#   (raw)          (filtered)  (working)  (imputed)
#
# Removals and imputations are shared, so they show on every tab.
# Each tool's ids are namespaced by the tool's id (e.g. "picker-scatter").

#' Build a Shiny app for one or more tools
#'
#' @param tools A `cherry_tool` (see `new_tool()`) or a list of them. With
#'   several, each gets a tab.
#' @param data Optional data frame. If given, the app starts with it and does
#'   not offer uploads.
#' @param options App options, see `app_options()`.
#' @param data_name Name recorded for `data` in exports.
#' @param stop_on_close Whether closing the browser tab stops the app, so
#'   `shiny::runApp()` returns. For local runs only: a hosted app serves many
#'   visitors.
#' @return A Shiny app object.
#' @noRd
build_app <- function(tools, data = NULL, options = app_options(), data_name = NULL,
                      stop_on_close = FALSE) {
  server <- app_server(tools, preloaded_data = data, options = options, data_name = data_name)
  shiny::shinyApp(
    ui = app_ui(tools, preloaded = !is.null(data), options = options),
    server = function(input, output, session) {
      if (stop_on_close) session$onSessionEnded(function() shiny::stopApp())
      server(input, output, session)
    }
  )
}

#' Options passed to every tool
#'
#' @param local `TRUE` when the app runs on the user's own computer, in their
#'   R session. Enables exporting to R and saving CSVs straight into a folder.
#'   `FALSE` when hosted; CSVs are then downloaded through the browser.
#' @param export_env Environment that "Export to R" writes to: a private
#'   store, never the user's workspace. `run_app()` returns its contents when
#'   the app closes.
#' @param detect_dates Whether date-like text columns are converted to dates.
#' @noRd
app_options <- function(local = interactive(), export_env = if (local) new_export_store(),
                        detect_dates = TRUE) {
  list(local = local, export_env = export_env, detect_dates = detect_dates)
}

#' A single tool or a list of tools, as a list
#' @noRd
as_tool_list <- function(tools) {
  if (inherits(tools, "cherry_tool")) tools <- list(tools)
  stopifnot(length(tools) > 0, all(vapply(tools, inherits, logical(1), "cherry_tool")))
  ids <- vapply(tools, `[[`, character(1), "id")
  if (anyDuplicated(ids)) stop("Each tool can only be added once.", call. = FALSE)
  stats::setNames(tools, ids)
}

#' The app's title: the first tool's
#' @noRd
app_title <- function(tools) {
  as_tool_list(tools)[[1]]$title
}

#' @noRd
app_ui <- function(tools, preloaded = FALSE, options = app_options()) {
  tools <- as_tool_list(tools)
  parts <- lapply(tools, function(tool) tool$ui(tool$id, options))

  # The Import tab comes first; each tool follows in its own tab. Every
  # sidebar is on the page; only the open tab's is shown. Until data is
  # loaded, the tools' tabs ask for it instead.
  first <- names(tools)[1]
  has_data <- "output.has_data"
  sidebar <- c(
    list(
      shiny::conditionalPanel(sprintf("input.tab === '%s'", IMPORT_TAB),
                              import_sidebar_ui(tools[[first]]$tab_label)),
      shiny::conditionalPanel(sprintf("input.tab !== '%s' && %s", IMPORT_TAB, has_data),
                              shiny::uiOutput("filter_status"))
    ),
    unname(lapply(names(tools), function(id) {
      shiny::conditionalPanel(sprintf("input.tab === '%s' && %s", id, has_data),
                              parts[[id]]$sidebar)
    }))
  )
  tabs <- c(
    list(shiny::tabPanel("Import", value = IMPORT_TAB,
                         shiny::div(style = "margin-top: 15px;", import_main_ui()))),
    unname(lapply(names(tools), function(id) {
      shiny::tabPanel(
        tools[[id]]$tab_label, value = id,
        shiny::div(
          style = "margin-top: 15px;",
          shiny::conditionalPanel(has_data, parts[[id]]$main),
          shiny::conditionalPanel(
            paste0("!", has_data),
            shiny::div(class = "alert alert-info",
                       "Import data first, on the Import tab.")
          )
        )
      )
    }))
  )
  main <- do.call(shiny::tabsetPanel, c(
    list(id = "tab", selected = if (preloaded) first else IMPORT_TAB),
    tabs
  ))

  title <- app_title(tools)
  shiny::fluidPage(
    theme = shinythemes::shinytheme("flatly"),
    shiny::tags$head(shiny::includeCSS(app_file("www", "cherrypicker.css"))),
    shiny::titlePanel(title),
    shiny::sidebarLayout(
      shiny::sidebarPanel(
        sidebar
      ),
      shiny::mainPanel(
        main,
        footer_ui(title, preloaded)
      )
    )
  )
}

#' Server for the tools inside the shell
#'
#' Each tool's server receives `data`, a list (see `new_tool()`).
#' @noRd
app_server <- function(tools, preloaded_data = NULL, options = app_options(), data_name = NULL) {
  tools <- as_tool_list(tools)
  function(input, output, session) {
    removals <- new_removals()
    imputations <- new_imputations()
    outlier_rules <- new_outlier_rules()

    source <- mod_data_source_server(
      "data", preloaded_data, data_name = data_name,
      detect_dates = !isFALSE(options$detect_dates),
      work = function() unsaved_work(removals, imputations, outlier_rules)
    )
    filter <- mod_filter_server("filter", source$data, warn_large = is.null(preloaded_data))

    output$has_data <- shiny::reactive(!is.null(source$data()))
    shiny::outputOptions(output, "has_data", suspendWhenHidden = FALSE)
    import_server(input, output, session, source, filter, first_tab = names(tools)[1])
    # row ids restart at 1 for every file, so a new dataset starts with
    # nothing removed or imputed. Outlier rules name columns, so they go too.
    shiny::observeEvent(source$data(), {
      removals$reset()
      imputations$reset()
      outlier_rules$reset()
    })

    mod_session_server("session", source$data, source$name, filter, removals, imputations,
                       outlier_rules)

    data <- list(
      raw = source$data,
      filtered = filter$data,
      working = removals$apply(filter$data),
      removals = removals,
      imputed = imputations$result(filter$data, removals$removed),
      imputations = imputations,
      outlier_rules = outlier_rules,
      filters = filter$applied,
      name = source$name
    )
    for (tool in tools) tool$server(tool$id, data, options)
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
