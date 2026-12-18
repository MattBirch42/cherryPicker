# The "Export to R" / "Export to CSV" button pair, shared by every tool that
# exports. The UI and server must be called with the same namespace: the
# buttons' ids are "export_r" and "export_csv" inside it.

#' Export buttons, side by side; CSV only when R export is unavailable
#'
#' @param ns The tool's namespace function.
#' @param to_r Whether to show "Export to R"; see `can_export_to_r()`.
#' @noRd
export_buttons_ui <- function(ns, to_r) {
  csv <- mod_export_csv_ui(ns("export_csv"))
  buttons <- if (to_r) {
    shiny::fluidRow(
      shiny::column(6, mod_export_r_ui(ns("export_r"))),
      shiny::column(6, csv)
    )
  } else {
    csv
  }
  shiny::div(style = "margin: 10px 0;", buttons)
}

#' Servers for the export buttons
#'
#' Call inside a tool's module server.
#'
#' @param content Reactive returning what to export.
#' @param options App options, see `app_options()`.
#' @param context Reactive returning an `export_context()`.
#' @param spec An `export_spec()`.
#' @noRd
export_buttons_server <- function(content, options, context = shiny::reactive(NULL),
                                  spec = rows_export_spec()) {
  mod_export_csv_server("export_csv", content, local = options$local, spec = spec)
  if (can_export_to_r(options)) {
    mod_export_r_server("export_r", content, env = options$export_env,
                        context = context, spec = spec)
  }
}

#' Export context for a tab
#'
#' The `export_context()` every tab stores with its exports: dataset name,
#' active filters and the number of removed rows, from the shell's `data`.
#' Call it inside a reactive.
#'
#' @param data The shell's data list (see `app_shell.R`).
#' @param variables The columns the tab is using.
#' @noRd
tool_export_context <- function(data, variables) {
  export_context(
    dataset = data$name(),
    variables = variables,
    filters = data$filters(),
    rows_removed = length(data$removals$removed())
  )
}

#' Whether "Export to R" is available: only when running locally
#' @noRd
can_export_to_r <- function(options) {
  isTRUE(options$local) && is.environment(options$export_env)
}
