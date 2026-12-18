# A "tool" is one part of the app, shown as a tab: the picker, the
# statistics table, and later others. Every tool runs inside the same shell
# (app_shell.R), which handles loading, filtering and removing data. The
# tool only decides what to do with that data.
#
# To add a tool:
#   1. write tool_<name>.R with a function returning new_tool(...)
#   2. add it to available_tools() below
#   3. optionally add it to DEFAULT_TOOLS, or an exported launcher in
#      run_app.R

#' Define a tool
#'
#' @param id Short name, used with `run_app(tools = id)`. Also the tool's
#'   namespace: its inputs and outputs get ids like `"<id>-..."`.
#' @param title Title shown at the top of the app when this tool comes first.
#' @param tab_label Label of the tool's tab.
#' @param ui `function(id, options)` returning
#'   `list(sidebar = <tags>, main = <tags>)`. The shell places `sidebar` under
#'   the data and filter controls (shown while the tool's tab is open), and
#'   `main` in the tool's tab.
#' @param server `function(id, data, options)`, run as a Shiny module. `data`
#'   is a list:
#'   - `data$raw()`: the full dataset as loaded
#'   - `data$filtered()`: the dataset after the user's filters
#'   - `data$working()`: after filters and removed rows
#'   - `data$removals`: the shared removed rows (see `new_removals()`)
#'   - `data$imputed()`: the `impute_data()` result: kept rows plus removed
#'     rows with imputed values, and the details of each imputed value
#'   - `data$imputations`: the shared imputation recipes (see
#'     `new_imputations()`)
#'   - `data$outlier_rules`: the shared outlier rules (see
#'     `new_outlier_rules()`)
#'   - `data$filters()`: the filters removing rows, keyed by column
#'   - `data$name()`: the dataset's name (file name, or name in R)
#'
#'   The data frames carry the hidden `ROW_ID` column. `data$raw` fires
#'   once per load, so tools can reset state when a new dataset arrives.
#'
#' Both functions receive the same `options` (see `app_options()`), saying
#' whether the app runs locally and where exports to R go.
#' @return An object of class `cherry_tool`.
#' @noRd
new_tool <- function(id, title, ui, server, tab_label = title) {
  stopifnot(
    is.character(id), length(id) == 1,
    is.character(title), length(title) == 1,
    is.character(tab_label), length(tab_label) == 1,
    is.function(ui), is.function(server)
  )
  structure(
    list(id = id, title = title, tab_label = tab_label, ui = ui, server = server),
    class = "cherry_tool"
  )
}

#' All tools, keyed by id
#'
#' Each entry is a function returning a tool, so tools are only built when used.
#' @noRd
available_tools <- function() {
  list(
    picker = picker_tool,
    outliers = outliers_tool,
    impute = impute_tool,
    stats = stats_tool
  )
}

# Tools opened by run_app() and cherry_picker(), in tab order.
DEFAULT_TOOLS <- c("picker", "impute", "stats")
# Tools opened by cherry_picker_stats(), in tab order.
STATS_TOOLS <- c("outliers", "impute", "stats")

#' Look up a tool by id, or pass a tool object through
#' @noRd
get_tool <- function(tool) {
  if (inherits(tool, "cherry_tool")) return(tool)
  tools <- available_tools()
  if (!is.character(tool) || length(tool) != 1 || !tool %in% names(tools)) {
    stop(
      "Unknown tool. Available tools: ",
      paste0('"', names(tools), '"', collapse = ", "), ".",
      call. = FALSE
    )
  }
  tools[[tool]]()
}

#' Look up several tools
#' @param tools Tool ids, tool objects, or a list of both.
#' @return A list of `cherry_tool`s.
#' @noRd
get_tools <- function(tools) {
  if (inherits(tools, "cherry_tool")) return(list(tools))
  lapply(tools, get_tool)
}
