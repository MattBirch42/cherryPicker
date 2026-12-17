# A "tool" is one variant of the app: today the picker, later a statistics
# version and others. Every tool runs inside the same shell (app_shell.R),
# which handles loading and filtering data. The tool only decides what to do
# with the filtered data.
#
# To add a tool:
#   1. write tool_<name>.R with a function returning new_tool(...)
#   2. add it to available_tools() below
#   3. optionally add an exported launcher in run_app.R

#' Define a tool
#'
#' @param id Short name, used with `run_app(tool = id)`.
#' @param title Title shown at the top of the app.
#' @param ui `function(id, options)` returning
#'   `list(sidebar = <tags>, main = <tags>)`. The shell places `sidebar` under
#'   the data and filter controls, and `main` above the footer.
#' @param server `function(id, data, options)`, run as a Shiny module. `data`
#'   is a list of reactives:
#'   - `data$raw()`: the full dataset as loaded
#'   - `data$filtered()`: the dataset after the user's filters
#'   - `data$filters()`: the filters removing rows, keyed by column
#'   - `data$name()`: the dataset's name (file name, or name in R)
#'
#'   `raw` and `filtered` carry the hidden `ROW_ID` column. `data$raw` fires
#'   once per load, so tools can reset state when a new dataset arrives.
#'
#' Both functions receive the same `options` (see `app_options()`), saying
#' whether the app runs locally and where exports to R go.
#' @return An object of class `cherry_tool`.
#' @noRd
new_tool <- function(id, title, ui, server) {
  stopifnot(
    is.character(id), length(id) == 1,
    is.character(title), length(title) == 1,
    is.function(ui), is.function(server)
  )
  structure(
    list(id = id, title = title, ui = ui, server = server),
    class = "cherry_tool"
  )
}

#' All tools, keyed by id
#'
#' Each entry is a function returning a tool, so tools are only built when used.
#' @noRd
available_tools <- function() {
  list(
    picker = picker_tool
  )
}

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
