#' Launch a cherryPicker app
#'
#' Starts one of the package's apps. Without `data`, the app asks the user to
#' upload a CSV or Parquet file and offers filtering first; this is the mode
#' used for hosted deployments (shinyapps.io, Posit Connect). With `data`, the
#' app starts with that dataset.
#'
#' @section Selecting points:
#' Drag on the plot to box-select points (lasso is in the plot toolbar);
#' click a point to select it, or click a red point to deselect it. Choose
#' "Remove from selection" above the plot to make box and lasso deselect.
#'
#' @section Exporting selections:
#' Selected rows can be exported while the app runs:
#'
#' - **Export to R** (local only) asks for an optional comment, then adds the
#'   selection to a list called `cherry_picker_output_list` in your R session.
#'   Each export is one element of the list: `data` (the selected rows),
#'   `comment` (`NA` if none was given), `row_ids` (the rows' numbers in the
#'   original data), `exported_at`, and `context`: the dataset's name, the
#'   plotted variables, the filters that were removing rows and how many rows
#'   had been removed. Exports add to an existing list, so earlier exports,
#'   even from earlier app runs, are kept.
#' - **Export to CSV** suggests the file name `cherry_picker_selections.csv`.
#'   Locally, you choose a folder and the file is saved there; existing files
#'   are never overwritten. When hosted, the file is downloaded through the
#'   browser.
#'
#' @section Dates:
#' Text columns are converted to dates (or date-times) only when every value
#' reads as one and contains a 4-digit year; a notification says which
#' columns were converted. Set `detect_dates = FALSE` to keep text as text.
#'
#' @param tool Which app to run. Currently only `"picker"`, the Cherry Picker
#'   scatter plot.
#' @param data Optional dataset (data.frame, tibble, tsibble, etc.).
#' @param local Whether the app runs on your own computer. Locally, selections
#'   can be exported straight to your R session and CSVs saved to a folder you
#'   choose. Defaults to `TRUE` in an interactive R session and `FALSE` when
#'   hosted. Never set it to `TRUE` for a hosted app: anyone using the app
#'   could then write files on the server.
#' @param detect_dates Whether to convert date-like text columns to dates.
#' @param data_name Name recorded for `data` in exports. Defaults to the
#'   expression passed as `data`.
#' @return A Shiny app object. It starts when printed, so calling `run_app()`
#'   at the console opens the app.
#' @export
#' @examples
#' \dontrun{
#' # upload mode
#' run_app()
#'
#' # with your own data
#' run_app("picker", data = mtcars)
#'
#' # after exporting to R and closing the app
#' cherry_picker_output_list[[1]]$data
#' cherry_picker_output_list[[1]]$comment
#' cherry_picker_output_list[[1]]$context
#' }
run_app <- function(tool = "picker", data = NULL, local = interactive(),
                    detect_dates = TRUE,
                    data_name = if (!is.null(data)) deparse1(substitute(data))) {
  if (isTRUE(local) && !interactive()) {
    warning(
      "run_app(local = TRUE) outside an interactive R session. If this app is ",
      "hosted, anyone using it can write files and objects on this machine.",
      call. = FALSE
    )
  }
  build_app(
    get_tool(tool),
    data = data,
    options = app_options(local = local, detect_dates = detect_dates),
    data_name = data_name
  )
}

#' Cherry Picker
#'
#' Explore a dataset you already have in R with the Cherry Picker app: choose
#' two columns, click, box or lasso points on the scatter plot to select them,
#' see their full rows in a table, export them to your R session or to CSV,
#' and remove them from the session (and restore them). See [run_app()] for
#' details.
#'
#' @param df A dataset (data.frame, tibble, tsibble, etc.) to explore.
#' @param detect_dates Whether to convert date-like text columns to dates.
#' @return A Shiny app object. It starts when printed, so calling
#'   `cherry_picker()` at the console opens the app.
#' @seealso [run_app()] to start the app in upload mode.
#' @export
#' @examples
#' \dontrun{
#' cherry_picker(mtcars)
#'
#' # after exporting to R and closing the app
#' cherry_picker_output_list
#' }
cherry_picker <- function(df, detect_dates = TRUE) {
  run_app("picker", data = df, detect_dates = detect_dates,
          data_name = deparse1(substitute(df)))
}

# Kept so existing deployments that call cherryPicker:::run_cherry_picker()
# keep working. New code should use run_app().
run_cherry_picker <- function() {
  run_app("picker")
}
