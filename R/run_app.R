#' Launch a cherryPicker app
#'
#' Starts one of the package's apps. Without `data`, the app asks the user to
#' upload a CSV or Parquet file and offers filtering first; this is the mode
#' used for hosted deployments (shinyapps.io, Posit Connect). With `data`, the
#' app starts with that dataset.
#'
#' @section Exporting selections:
#' Selected rows can be exported while the app runs:
#'
#' - **Export to R** (local only) asks for an optional comment, then adds the
#'   selection to a list called `cherry_picker_output_list` in your R session.
#'   Each export is one element of the list: `data` (the selected rows),
#'   `comment` (`NA` if none was given), `row_ids` (the rows' numbers in the
#'   original data) and `exported_at`. Exports add to an existing list, so
#'   earlier exports, even from earlier app runs, are kept.
#' - **Export to CSV** suggests the file name `cherry_picker_selections.csv`.
#'   Locally, you choose a folder and the file is saved there; existing files
#'   are never overwritten. When hosted, the file is downloaded through the
#'   browser.
#'
#' @param tool Which app to run. Currently only `"picker"`, the Cherry Picker
#'   scatter plot.
#' @param data Optional dataset (data.frame, tibble, tsibble, etc.).
#' @param local Whether the app runs on your own computer. Locally, selections
#'   can be exported straight to your R session and CSVs saved to a folder you
#'   choose. Defaults to `TRUE` in an interactive R session and `FALSE` when
#'   hosted.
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
#' }
run_app <- function(tool = "picker", data = NULL, local = interactive()) {
  build_app(get_tool(tool), data = data, options = app_options(local = local))
}

#' Cherry Picker
#'
#' Explore a dataset you already have in R with the Cherry Picker app: choose
#' two columns, click or lasso points on the scatter plot to select them, see
#' their full rows in a table, and export them to your R session or to CSV.
#' See [run_app()] for details of the exports.
#'
#' @param df A dataset (data.frame, tibble, tsibble, etc.) to explore.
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
cherry_picker <- function(df) {
  run_app("picker", data = df)
}

# Kept so existing deployments that call cherryPicker:::run_cherry_picker()
# keep working. New code should use run_app().
run_cherry_picker <- function() {
  run_app("picker")
}
