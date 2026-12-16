#' Launch a cherryPicker app
#'
#' Starts one of the package's apps. Without `data`, the app asks the user to
#' upload a CSV or Parquet file and offers filtering first; this is the mode
#' used for hosted deployments (shinyapps.io, Posit Connect). With `data`, the
#' app starts with that dataset.
#'
#' @param tool Which app to run. Currently only `"picker"`, the Cherry Picker
#'   scatter plot.
#' @param data Optional dataset (data.frame, tibble, tsibble, etc.).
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
#' }
run_app <- function(tool = "picker", data = NULL) {
  build_app(get_tool(tool), data = data)
}

#' Cherry Picker
#'
#' Explore a dataset you already have in R with the Cherry Picker app: choose
#' two columns, click or lasso points on the scatter plot to select them,
#' then download the selected rows.
#'
#' @param df A dataset (data.frame, tibble, tsibble, etc.) to explore.
#' @return A Shiny app object. It starts when printed, so calling
#'   `cherry_picker()` at the console opens the app.
#' @seealso [run_app()] to start the app in upload mode.
#' @export
#' @examples
#' \dontrun{
#' cherry_picker(mtcars)
#' }
cherry_picker <- function(df) {
  run_app("picker", data = df)
}

# Kept so existing deployments that call cherryPicker:::run_cherry_picker()
# keep working. New code should use run_app().
run_cherry_picker <- function() {
  run_app("picker")
}
