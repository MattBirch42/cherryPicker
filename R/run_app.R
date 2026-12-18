#' Launch a cherryPicker app
#'
#' Starts one of the package's apps. Without `data`, the app opens on the
#' Import tab, where the user uploads a CSV or Parquet file; this is the mode
#' used for hosted deployments (shinyapps.io, Posit Connect). With `data`, the
#' app starts with that dataset and opens on the first tool's tab.
#'
#' @section Import tab:
#' The first tab of every app. Upload a file (with data from R, a note says
#' so and an upload replaces it; if that would clear removed rows,
#' imputations or outlier rules, you are asked first), then optionally filter
#' it: one control per column, a live row count, and "Apply Filters" /
#' "Clear Filters". A preview and a column summary (type, missing and
#' distinct values) follow. Save and load sessions from its sidebar. Other
#' tabs say when filters are on.
#'
#' @section Selecting points:
#' Drag on the plot to box-select points (lasso is in the plot toolbar);
#' click a point to select it, or click a selected point (a red cross) to
#' deselect it. Click a
#' histogram bar to select all its points, and again to deselect them. Choose
#' "Remove from selection" above the plot to make box and lasso deselect.
#'
#' @section Exporting selections:
#' Selected rows can be exported while the app runs:
#'
#' - **Export to R** (local only) asks for an optional comment, then keeps
#'   the selection. When you close the app, every export of the run is
#'   returned (see Value), and [cherry_picker_exports()] returns them too.
#'   Each selection is one element of `$selections`: `data` (the selected
#'   rows), `comment` (`NA` if none was given), `row_ids` (the rows' numbers
#'   in the original data), `exported_at`, and `context`: the dataset's name,
#'   the plotted variables, the filters that were removing rows and how many
#'   rows had been removed. Nothing is written to your workspace.
#' - **Export to CSV** suggests the file name `cherry_picker_selections.csv`.
#'   Locally, you choose a folder and the file is saved there; existing files
#'   are never overwritten. When hosted, the file is downloaded through the
#'   browser.
#'
#' @section Imputation tab:
#' Rows removed on the Picker tab can be filled in with new values. Choose
#' variables and a method (mean, median, grouped mean or median, most common
#' value, linear regression, linear interpolation, last value carried forward, next
#' value carried back, or a random draw), then "Impute". Each variable has
#' one method; values are learned from the kept rows only and follow later
#' removals and filters. The tab shows how close each imputation came to the
#' removed values, and a plot of kept (grey) and imputed (blue) points: hover
#' over a point to see its original and imputed value. "Export to R" keeps
#' the data in `$imputed` of the returned exports (`data` with a
#' `<variable>_imputed` flag column per imputed variable, `imputations`,
#' `accuracy`, `row_ids`, `comment`, `exported_at`, `context`); "Export to
#' CSV" suggests `cherry_picker_imputed.csv`.
#'
#' @section Sessions:
#' On the Import tab, "Save Session" downloads the filters, removed rows,
#' imputations and outlier rules as a JSON file; "Load Session" restores them
#' for the same data later.
#'
#' @section Statistics tab:
#' Choose numeric columns and statistics (counts, mean, median, quartiles,
#' spread, skewness, excess kurtosis and three outlier counts; hover over a
#' statistic for its definition). The table shows each statistic for the
#' full data (after filters) and, once points have been removed on the
#' Picker tab, after removals, with the change, and with imputed values once
#' something has been imputed. "Export to R" keeps the table
#' and an optional comment in `$stats` of the returned exports: each holds
#' `table`, `comment`, `exported_at` and `context`. "Export to CSV" suggests
#' `cherry_picker_stats.csv`.
#'
#' @section Dates:
#' Text columns are converted to dates (or date-times) only when every value
#' reads as one and contains a 4-digit year; a notification says which
#' columns were converted. Set `detect_dates = FALSE` to keep text as text.
#'
#' @param tools Which tools to show, one tab each, in order: `"picker"` (the
#'   scatter plot), `"outliers"` (points flagged by outlier tests, see
#'   [cherry_picker_stats()]), `"impute"` (imputation) and `"stats"` (the statistics
#'   table). All three by default; `"picker"` alone gives the picker without
#'   tabs.
#' @param data Optional dataset (data.frame, tibble, tsibble, etc.).
#' @param local Whether the app runs on your own computer. Locally, selections
#'   can be exported straight to your R session and CSVs saved to a folder you
#'   choose. Defaults to `TRUE` in an interactive R session and `FALSE` when
#'   hosted. Never set it to `TRUE` for a hosted app: anyone using the app
#'   could then write files on the server.
#' @param detect_dates Whether to convert date-like text columns to dates.
#' @param data_name Name recorded for `data` in exports. Defaults to the
#'   expression passed as `data`.
#' @return In an interactive R session, the app opens and R waits. When you
#'   close the app's browser tab, the app stops and returns, invisibly, the
#'   exports made with "Export to R": a list with `selections`, `imputed` and
#'   `stats`, each a list of exports (empty if there were none). Assign the
#'   result to keep it, e.g. `out <- cherry_picker(mtcars)`.
#'
#'   Otherwise (a hosted deployment, or a script), a Shiny app object, which
#'   the host serves.
#' @export
#' @examples
#' if (interactive()) {
#' # upload mode
#' run_app()
#'
#' # with your own data; exports are returned when you close the app
#' out <- run_app(data = mtcars)
#' out$selections[[1]]$data
#' out$selections[[1]]$comment
#' out$selections[[1]]$context
#' out$stats[[1]]$table
#'
#' # the picker alone, without the Statistics tab
#' run_app("picker", data = mtcars)
#' }
run_app <- function(tools = DEFAULT_TOOLS, data = NULL, local = interactive(),
                    detect_dates = TRUE,
                    data_name = if (!is.null(data)) deparse1(substitute(data))) {
  if (isTRUE(local) && !interactive()) {
    warning(
      "run_app(local = TRUE) outside an interactive R session. If this app is ",
      "hosted, anyone using it can write files on this machine.",
      call. = FALSE
    )
  }
  options <- app_options(local = local, detect_dates = detect_dates)
  app <- build_app(
    get_tools(tools),
    data = data,
    options = options,
    data_name = data_name,
    stop_on_close = interactive()
  )
  if (!interactive()) return(app)
  shiny::runApp(app)
  invisible(collect_exports(options$export_env))
}

#' Cherry Picker
#'
#' Explore a dataset you already have in R with the Cherry Picker app: choose
#' two columns, click, box or lasso points on the scatter plot to select them,
#' see their full rows in a table, export them to your R session or to CSV,
#' and remove them from the session (and restore them). The Statistics tab
#' compares descriptive statistics before and after removals. See
#' [run_app()] for details.
#'
#' @param df A dataset (data.frame, tibble, tsibble, etc.) to explore.
#' @param detect_dates Whether to convert date-like text columns to dates.
#' @return The exports made with "Export to R", returned invisibly when you
#'   close the app (see [run_app()]).
#' @seealso [run_app()] to start the app in upload mode;
#'   [cherry_picker_exports()] for the last run's exports.
#' @export
#' @examples
#' if (interactive()) {
#' out <- cherry_picker(mtcars)
#'
#' # after exporting to R and closing the app
#' out$selections
#' }
cherry_picker <- function(df, detect_dates = TRUE) {
  run_app(data = df, detect_dates = detect_dates, data_name = deparse1(substitute(df)))
}

#' Cherry Picker Stats
#'
#' The Cherry Picker app with outlier tests instead of hand-picking. On the
#' Outliers tab, add rules (a test, its variables and thresholds); points
#' they flag turn red on the plot, which shows each rule's cut-offs. Flagged
#' rows can be exported, or removed; the rules then run again on the rows
#' left, so outliers can be removed in rounds. The Imputation and Statistics
#' tabs work as in [cherry_picker()].
#'
#' @section Outlier tests:
#' One variable:
#' - **IQR fences (Tukey)**: below Q1 - k IQR or above Q3 + k IQR (k = 1.5).
#' - **Robust z-score**: |0.6745 (x - median) / MAD| above 3.5.
#' - **z-score**: more than z standard deviations from the mean (z = 3).
#' - **Percentile trim**: outside chosen percentiles (1 and 99).
#' - **Fixed bounds**: outside a minimum and maximum you set.
#' - **Generalised ESD (Rosner)**: up to a set number of outliers, at a
#'   significance level (0.05); assumes roughly normal data.
#' - **Hampel filter**: far from the median of neighbouring values, in the
#'   order of a chosen column; for series.
#'
#' Two variables (x and y):
#' - **Regression residuals**: standardised residuals of y on x beyond z (3).
#' - **Mahalanobis distance**: outside the ellipse holding a chosen share
#'   (0.999) of a two-variable normal cloud.
#'
#' One-variable tests can flag both sides, high values only or low values
#' only. Flagged points are red crosses; cut-off lines are clipped to the
#' plotted data, so a far-off threshold does not squash the plot. A row is
#' flagged when it breaks any rule, or, if chosen, every rule.
#' Exports record the rules in their `context`, with `removal_rounds`: each
#' removed row's round and the rules that flagged it (also shown under "View
#' removed rows"). Saved sessions keep the rules.
#'
#' @inheritParams cherry_picker
#' @return The exports made with "Export to R", returned invisibly when you
#'   close the app (see [run_app()]).
#' @seealso [cherry_picker()] to pick points by hand; [run_app()] with
#'   `tools = c("outliers", "impute", "stats")` for upload mode.
#' @export
#' @examples
#' if (interactive()) {
#' cherry_picker_stats(mtcars)
#' }
cherry_picker_stats <- function(df, detect_dates = TRUE) {
  run_app(STATS_TOOLS, data = df, detect_dates = detect_dates,
          data_name = deparse1(substitute(df)))
}

# Kept so existing deployments that call cherryPicker:::run_cherry_picker()
# keep working. New code should use run_app().
run_cherry_picker <- function() {
  run_app()
}
