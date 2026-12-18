# Exporting, to the R session or to CSV.
#
# Two kinds of thing are exported, each described by an "export spec" (see
# export_spec()), so the same export modules handle both:
#
# - Selected rows (rows_export_spec()): the rows as the user sees them, every
#   column except the hidden row id. Stored in EXPORT_OBJECT_NAME:
#
#     list(
#       data        = <data frame of the selected rows>,
#       comment     = <the user's comment, or NA>,
#       row_ids     = <row numbers of those rows in the original data>,
#       exported_at = <time of export>,
#       context     = <what the user was looking at; see export_context()>
#     )
#
# - Statistics tables (stats_export_spec()), stored in
#   STATS_EXPORT_OBJECT_NAME:
#
#     list(
#       table       = <stats_table(): full data, after removals, imputed>,
#       comment, exported_at, context  (as above)
#     )
#
# - Imputed data (imputed_export_spec()), stored in
#   IMPUTED_EXPORT_OBJECT_NAME:
#
#     list(
#       data        = <kept and imputed rows, with <var>_imputed flags>,
#       imputations = <description of each variable's method>,
#       accuracy    = <imputation_accuracy()>,
#       row_ids, comment, exported_at, context  (as above)
#     )

#' Describe one kind of export
#'
#' @param object_name Name of the list in the R session that exports go to.
#' @param file_name File name suggested for CSVs.
#' @param what What is exported, for dialog titles ("selected rows").
#' @param item What one export in the list is called ("selection").
#' @param size Function of the exported content returning its size: zero
#'   means there is nothing to export.
#' @param describe Function of the content returning a short description,
#'   e.g. "3 rows".
#' @param nothing_message Shown when there is nothing to export.
#' @param new_entry `function(content, comment, context)` building one entry
#'   for the export list.
#' @param write_csv `function(content, path)` writing the content as CSV.
#' @noRd
export_spec <- function(object_name, file_name, what, item, size, describe,
                        nothing_message, new_entry, write_csv) {
  structure(
    list(object_name = object_name, file_name = file_name, what = what, item = item,
         size = size, describe = describe, nothing_message = nothing_message,
         new_entry = new_entry, write_csv = write_csv),
    class = "cherry_export_spec"
  )
}

#' Export spec for selected rows
#' @noRd
rows_export_spec <- function() {
  export_spec(
    object_name = EXPORT_OBJECT_NAME,
    file_name = CSV_DEFAULT_NAME,
    what = "selected rows",
    item = "selection",
    size = nrow,
    describe = function(rows) rows_label(nrow(rows)),
    nothing_message = NOTHING_SELECTED_MESSAGE,
    new_entry = function(rows, comment, context) new_export_entry(rows, comment, context),
    write_csv = write_rows_csv
  )
}

#' Export spec for statistics tables
#' @noRd
stats_export_spec <- function() {
  export_spec(
    object_name = STATS_EXPORT_OBJECT_NAME,
    file_name = STATS_CSV_DEFAULT_NAME,
    what = "statistics table",
    item = "table",
    size = nrow,
    describe = function(table) {
      n <- nrow(table)
      sprintf("A table of %d statistic%s", n, if (n == 1) "" else "s")
    },
    nothing_message = "Choose at least one variable and one statistic first.",
    new_entry = function(table, comment, context) new_stats_export_entry(table, comment, context),
    write_csv = function(table, path) utils::write.csv(table, path, row.names = FALSE)
  )
}

#' Export spec for imputed data
#'
#' Exports every row (kept and imputed) with a `<variable>_imputed` flag
#' column per imputed variable.
#' @noRd
imputed_export_spec <- function() {
  export_spec(
    object_name = IMPUTED_EXPORT_OBJECT_NAME,
    file_name = IMPUTED_CSV_DEFAULT_NAME,
    what = "imputed data",
    item = "dataset",
    size = function(result) nrow(result$details),
    describe = function(result) {
      sprintf("%s, with %d imputed value%s", rows_label(nrow(result$data)),
              nrow(result$details), if (nrow(result$details) == 1) "" else "s")
    },
    nothing_message = "Nothing imputed yet: remove points on the Picker tab, then choose variables and Impute.",
    new_entry = function(result, comment, context) new_imputed_export_entry(result, comment, context),
    write_csv = function(result, path) {
      utils::write.csv(export_data(add_imputed_flags(result)), path, row.names = FALSE)
    }
  )
}

#' Build one imputed-data export entry
#'
#' @param result An `impute_data()` result.
#' @inheritParams new_export_entry
#' @noRd
new_imputed_export_entry <- function(result, comment = "", context = NULL, time = Sys.time()) {
  list(
    data = export_data(add_imputed_flags(result)),
    imputations = vapply(result$recipes, describe_recipe, character(1)),
    accuracy = imputation_accuracy(result),
    row_ids = result$data[[ROW_ID]],
    comment = clean_comment(comment),
    exported_at = time,
    context = context
  )
}

#' Build one statistics export entry
#'
#' @param table A `stats_table()`.
#' @inheritParams new_export_entry
#' @noRd
new_stats_export_entry <- function(table, comment = "", context = NULL, time = Sys.time()) {
  list(
    table = table,
    comment = clean_comment(comment),
    exported_at = time,
    context = context
  )
}

#' A blank comment becomes NA
#' @noRd
clean_comment <- function(comment) {
  comment <- trimws(if (is.null(comment)) "" else comment)
  if (nzchar(comment)) comment else NA_character_
}

#' Selected rows without the hidden row id column
#' @noRd
export_data <- function(rows) {
  rows[setdiff(names(rows), ROW_ID)]
}

#' Build one export entry
#'
#' @param rows Selected rows, including the `ROW_ID` column.
#' @param comment Optional comment. Blank comments are stored as `NA`.
#' @param context Optional list from `export_context()`.
#' @param time Time of export.
#' @noRd
new_export_entry <- function(rows, comment = "", context = NULL, time = Sys.time()) {
  list(
    data = export_data(rows),
    comment = clean_comment(comment),
    row_ids = rows[[ROW_ID]],
    exported_at = time,
    context = context
  )
}

#' What the user was looking at when exporting
#'
#' @param dataset Dataset name: the uploaded file's name, or the name of the
#'   data passed in from R.
#' @param variables The columns in use: the plotted ones, e.g.
#'   `list(x =, y =)`, or the ones statistics were computed for.
#' @param filters Named list of the filters that were removing rows, keyed by
#'   column (see `active_filters()`).
#' @param rows_removed Number of rows removed from the session.
#' @noRd
export_context <- function(dataset = NULL, variables = list(), filters = list(),
                           rows_removed = 0) {
  list(
    dataset = if (is.null(dataset)) NA_character_ else dataset,
    variables = variables,
    filters = lapply(filters, function(v) {
      if (inherits(v, "cherry_text_search")) paste0("contains: ", v$text) else v
    }),
    rows_removed = rows_removed
  )
}

#' Current export list in an environment
#'
#' @return The list, or an empty list if there is none yet. Errors if an
#'   object with that name exists but is not an export list, so it is never
#'   overwritten.
#' @noRd
read_export_list <- function(env, name = EXPORT_OBJECT_NAME) {
  if (!exists(name, envir = env, inherits = FALSE)) return(list())
  current <- get(name, envir = env, inherits = FALSE)
  if (!is.list(current) || is.data.frame(current)) {
    stop(
      "The export store's '", name, "' entry already exists and is not an ",
      "export list, so it was not overwritten.",
      call. = FALSE
    )
  }
  current
}

#' Number the next export will get
#' @noRd
next_export_number <- function(env, name = EXPORT_OBJECT_NAME) {
  length(read_export_list(env, name)) + 1
}

#' Append an export entry to the list in `env`
#'
#' Creates the list on first use; later exports in the same app run are
#' added to it.
#'
#' @return The number of the new entry.
#' @noRd
add_export <- function(entry, env, name = EXPORT_OBJECT_NAME) {
  current <- read_export_list(env, name)
  current[[length(current) + 1]] <- entry
  assign(name, current, envir = env)
  length(current)
}

#' Clean up a CSV file name typed by the user
#'
#' Drops any folder part, falls back to `default` when blank and adds `.csv`
#' when missing.
#' @noRd
csv_file_name <- function(name, default = CSV_DEFAULT_NAME) {
  name <- trimws(basename(if (is.null(name)) "" else name))
  if (!nzchar(name)) return(default)
  if (!grepl("\\.csv$", name, ignore.case = TRUE)) name <- paste0(name, ".csv")
  name
}

#' Write selected rows to a CSV file
#' @noRd
write_rows_csv <- function(rows, path) {
  utils::write.csv(export_data(rows), path, row.names = FALSE)
}

#' Save an export as a CSV file in a folder
#'
#' Never overwrites an existing file.
#'
#' @param content What to save: selected rows, or whatever `spec` exports.
#' @param spec An `export_spec()`; says how to write `content` and the
#'   default file name.
#' @return The full path of the new file.
#' @noRd
write_export_csv <- function(content, folder, file_name = NULL, spec = rows_export_spec()) {
  folder <- trimws(if (is.null(folder)) "" else folder)
  if (!nzchar(folder) || !dir.exists(folder)) {
    stop("Folder not found: '", folder, "'.", call. = FALSE)
  }
  file_name <- csv_file_name(file_name, default = spec$file_name)
  path <- file.path(folder, file_name)
  if (file.exists(path)) {
    stop("'", file_name, "' already exists in that folder. Choose another name.",
         call. = FALSE)
  }
  spec$write_csv(content, path)
  normalizePath(path)
}

#' Whether a native folder picker is available on this computer
#' @noRd
folder_dialog_available <- function() {
  rstudio_dialog_available() ||
    .Platform$OS.type == "windows" ||
    isTRUE(capabilities("tcltk"))
}

#' Open a native folder picker
#'
#' Uses the RStudio dialog when running in RStudio, otherwise the Windows
#' dialog, otherwise Tk.
#'
#' @param default Folder the dialog starts in.
#' @return The chosen folder, or `NULL` if cancelled or no dialog is
#'   available.
#' @noRd
choose_folder <- function(default = getwd()) {
  folder <- if (rstudio_dialog_available()) {
    rstudioapi::selectDirectory(path = default)
  } else if (.Platform$OS.type == "windows") {
    # looked up at run time: choose.dir only exists in Windows builds of R
    choose_dir <- get("choose.dir", envir = asNamespace("utils"))
    choose_dir(default = default)
  } else if (isTRUE(capabilities("tcltk"))) {
    tcltk::tk_choose.dir(default = default)
  }
  if (length(folder) != 1 || is.na(folder) || !nzchar(folder)) return(NULL)
  folder
}

#' @noRd
rstudio_dialog_available <- function() {
  requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()
}

#' "1 row" / "12 rows"
#' @noRd
rows_label <- function(n) {
  paste(n, if (n == 1) "row" else "rows")
}

#' Prepare selected rows for display in a table
#'
#' Drops the row id, keeps at most `max_rows` rows and turns dates and list
#' columns into text, because Shiny tables cannot show them.
#'
#' @return List with `data` (rows to show) and `total` (rows selected).
#' @noRd
display_rows <- function(rows, max_rows = SELECTED_TABLE_MAX_ROWS) {
  data <- utils::head(export_data(rows), max_rows)
  is_time <- vapply(data, function(col) inherits(col, c("Date", "POSIXt")), logical(1))
  data[is_time] <- lapply(data[is_time], format)
  is_list <- vapply(data, is.list, logical(1))
  data[is_list] <- lapply(data[is_list], function(col) vapply(col, toString, character(1)))
  list(data = data, total = nrow(rows))
}

# ---- Export store ----------------------------------------------------------
#
# "Export to R" never writes to the user's workspace (CRAN policy). Each local
# app run gets a private store; run_app() returns its contents when the app
# closes, and cherry_picker_exports() returns the last run's, in case the app
# was interrupted before it could return.

# Package-level state: the store of the latest local run.
export_state <- new.env(parent = emptyenv())

#' A new, empty export store, remembered as the latest one
#' @noRd
new_export_store <- function() {
  store <- new.env(parent = emptyenv())
  export_state$last <- store
  store
}

#' Everything exported to a store, as a list
#'
#' @return A list of class `cherry_exports` with `selections`, `imputed` and
#'   `stats`: each a list of export entries, empty when nothing was exported.
#' @noRd
collect_exports <- function(store) {
  names <- c(EXPORT_OBJECT_NAME, IMPUTED_EXPORT_OBJECT_NAME, STATS_EXPORT_OBJECT_NAME)
  out <- lapply(names, function(n) {
    if (is.environment(store)) read_export_list(store, n) else list()
  })
  structure(stats::setNames(out, names), class = "cherry_exports")
}

#' @export
print.cherry_exports <- function(x, ...) {
  counts <- lengths(unclass(x))
  if (sum(counts) == 0) {
    cat("No exports.\n")
  } else {
    cat("cherryPicker exports:\n")
    for (n in names(counts)) cat(sprintf("  $%-10s %d\n", n, counts[[n]]))
  }
  invisible(x)
}

#' Exports from the last app run
#'
#' Returns what "Export to R" kept during the most recent app run in this R
#' session. The app also returns these when it closes (see [run_app()]); use
#' this if the app was stopped some other way, for example with Esc in the
#' console.
#'
#' @return A list with `selections`, `imputed` and `stats`, each a list of
#'   exports (empty if there were none). See [run_app()] for what each export
#'   holds.
#' @export
#' @examples
#' cherry_picker_exports()
cherry_picker_exports <- function() {
  collect_exports(export_state$last)
}