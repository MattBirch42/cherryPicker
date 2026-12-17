# Exporting selections, to the R session or to CSV.
#
# An export holds the selected rows as the user sees them: every column
# except the hidden row id. Exports to R are stored in a list (see
# EXPORT_OBJECT_NAME). Each element is one export:
#
#   list(
#     data        = <data frame of the selected rows>,
#     comment     = <the user's comment, or NA>,
#     row_ids     = <row numbers of those rows in the original data>,
#     exported_at = <time of export>,
#     context     = <what the user was looking at; see export_context()>
#   )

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
  comment <- trimws(if (is.null(comment)) "" else comment)
  list(
    data = export_data(rows),
    comment = if (nzchar(comment)) comment else NA_character_,
    row_ids = rows[[ROW_ID]],
    exported_at = time,
    context = context
  )
}

#' What the user was looking at when exporting
#'
#' @param dataset Dataset name: the uploaded file's name, or the name of the
#'   data passed in from R.
#' @param variables Named list of the plotted columns, e.g. `list(x =, y =)`.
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
      "An object called '", name, "' already exists in your R session and ",
      "is not an export list. Rename or remove it, then export again.",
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
#' Creates the list on first use, so exports made earlier, even in an earlier
#' app run, are kept.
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
#' Drops any folder part, falls back to `CSV_DEFAULT_NAME` when blank and
#' adds `.csv` when missing.
#' @noRd
csv_file_name <- function(name) {
  name <- trimws(basename(if (is.null(name)) "" else name))
  if (!nzchar(name)) return(CSV_DEFAULT_NAME)
  if (!grepl("\\.csv$", name, ignore.case = TRUE)) name <- paste0(name, ".csv")
  name
}

#' Write selected rows to a CSV file
#' @noRd
write_rows_csv <- function(rows, path) {
  utils::write.csv(export_data(rows), path, row.names = FALSE)
}

#' Save selected rows as a CSV file in a folder
#'
#' Never overwrites an existing file.
#'
#' @return The full path of the new file.
#' @noRd
write_selection_csv <- function(rows, folder, file_name = CSV_DEFAULT_NAME) {
  folder <- trimws(if (is.null(folder)) "" else folder)
  if (!nzchar(folder) || !dir.exists(folder)) {
    stop("Folder not found: '", folder, "'.", call. = FALSE)
  }
  file_name <- csv_file_name(file_name)
  path <- file.path(folder, file_name)
  if (file.exists(path)) {
    stop("'", file_name, "' already exists in that folder. Choose another name.",
         call. = FALSE)
  }
  write_rows_csv(rows, path)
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
