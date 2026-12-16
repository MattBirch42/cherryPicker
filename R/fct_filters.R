# Filtering is split in two halves that dispatch on the same column classes:
#
#   filter_spec(x, name)   describes the control a column gets
#                          (type, label, range or choices)
#   filter_keep(x, value)  says which rows survive the value the user chose
#
# To give a new column class its own filter (for example POSIXct date-times),
# add a filter_spec and a filter_keep method for that class, and, if it needs
# a new kind of control, a case in filter_control() in mod_filter.R.

#' Describe the filter control for one column
#'
#' @param x The column.
#' @param name The column name.
#' @return A list with `type`, `label` and type-specific fields, or `NULL` when
#'   the column cannot be filtered (for example, all values missing).
#' @noRd
filter_spec <- function(x, name) {
  UseMethod("filter_spec")
}

#' @export
#' @noRd
filter_spec.Date <- function(x, name) {
  rng <- suppressWarnings(range(x, na.rm = TRUE))
  if (!all(is.finite(rng))) return(NULL)
  new_filter_spec("date_range", x, name, min = rng[1], max = rng[2])
}

#' @export
#' @noRd
filter_spec.default <- function(x, name) {
  if (is.numeric(x)) {
    vmin <- suppressWarnings(min(x, na.rm = TRUE))
    vmax <- suppressWarnings(max(x, na.rm = TRUE))
    if (!is.finite(vmin) || !is.finite(vmax)) return(NULL)
    return(new_filter_spec("range", x, name, min = vmin, max = vmax))
  }
  new_filter_spec("choices", x, name, choices = sort(unique(x)))
}

#' @noRd
new_filter_spec <- function(type, x, name, ...) {
  na_pct <- round(mean(is.na(x)) * 100, 1)
  label <- sprintf("%s (%s, %s%% NA)", name, paste(class(x), collapse = "/"), na_pct)
  list(type = type, label = label, ...)
}

#' Filter specs for every user-visible column of a data frame
#'
#' @param df A data frame.
#' @return Named list of specs; columns that cannot be filtered are left out.
#' @noRd
filter_specs <- function(df) {
  cols <- user_columns(df)
  specs <- stats::setNames(lapply(cols, function(col) filter_spec(df[[col]], col)), cols)
  Filter(Negate(is.null), specs)
}

#' Which values of a column pass a filter
#'
#' Missing values always pass.
#'
#' @param x The column.
#' @param value The value chosen in the filter control.
#' @return Logical vector, one per element of `x`.
#' @noRd
filter_keep <- function(x, value) {
  UseMethod("filter_keep")
}

#' @export
#' @noRd
filter_keep.Date <- function(x, value) {
  if (length(value) != 2 || anyNA(value)) return(rep(TRUE, length(x)))
  is.na(x) | (x >= value[1] & x <= value[2])
}

#' @export
#' @noRd
filter_keep.default <- function(x, value) {
  if (is.numeric(x)) {
    if (length(value) != 2 || !all(is.finite(value))) return(rep(TRUE, length(x)))
    return(is.na(x) | (x >= value[1] & x <= value[2]))
  }
  is.na(x) | x %in% value
}

#' Apply filter values to a data frame
#'
#' @param df A data frame.
#' @param values Named list of filter values, keyed by column name. Columns
#'   without a value (or with `NULL`) are not filtered.
#' @return The rows of `df` that pass every filter.
#' @noRd
apply_filters <- function(df, values) {
  if (is.null(df)) return(NULL)
  keep <- rep(TRUE, nrow(df))
  for (col in user_columns(df)) {
    value <- values[[col]]
    if (is.null(value)) next
    keep <- keep & filter_keep(df[[col]], value)
  }
  df[keep, , drop = FALSE]
}
