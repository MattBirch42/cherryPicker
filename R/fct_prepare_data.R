#' Prepare a dataset for the apps
#'
#' Converts to a plain data frame, adds the hidden row id column (see
#' `ROW_ID`) and, optionally, converts date-like text columns. Every dataset
#' goes through this once, whether uploaded or passed in from R.
#'
#' A user column that happens to be called `ROW_ID` is kept, renamed to
#' `".row_uid_original"`.
#'
#' @param df A data frame, tibble, tsibble, etc.
#' @param detect_dates Whether to convert date-like text columns (see
#'   `detect_and_convert_dates()`).
#' @return A data frame. If dates were converted, the attribute
#'   `"date_conversions"` describes them.
#' @noRd
prepare_data <- function(df, detect_dates = TRUE) {
  df <- as.data.frame(df)
  clash <- names(df) == ROW_ID
  if (any(clash)) {
    new_name <- utils::tail(make.unique(c(names(df), paste0(ROW_ID, "_original"))), 1)
    names(df)[clash] <- new_name
  }
  df[[ROW_ID]] <- seq_len(nrow(df))
  if (detect_dates) df <- detect_and_convert_dates(df)
  df
}

#' Columns the user can see
#'
#' All columns except the hidden row id.
#'
#' @param df A data frame.
#' @return Character vector of column names.
#' @noRd
user_columns <- function(df) {
  setdiff(names(df), ROW_ID)
}

#' Columns that can be put on a plot axis
#'
#' User columns holding plain values; list columns (nested data) are left out.
#' @noRd
plot_columns <- function(df) {
  cols <- user_columns(df)
  cols[vapply(df[cols], is.atomic, logical(1))]
}
