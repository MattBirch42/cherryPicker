#' Prepare a dataset for the apps
#'
#' Converts to a plain data frame, adds the hidden row id column (see
#' `ROW_ID`) and converts date-like text columns to `Date`. Every dataset goes
#' through this once, whether uploaded or passed in from R.
#'
#' @param df A data frame, tibble, tsibble, etc.
#' @return A data frame.
#' @noRd
prepare_data <- function(df) {
  df <- as.data.frame(df)
  df[[ROW_ID]] <- seq_len(nrow(df))
  detect_and_convert_dates(df)
}

#' Columns the user can see and pick
#'
#' All columns except the hidden row id.
#'
#' @param df A data frame.
#' @return Character vector of column names.
#' @noRd
user_columns <- function(df) {
  setdiff(names(df), ROW_ID)
}
