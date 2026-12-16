#' Detect and convert date columns
#'
#' Scans a data frame for text columns that hold date-like strings and
#' converts them to `Date`. A column is converted when at least 5 of its first
#' 10 non-missing values parse with one of `date_formats()`. Values that still
#' fail to parse are tried as Excel serial numbers.
#'
#' @param df A data frame.
#' @return The data frame with date-like columns converted to `Date`.
#' @noRd
detect_and_convert_dates <- function(df) {
  for (col in user_columns(df)) {
    vec <- df[[col]]
    if (!is.character(vec)) next

    fmt <- guess_date_format(vec)
    if (is.null(fmt)) next

    # convert to Date before the Excel fallback, so Excel serials (days)
    # are not written into a date-time vector and misread as seconds
    parsed <- as.Date(suppressWarnings(lubridate::parse_date_time(vec, orders = fmt)))
    df[[col]] <- fill_excel_dates(parsed, vec)
  }
  df
}

#' Date formats tried, in order, by `detect_and_convert_dates()`
#' @noRd
date_formats <- function() {
  c("ymd", "mdy", "dmy", "Ymd", "Y/m/d", "m/d/Y", "d/m/Y")
}

#' First date format that parses at least 5 of a column's first 10 values
#'
#' @param vec Character vector.
#' @return A format string, or `NULL` if none fits.
#' @noRd
guess_date_format <- function(vec) {
  sample_vals <- utils::head(stats::na.omit(vec), 10)
  if (length(sample_vals) == 0) return(NULL)
  for (fmt in date_formats()) {
    parsed <- suppressWarnings(lubridate::parse_date_time(sample_vals, orders = fmt))
    if (sum(!is.na(parsed)) >= 5) return(fmt)
  }
  NULL
}

#' Fill unparsed dates from Excel serial numbers
#'
#' @param parsed `Date` vector with `NA` where parsing failed.
#' @param raw The original text values.
#' @return `parsed`, with `NA`s replaced where `raw` is a number.
#' @noRd
fill_excel_dates <- function(parsed, raw) {
  if (!anyNA(parsed)) return(parsed)
  excel_dates <- as.Date(suppressWarnings(as.numeric(raw)), origin = "1899-12-30")
  fill <- is.na(parsed) & !is.na(excel_dates)
  parsed[fill] <- excel_dates[fill]
  parsed
}
