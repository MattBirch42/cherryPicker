# Date detection is deliberately cautious: a text column is only converted
# when every non-missing value can be read as a date (or date-time), so no
# value is ever lost. Rules:
#
#   - each text value must contain a 4-digit year (so codes like "12-05-33"
#     and version numbers are left alone)
#   - plain numbers are only allowed as Excel serial dates, inside
#     EXCEL_SERIAL_RANGE, and only alongside real date text (so a column of
#     ids like "20210315" is left alone)
#   - year-first, month-first and day-first are all tried; when both
#     month-first and day-first fit every value, month-first is used and the
#     conversion is flagged as ambiguous
#   - values with a time of day become date-times (POSIXct, UTC)

#' Detect and convert date columns
#'
#' @param df A data frame.
#' @return The data frame with date-like text columns converted to `Date` or
#'   `POSIXct`. When any column was converted, the attribute
#'   `"date_conversions"` lists them (see `guess_date_parser()`).
#' @noRd
detect_and_convert_dates <- function(df) {
  conversions <- list()
  for (col in user_columns(df)) {
    vec <- df[[col]]
    if (!is.character(vec)) next
    plan <- guess_date_parser(vec)
    if (is.null(plan)) next
    df[[col]] <- parse_dates(vec, plan)
    conversions[[col]] <- plan
  }
  if (length(conversions) > 0) attr(df, "date_conversions") <- conversions
  df
}

#' Date orders tried, in order of preference
#' @noRd
date_formats <- function() {
  c("ymd", "mdy", "dmy")
}

#' @noRd
date_format_labels <- function() {
  c(ymd = "year-month-day", mdy = "month/day/year", dmy = "day/month/year")
}

# a plain number, which in a date column can only be an Excel serial date
SERIAL_PATTERN <- "^[0-9]+(\\.[0-9]+)?$"

#' Work out how to read a text column as dates, if it is one
#'
#' @param vec Character vector.
#' @return `NULL` when the column should stay text. Otherwise a list with
#'   `format` (one of `date_formats()`), `orders` (passed to lubridate),
#'   `type` (`"date"` or `"datetime"`) and `ambiguous` (`TRUE` when
#'   month-first and day-first both fit).
#' @noRd
guess_date_parser <- function(vec) {
  vals <- trimws(vec)
  vals <- vals[!is.na(vals) & nzchar(vals)]
  if (length(vals) == 0) return(NULL)

  serial <- grepl(SERIAL_PATTERN, vals)
  if (any(serial)) {
    nums <- as.numeric(vals[serial])
    if (any(nums < EXCEL_SERIAL_RANGE[1] | nums > EXCEL_SERIAL_RANGE[2])) return(NULL)
  }
  text <- unique(vals[!serial])
  if (length(text) == 0) return(NULL)
  if (!all(grepl("(^|[^0-9])[0-9]{4}([^0-9]|$)", text))) return(NULL)

  has_time <- any(grepl("[0-9]{1,2}:[0-9]{2}", text))
  orders_for <- function(fmt) {
    if (has_time) c(paste(fmt, c("HMS", "HM")), fmt) else fmt
  }
  fits <- function(fmt, values) {
    parsed <- suppressWarnings(lubridate::parse_date_time(values, orders = orders_for(fmt)))
    !anyNA(parsed)
  }

  # check a sample first, so large columns of plain text are rejected quickly
  sample_text <- utils::head(text, 100)
  candidates <- Filter(function(f) fits(f, sample_text), date_formats())
  candidates <- Filter(function(f) fits(f, text), candidates)
  if (length(candidates) == 0) return(NULL)

  list(
    format = candidates[1],
    orders = orders_for(candidates[1]),
    type = if (has_time) "datetime" else "date",
    ambiguous = all(c("mdy", "dmy") %in% candidates)
  )
}

#' Convert a text column with a plan from `guess_date_parser()`
#' @noRd
parse_dates <- function(vec, plan) {
  vals <- trimws(vec)
  present <- !is.na(vals) & nzchar(vals)
  serial <- present & grepl(SERIAL_PATTERN, vals)
  text <- present & !serial

  out <- as.POSIXct(rep(NA_real_, length(vec)), tz = "UTC")
  out[text] <- lubridate::parse_date_time(vals[text], orders = plan$orders, tz = "UTC")
  out[serial] <- as.POSIXct("1899-12-30", tz = "UTC") + as.numeric(vals[serial]) * 86400

  if (plan$type == "date") as.Date(out) else out
}

#' One-line summary of date conversions, for a notification
#' @param conversions The `"date_conversions"` attribute.
#' @noRd
describe_date_conversions <- function(conversions) {
  parts <- vapply(names(conversions), function(col) {
    plan <- conversions[[col]]
    detail <- date_format_labels()[[plan$format]]
    if (plan$ambiguous) detail <- paste0(detail, "; could also be day/month/year")
    sprintf("%s (%s)", col, detail)
  }, character(1))
  paste0("Read as dates: ", paste(parts, collapse = ", "), ".")
}
