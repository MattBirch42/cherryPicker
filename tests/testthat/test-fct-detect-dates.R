iso <- c("2024-01-05", "2024-02-10", "2024-03-15", "2024-04-20", "2024-05-25")

convert <- function(...) detect_and_convert_dates(data.frame(..., stringsAsFactors = FALSE))

test_that("ISO and US date strings become Date", {
  out <- convert(d = iso)
  expect_equal(out$d, as.Date(iso))
  expect_equal(attr(out, "date_conversions")$d$format, "ymd")

  us <- c("01/05/2024", "02/10/2024", "03/15/2024", "04/20/2024", "05/25/2024")
  expect_equal(convert(d = us)$d, as.Date(iso))
})

test_that("day-first dates are recognised, with no values lost", {
  dmy <- c("01/02/2024", "03/04/2024", "05/06/2024", "07/08/2024", "09/10/2024", "25/12/2024")
  out <- convert(d = dmy)
  expect_equal(out$d[6], as.Date("2024-12-25"))
  expect_equal(out$d[1], as.Date("2024-02-01"))
  expect_false(anyNA(out$d))
  expect_false(attr(out, "date_conversions")$d$ambiguous)
})

test_that("dates that fit both month-first and day-first are flagged", {
  out <- convert(d = c("01/02/2024", "03/04/2024"))
  plan <- attr(out, "date_conversions")$d
  expect_equal(plan$format, "mdy")
  expect_true(plan$ambiguous)
  expect_match(describe_date_conversions(attr(out, "date_conversions")),
               "d \\(month/day/year; could also be day/month/year\\)")
})

test_that("date-time strings become UTC date-times", {
  out <- convert(t = c("2025-01-01 10:00:00", "2025-03-04 23:15", "2025-06-01"))
  expect_s3_class(out$t, "POSIXct")
  expect_equal(format(out$t, tz = "UTC"),
               c("2025-01-01 10:00:00", "2025-03-04 23:15:00", "2025-06-01 00:00:00"))
})

test_that("Excel serial numbers fill gaps as real dates, not 1970", {
  out <- convert(d = c(iso, "45000", NA, ""))
  expect_equal(out$d[6], as.Date("2023-03-15"))
  expect_true(all(is.na(out$d[7:8])))
})

test_that("ids, codes, plain text and partly-dated columns are left alone", {
  df <- data.frame(
    order_id = c("20210315", "20210316", "20219999", "20210318", "20210319"),
    code = c("110523", "120624", "130725", "140826", "150927"),
    short_code = c("12-05-33", "11-04-22", "10-03-21", "09-02-20", "08-01-19"),
    version = c("1.2.3", "1.10.0", "2.0.1", "2.1.0", "3.0.0"),
    txt = c("apple", "pear", "plum", "fig", "kiwi"),
    mixed = c(iso[1:4], "not a date"),
    big_serial = c(iso[1:4], "200000"),
    stringsAsFactors = FALSE
  )
  out <- detect_and_convert_dates(df)
  expect_identical(out, df)
  expect_null(attr(out, "date_conversions"))
})

test_that("empty and all-missing columns are left alone", {
  df <- data.frame(a = c(NA_character_, NA), b = c("", " "), stringsAsFactors = FALSE)
  expect_identical(detect_and_convert_dates(df), df)
})

test_that("the row id column is never converted", {
  df <- data.frame(a = 1:5)
  df[[ROW_ID]] <- iso
  expect_identical(detect_and_convert_dates(df)[[ROW_ID]], iso)
})
