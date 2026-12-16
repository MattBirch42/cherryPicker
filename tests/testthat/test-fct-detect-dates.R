iso <- c("2024-01-05", "2024-02-10", "2024-03-15", "2024-04-20", "2024-05-25")

test_that("ISO and US date strings become Date", {
  out <- detect_and_convert_dates(data.frame(d = iso))
  expect_equal(out$d, as.Date(iso))

  us <- c("01/05/2024", "02/10/2024", "03/15/2024", "04/20/2024", "05/25/2024")
  expect_equal(detect_and_convert_dates(data.frame(d = us))$d, as.Date(iso))
})

test_that("Excel serial numbers fill gaps as real dates, not 1970", {
  out <- detect_and_convert_dates(data.frame(d = c(iso, "45000", NA)))
  expect_equal(out$d[6], as.Date("2023-03-15"))
  expect_true(is.na(out$d[7]))
})

test_that("non-date columns and short columns are left alone", {
  df <- data.frame(
    txt = c("apple", "pear", "plum", "fig", "kiwi"),
    num = 1:5
  )
  df$few <- c("2024-01-01", NA, NA, NA, NA)
  out <- detect_and_convert_dates(df)
  expect_identical(out, df)
})

test_that("the row id column is never converted", {
  df <- data.frame(a = 1:5)
  df[[ROW_ID]] <- iso
  expect_identical(detect_and_convert_dates(df)[[ROW_ID]], iso)
})
