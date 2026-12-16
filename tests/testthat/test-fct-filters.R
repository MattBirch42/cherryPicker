df <- prepare_data(data.frame(
  num = c(1, 5, 10, NA),
  chr = c("a", "b", "c", NA),
  dt  = as.Date(c("2024-01-01", "2024-06-01", "2024-12-31", NA)),
  stringsAsFactors = FALSE
))

test_that("each column class gets the right kind of control", {
  specs <- filter_specs(df)
  expect_named(specs, c("num", "chr", "dt"))
  expect_equal(specs$num$type, "range")
  expect_equal(c(specs$num$min, specs$num$max), c(1, 10))
  expect_equal(specs$chr$type, "choices")
  expect_equal(specs$chr$choices, c("a", "b", "c"))
  expect_equal(specs$dt$type, "date_range")
  expect_equal(specs$num$label, "num (numeric, 25% NA)")
})

test_that("columns with no usable values get no control", {
  specs <- filter_specs(data.frame(n = c(NA_real_, NA), d = as.Date(c(NA, NA))))
  expect_length(specs, 0)
})

test_that("filters combine, and missing values always pass", {
  out <- apply_filters(df, list(num = c(4, 10)))
  expect_equal(out$num, c(5, 10, NA))

  out <- apply_filters(df, list(num = c(4, 10), chr = c("c")))
  expect_equal(out$num, c(10, NA))

  out <- apply_filters(df, list(dt = as.Date(c("2024-05-01", "2024-07-01"))))
  expect_equal(out[[ROW_ID]], c(2, 4))
})

test_that("missing or incomplete filter values leave the data alone", {
  expect_identical(apply_filters(df, list()), df)
  expect_identical(apply_filters(df, list(num = NULL, dt = as.Date(c(NA, NA)))), df)
  expect_identical(apply_filters(df, list(num = 5)), df)
  expect_null(apply_filters(NULL, list()))
})
