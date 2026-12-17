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

test_that("factors and logicals get value lists that filter correctly", {
  d <- prepare_data(data.frame(f = factor(c("lo", "hi", "lo")), l = c(TRUE, FALSE, NA)))
  specs <- filter_specs(d)
  expect_equal(specs$f$type, "choices")
  expect_equal(as.character(specs$f$choices), c("hi", "lo"))
  expect_equal(specs$l$type, "choices")

  expect_equal(apply_filters(d, list(f = "hi"))[[ROW_ID]], 2)
  # Shiny sends logical choices back as text
  expect_equal(apply_filters(d, list(l = "TRUE"))[[ROW_ID]], c(1, 3))
})

test_that("date-times get a date-time range", {
  t <- as.POSIXct(c("2025-01-01 10:00", "2025-06-01 12:00", NA), tz = "UTC")
  d <- prepare_data(data.frame(t = t))
  spec <- filter_specs(d)$t
  expect_equal(spec$type, "datetime_range")
  expect_equal(spec$timezone, "+0000")
  window <- as.POSIXct(c("2025-01-01", "2025-02-01"), tz = "UTC")
  expect_equal(apply_filters(d, list(t = window))[[ROW_ID]], c(1, 3))
})

test_that("text columns with many values get a search box", {
  ids <- sprintf("id-%04d", seq_len(FILTER_MAX_CHOICES + 1))
  d <- prepare_data(data.frame(id = ids))
  spec <- filter_specs(d)$id
  expect_equal(spec$type, "search")
  expect_equal(spec$n_values, FILTER_MAX_CHOICES + 1)
  expect_equal(nrow(apply_filters(d, list(id = text_search("ID-000")))), 9)
  expect_null(text_search("  "))
})

test_that("columns with no usable values or nested data get no control", {
  specs <- filter_specs(data.frame(n = c(NA_real_, NA), d = as.Date(c(NA, NA))))
  expect_length(specs, 0)

  nested <- prepare_data(data.frame(a = 1:2))
  nested$l <- list(1:2, 3)
  expect_named(filter_specs(nested), "a")
  expect_equal(nrow(apply_filters(nested, list(l = "x"))), 2)
})

test_that("filters combine, and missing values always pass", {
  out <- apply_filters(df, list(num = c(4, 10)))
  expect_equal(out$num, c(5, 10, NA))

  out <- apply_filters(df, list(num = c(4, 10), chr = c("c")))
  expect_equal(out$num, c(10, NA))

  out <- apply_filters(df, list(dt = as.Date(c("2024-05-01", "2024-07-01"))))
  expect_equal(out[[ROW_ID]], c(2, 4))
})

test_that("an empty set of values keeps only missing values", {
  expect_equal(apply_filters(df, list(chr = character(0)))[[ROW_ID]], 4)
})

test_that("missing or incomplete filter values leave the data alone", {
  expect_identical(apply_filters(df, list()), df)
  expect_identical(apply_filters(df, list(num = NULL, dt = as.Date(c(NA, NA)))), df)
  expect_identical(apply_filters(df, list(num = 5)), df)
  expect_identical(apply_filters(df, list(other_column = 1)), df)
  expect_null(apply_filters(NULL, list()))
})

test_that("active filters are the ones that remove rows", {
  values <- list(num = c(1, 10), chr = c("a", "b"), dt = NULL)
  expect_equal(active_filters(df, values), list(chr = c("a", "b")))
  expect_length(active_filters(df, list()), 0)
  expect_equal(active_filters(NULL, values), list())
})
