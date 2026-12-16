test_that("prepare_data adds row ids and converts dates", {
  df <- prepare_data(data.frame(
    d = c("2024-01-01", "2024-01-02", "2024-01-03", "2024-01-04", "2024-01-05"),
    n = 1:5
  ))
  expect_equal(df[[ROW_ID]], 1:5)
  expect_s3_class(df$d, "Date")
  expect_equal(user_columns(df), c("d", "n"))
})

test_that("prepare_data accepts tibbles and returns a plain data frame", {
  skip_if_not_installed("tibble")
  df <- prepare_data(tibble::tibble(a = 1:2))
  expect_s3_class(df, "data.frame", exact = TRUE)
})
