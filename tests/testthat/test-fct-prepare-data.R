test_that("prepare_data adds row ids and converts dates", {
  df <- prepare_data(data.frame(
    d = c("2024-01-01", "2024-01-02", "2024-01-03", "2024-01-04", "2024-01-05"),
    n = 1:5
  ))
  expect_equal(df[[ROW_ID]], 1:5)
  expect_s3_class(df$d, "Date")
  expect_equal(user_columns(df), c("d", "n"))
})

test_that("date detection can be turned off", {
  df <- prepare_data(data.frame(d = "2024-01-01"), detect_dates = FALSE)
  expect_type(df$d, "character")
  expect_null(attr(df, "date_conversions"))
})

test_that("a user column with the row id's name is kept under a new name", {
  user <- data.frame(a = 1:2)
  user[[ROW_ID]] <- c(10, 20)
  df <- prepare_data(user)
  expect_equal(df[[ROW_ID]], 1:2)
  expect_equal(df[[paste0(ROW_ID, "_original")]], c(10, 20))
})

test_that("prepare_data accepts tibbles and returns a plain data frame", {
  skip_if_not_installed("tibble")
  df <- prepare_data(tibble::tibble(a = 1:2))
  expect_s3_class(df, "data.frame", exact = TRUE)
})

test_that("only plain-value columns can be plotted", {
  df <- prepare_data(data.frame(a = 1:2, b = c("x", "y")))
  df$nested <- list(1:2, 3)
  expect_equal(user_columns(df), c("a", "b", "nested"))
  expect_equal(plot_columns(df), c("a", "b"))
})

test_that("zero-row and single-column data prepare without errors", {
  expect_equal(nrow(prepare_data(data.frame(a = integer(0)))), 0)
  expect_equal(user_columns(prepare_data(data.frame(only = 1:3))), "only")
})
