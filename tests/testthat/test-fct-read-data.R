test_that("csv files are read, with or without a header row", {
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("a,b", "1,x", "2,y"), path)

  df <- read_data_file(path, "data.csv")
  expect_equal(names(df), c("a", "b"))
  expect_equal(nrow(df), 2)
  expect_type(df$b, "character")

  expect_equal(nrow(read_data_file(path, "data.csv", header = FALSE)), 3)
})

test_that("the format comes from the original name, not the temp path", {
  path <- withr::local_tempfile(fileext = "")
  writeLines(c("a", "1"), path)
  expect_equal(read_data_file(path, "UPLOAD.CSV")$a, 1)
})

test_that("parquet files are read as plain data frames", {
  path <- withr::local_tempfile(fileext = ".parquet")
  arrow::write_parquet(data.frame(a = 1:3), path)
  df <- read_data_file(path, "data.parquet")
  expect_s3_class(df, "data.frame", exact = TRUE)
  expect_equal(df$a, 1:3)
})

test_that("unsupported formats give a readable error", {
  expect_error(
    read_data_file("x.xlsx"),
    "Unsupported file type. Please upload a CSV or Parquet file."
  )
})
