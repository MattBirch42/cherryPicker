write_csv <- function(df) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  utils::write.csv(df, path, row.names = FALSE)
  path
}

test_that("preloaded data is prepared and available at once, with its name", {
  shiny::testServer(mod_data_source_server,
                    args = list(preloaded_data = mtcars, data_name = "mtcars"), {
    df <- session$returned$data()
    expect_equal(nrow(df), 32)
    expect_equal(df[[ROW_ID]], 1:32)
    expect_equal(session$returned$name(), "mtcars")
  })
})

test_that("uploads are read and prepared; each upload counts as a new load", {
  path <- write_csv(data.frame(a = 1:3))
  shiny::testServer(mod_data_source_server, {
    expect_null(session$returned$data())
    session$setInputs(header = TRUE, file = list(name = "one.csv", datapath = path))
    expect_equal(session$returned$data()$a, 1:3)
    expect_equal(session$returned$name(), "one.csv")
    session$setInputs(file = list(name = "one.csv", datapath = path))
    expect_equal(loaded()$count, 2)
  })
})

test_that("changing the header setting re-reads the file", {
  path <- write_csv(data.frame(a = 1:3))
  shiny::testServer(mod_data_source_server, {
    session$setInputs(header = TRUE, file = list(name = "one.csv", datapath = path))
    expect_equal(nrow(session$returned$data()), 3)
    session$setInputs(header = FALSE)
    expect_equal(nrow(session$returned$data()), 4)
    expect_equal(loaded()$count, 2)
  })
})

test_that("unsupported or unreadable uploads leave the current data in place", {
  path <- write_csv(data.frame(a = 1:3))
  empty <- withr::local_tempfile(fileext = ".csv")
  file.create(empty)
  shiny::testServer(mod_data_source_server, {
    session$setInputs(header = TRUE, file = list(name = "one.csv", datapath = path))
    session$setInputs(file = list(name = "bad.xlsx", datapath = path))
    expect_equal(session$returned$data()$a, 1:3)
    session$setInputs(file = list(name = "empty.csv", datapath = empty))
    expect_equal(session$returned$data()$a, 1:3)
  })
})

test_that("date detection can be turned off", {
  df <- data.frame(d = c("2024-01-01", "2024-01-02"))
  shiny::testServer(mod_data_source_server,
                    args = list(preloaded_data = df, detect_dates = FALSE), {
    expect_type(session$returned$data()$d, "character")
  })
  shiny::testServer(mod_data_source_server, args = list(preloaded_data = df), {
    expect_s3_class(session$returned$data()$d, "Date")
    expect_null(attr(session$returned$data(), "date_conversions"))
  })
})

test_that("the UI shows upload controls only when there is no preloaded data", {
  upload <- as.character(mod_data_source_ui("data"))
  expect_match(upload, 'id="data-file"')
  expect_match(upload, "Upload csv or parquet file")
  preloaded <- as.character(mod_data_source_ui("data", preloaded = TRUE))
  expect_no_match(preloaded, "data-file")
  expect_match(preloaded, "Using preloaded dataset")
})
