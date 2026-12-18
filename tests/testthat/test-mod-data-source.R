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

test_that("the UI always offers uploads", {
  upload <- as.character(mod_data_source_ui("data"))
  expect_match(upload, 'id="data-file"')
  expect_match(upload, "Upload csv or parquet file")
})

test_that("data from R is noted, and an upload replaces it", {
  path <- write_csv(data.frame(a = 1:3))
  shiny::testServer(mod_data_source_server,
                    args = list(preloaded_data = mtcars, data_name = "mtcars"), {
    expect_true(session$returned$from_r())
    note <- as.character(output$note$html)
    expect_match(note, "Data already imported from R")
    expect_match(note, "mtcars, 32 rows \u00d7 11 columns")
    expect_match(note, "Upload a CSV or Parquet file below to replace it")

    session$setInputs(header = TRUE, file = list(name = "one.csv", datapath = path))
    expect_equal(session$returned$data()$a, 1:3)
    expect_false(session$returned$from_r())
    expect_match(as.character(output$note$html), "Loaded.*one.csv \\(3 rows \u00d7 1 columns\\)")
  })
})

test_that("an upload that would clear work asks first", {
  path <- write_csv(data.frame(a = 1:3))
  shiny::testServer(mod_data_source_server,
                    args = list(preloaded_data = mtcars, work = function() "2 removed rows"), {
    session$setInputs(header = TRUE, file = list(name = "one.csv", datapath = path))
    expect_equal(nrow(session$returned$data()), 32)   # kept until confirmed
    session$setInputs(replace = 1)
    expect_equal(nrow(session$returned$data()), 3)
  })
})

test_that("the work a new dataset would clear is described", {
  shiny::testServer(function(input, output, session) {}, {
    removals <- new_removals()
    imputations <- new_imputations()
    rules <- new_outlier_rules()
    expect_null(unsaved_work(removals, imputations, rules))
    removals$remove(c(1L, 2L))
    rules$add(new_rule("iqr", "x"))
    expect_equal(unsaved_work(removals, imputations, rules), "2 removed rows, 1 outlier rule")
  })
})

test_that("the column summary gives each column's type, missing and distinct values", {
  df <- prepare_data(data.frame(
    n = c(1.5, NA, 3), i = 1:3, s = c("a", "b", "a"), f = factor(c("x", "y", NA)),
    l = c(TRUE, FALSE, TRUE), d = as.Date("2024-01-01") + 0:2,
    t = as.POSIXct("2024-01-01", tz = "UTC") + 0:2, stringsAsFactors = FALSE
  ), detect_dates = FALSE)
  s <- column_summary(df)
  expect_equal(s$Column, c("n", "i", "s", "f", "l", "d", "t"))
  expect_equal(s$Type, c("number", "integer", "text", "factor", "logical", "date", "date-time"))
  expect_equal(s$Missing, c(1L, 0L, 0L, 1L, 0L, 0L, 0L))
  expect_equal(s$Distinct, c(2L, 3L, 2L, 2L, 2L, 3L, 3L))
})
