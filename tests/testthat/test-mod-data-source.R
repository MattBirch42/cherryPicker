write_csv <- function(df) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  utils::write.csv(df, path, row.names = FALSE)
  path
}

test_that("preloaded data is prepared and available at once", {
  shiny::testServer(mod_data_source_server, args = list(preloaded_data = mtcars), {
    df <- session$returned()
    expect_equal(nrow(df), 32)
    expect_equal(df[[ROW_ID]], 1:32)
  })
})

test_that("uploads are read and prepared; each upload counts as a new load", {
  path <- write_csv(data.frame(a = 1:3))
  shiny::testServer(mod_data_source_server, {
    expect_null(session$returned())
    session$setInputs(header = TRUE, file = list(name = "one.csv", datapath = path))
    expect_equal(session$returned()$a, 1:3)
    session$setInputs(file = list(name = "one.csv", datapath = path))
    expect_equal(loaded()$count, 2)
  })
})

test_that("unsupported uploads leave the current data in place", {
  path <- write_csv(data.frame(a = 1:3))
  shiny::testServer(mod_data_source_server, {
    session$setInputs(header = TRUE, file = list(name = "one.csv", datapath = path))
    session$setInputs(file = list(name = "bad.xlsx", datapath = path))
    expect_equal(session$returned()$a, 1:3)
  })
})

test_that("the UI shows upload controls only when there is no preloaded data", {
  upload <- as.character(mod_data_source_ui("data"))
  expect_match(upload, 'id="data-file"')
  preloaded <- as.character(mod_data_source_ui("data", preloaded = TRUE))
  expect_no_match(preloaded, "data-file")
  expect_match(preloaded, "Using preloaded dataset")
})
