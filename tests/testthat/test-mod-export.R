df <- prepare_data(mtcars)

test_that("Export to R adds one list element per export, with its comment", {
  env <- new.env()
  rows <- shiny::reactiveVal(selected_rows(df, c(1, 2)))
  shiny::testServer(mod_export_r_server, args = list(rows = rows, env = env), {
    session$setInputs(open = 1)
    session$setInputs(comment = "heavy cars", confirm = 1)

    rows(selected_rows(df, 5))
    session$setInputs(open = 2)
    session$setInputs(comment = "", confirm = 2)
  })

  out <- env[[EXPORT_OBJECT_NAME]]
  expect_length(out, 2)
  expect_equal(out[[1]]$comment, "heavy cars")
  expect_equal(rownames(out[[1]]$data), c("Mazda RX4", "Mazda RX4 Wag"))
  expect_equal(out[[2]]$row_ids, 5)
  expect_true(is.na(out[[2]]$comment))
})

test_that("Export to R does nothing without a selection", {
  env <- new.env()
  rows <- shiny::reactiveVal(selected_rows(df, NULL))
  shiny::testServer(mod_export_r_server, args = list(rows = rows, env = env), {
    session$setInputs(open = 1)
  })
  expect_false(exists(EXPORT_OBJECT_NAME, envir = env))
})

test_that("Export to CSV saves locally and reports problems in the dialog", {
  folder <- withr::local_tempdir()
  rows <- shiny::reactiveVal(selected_rows(df, c(1, 2, 3)))
  shiny::testServer(mod_export_csv_server, args = list(rows = rows, local = TRUE), {
    session$setInputs(open = 1)
    session$setInputs(folder = folder, file_name = CSV_DEFAULT_NAME, save = 1)
    expect_null(error_message())
    expect_equal(normalizePath(last_folder()), normalizePath(folder))

    # saving again under the same name is refused, with a message
    session$setInputs(open = 2)
    session$setInputs(save = 2)
    expect_match(error_message(), "already exists")
    expect_match(as.character(output$error$html), "already exists")
  })
  written <- utils::read.csv(file.path(folder, CSV_DEFAULT_NAME))
  expect_equal(nrow(written), 3)
  expect_false(ROW_ID %in% names(written))
})

test_that("Export to CSV downloads through the browser when hosted", {
  rows <- shiny::reactiveVal(selected_rows(df, c(4, 5)))
  shiny::testServer(mod_export_csv_server, args = list(rows = rows, local = FALSE), {
    session$setInputs(open = 1, file_name = "mine")
    path <- output$download
    expect_equal(nrow(utils::read.csv(path)), 2)
  })
})

test_that("the CSV dialog offers a folder only when local", {
  local <- as.character(csv_dialog(shiny::NS("x"), 2, TRUE, "C:/data"))
  expect_match(local, 'id="x-folder"')
  expect_match(local, 'id="x-browse"')
  expect_match(local, CSV_DEFAULT_NAME, fixed = TRUE)

  hosted <- as.character(csv_dialog(shiny::NS("x"), 2, FALSE, "C:/data"))
  expect_no_match(hosted, "x-folder")
  expect_match(hosted, 'id="x-download"')
})

test_that("the selected rows table shows full rows and notes when capped", {
  rows <- shiny::reactiveVal(selected_rows(df, NULL))
  shiny::testServer(mod_selected_table_server, args = list(rows = rows, max_rows = 2), {
    expect_match(as.character(output$note$html), "Click or lasso points")

    rows(selected_rows(df, c(1, 2, 3)))
    session$flushReact()
    expect_match(output$table, "Mazda RX4 Wag")
    expect_match(output$table, "mpg")
    expect_no_match(output$table, "Datsun 710")
    expect_match(as.character(output$note$html), "Showing the first 2 of 3")
  })
})
