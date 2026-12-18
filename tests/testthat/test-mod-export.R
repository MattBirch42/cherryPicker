df <- prepare_data(mtcars)

test_that("Export to R adds one list element per export, with its comment", {
  env <- new.env()
  rows <- shiny::reactiveVal(selected_rows(df, c(1, 2)))
  shiny::testServer(mod_export_r_server, args = list(content = rows, env = env), {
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
  shiny::testServer(mod_export_r_server, args = list(content = rows, env = env), {
    session$setInputs(open = 1)
  })
  expect_false(exists(EXPORT_OBJECT_NAME, envir = env, inherits = FALSE))
})

test_that("Export to CSV saves locally and reports problems in the dialog", {
  folder <- withr::local_tempdir()
  rows <- shiny::reactiveVal(selected_rows(df, c(1, 2, 3)))
  shiny::testServer(mod_export_csv_server, args = list(content = rows, local = TRUE), {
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
  shiny::testServer(mod_export_csv_server, args = list(content = rows, local = FALSE), {
    session$setInputs(open = 1, file_name = "mine")
    path <- output$download
    expect_equal(nrow(utils::read.csv(path)), 2)
  })
})

test_that("the CSV dialog offers a folder only when local", {
  spec <- rows_export_spec()
  local <- as.character(csv_dialog(shiny::NS("x"), spec, "2 rows", TRUE, "C:/data"))
  expect_match(local, 'id="x-folder"')
  expect_match(local, 'id="x-browse"')
  expect_match(local, CSV_DEFAULT_NAME, fixed = TRUE)
  expect_match(local, "Export selected rows to CSV")

  hosted <- as.character(csv_dialog(shiny::NS("x"), spec, "2 rows", FALSE, "C:/data"))
  expect_no_match(hosted, "x-folder")
  expect_match(hosted, 'id="x-download"')
})

stats <- stats_table(df, df[1:2, ], "mpg", c("data_points", "mean"))

test_that("a stats table exports to its own list in R", {
  env <- new.env()
  table <- shiny::reactiveVal(stats)
  ctx <- shiny::reactive(export_context("my data", "mpg"))
  shiny::testServer(
    mod_export_r_server,
    args = list(content = table, env = env, context = ctx, spec = stats_export_spec()),
    {
      session$setInputs(open = 1)
      session$setInputs(comment = " first ", confirm = 1)
      session$setInputs(open = 2, comment = "", confirm = 2)
    }
  )
  out <- get(STATS_EXPORT_OBJECT_NAME, envir = env, inherits = FALSE)
  expect_length(out, 2)
  expect_equal(out[[1]]$table, stats)
  expect_equal(out[[1]]$comment, "first")
  expect_true(is.na(out[[2]]$comment))
  expect_equal(out[[1]]$context$dataset, "my data")
  expect_false(exists(EXPORT_OBJECT_NAME, envir = env, inherits = FALSE))
})

test_that("an empty stats table is not exported", {
  env <- new.env()
  table <- shiny::reactiveVal(stats[0, ])
  shiny::testServer(
    mod_export_r_server,
    args = list(content = table, env = env, spec = stats_export_spec()),
    {
      session$setInputs(open = 1)
      # even if the content empties while the dialog is open
      session$setInputs(confirm = 1)
    }
  )
  expect_false(exists(STATS_EXPORT_OBJECT_NAME, envir = env, inherits = FALSE))
})

test_that("a stats table saves to CSV with its own default name", {
  folder <- withr::local_tempdir()
  table <- shiny::reactiveVal(stats)
  shiny::testServer(
    mod_export_csv_server,
    args = list(content = table, local = TRUE, spec = stats_export_spec()),
    {
      session$setInputs(open = 1)
      session$setInputs(folder = folder, file_name = "", save = 1)
    }
  )
  saved <- utils::read.csv(file.path(folder, STATS_CSV_DEFAULT_NAME))
  expect_equal(names(saved), names(stats))
  expect_equal(saved$full_data, stats$full_data)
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
