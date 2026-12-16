df <- prepare_data(mtcars)
picked <- selected_rows(df, c(1, 3))

test_that("export data keeps every column and row name, but not the row id", {
  out <- export_data(picked)
  expect_equal(names(out), names(mtcars))
  expect_equal(rownames(out), c("Mazda RX4", "Datsun 710"))
})

test_that("export entries hold data, comment, row ids and time", {
  e <- new_export_entry(picked, "  outliers  ", time = as.POSIXct("2026-01-01", tz = "UTC"))
  expect_named(e, c("data", "comment", "row_ids", "exported_at"))
  expect_equal(e$comment, "outliers")
  expect_equal(e$row_ids, c(1, 3))
  expect_equal(nrow(e$data), 2)

  expect_true(is.na(new_export_entry(picked, "   ")$comment))
  expect_true(is.na(new_export_entry(picked, NULL)$comment))
})

test_that("exports are appended to the list, which is created on first use", {
  env <- new.env()
  expect_equal(next_export_number(env), 1)
  expect_equal(add_export(new_export_entry(picked, "first"), env), 1)
  expect_equal(add_export(new_export_entry(picked[1, ], "second"), env), 2)

  out <- env[[EXPORT_OBJECT_NAME]]
  expect_length(out, 2)
  expect_equal(out[[1]]$comment, "first")
  expect_equal(nrow(out[[2]]$data), 1)
  expect_equal(next_export_number(env), 3)
})

test_that("an unrelated object with the same name is never overwritten", {
  env <- new.env()
  assign(EXPORT_OBJECT_NAME, data.frame(a = 1), envir = env)
  expect_error(add_export(new_export_entry(picked), env), "is not an export list")
  expect_equal(env[[EXPORT_OBJECT_NAME]], data.frame(a = 1))
})

test_that("CSV file names are cleaned up", {
  expect_equal(csv_file_name(""), CSV_DEFAULT_NAME)
  expect_equal(csv_file_name(NULL), CSV_DEFAULT_NAME)
  expect_equal(csv_file_name(" picks "), "picks.csv")
  expect_equal(csv_file_name("picks.CSV"), "picks.CSV")
  expect_equal(csv_file_name("../elsewhere/picks.csv"), "picks.csv")
})

test_that("CSVs are saved into the folder and never overwrite", {
  folder <- withr::local_tempdir()
  path <- write_selection_csv(picked, folder, "picks")
  expect_equal(basename(path), "picks.csv")
  written <- utils::read.csv(path)
  expect_equal(names(written), names(mtcars))
  expect_equal(nrow(written), 2)

  expect_error(write_selection_csv(picked, folder, "picks.csv"), "already exists")
  expect_error(write_selection_csv(picked, file.path(folder, "nope"), "x"), "Folder not found")
  expect_error(write_selection_csv(picked, "", "x"), "Folder not found")
})

test_that("display rows are capped and show dates as text", {
  dated <- prepare_data(data.frame(
    d = as.Date("2024-01-01") + 0:9,
    n = 1:10
  ))
  v <- display_rows(dated, max_rows = 3)
  expect_equal(v$total, 10)
  expect_equal(nrow(v$data), 3)
  expect_equal(v$data$d, c("2024-01-01", "2024-01-02", "2024-01-03"))
  expect_false(ROW_ID %in% names(v$data))
})

test_that("row counts read naturally", {
  expect_equal(rows_label(1), "1 row")
  expect_equal(rows_label(12), "12 rows")
})
