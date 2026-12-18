write_csv <- function(df) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  utils::write.csv(df, path, row.names = FALSE)
  path
}

# Simulate the browser reporting a lasso selection of the given row ids.
lasso <- function(session, ids) {
  event <- jsonlite::toJSON(lapply(ids, function(id) list(customdata = id)), auto_unbox = TRUE)
  args <- stats::setNames(list(event), "plotly_selected-picker-scatter-plot")
  do.call(session$setInputs, args)
}

click <- function(session, id) {
  event <- jsonlite::toJSON(list(list(curveNumber = 2, customdata = id)), auto_unbox = TRUE)
  args <- stats::setNames(list(event), "plotly_click-picker-scatter-plot")
  do.call(session$setInputs, args)
}

counter_text <- function(output) as.character(output[["picker-counter-counter"]]$html)

local_options <- function(env = new.env()) app_options(local = TRUE, export_env = env)

test_that("launchers return Shiny apps and reject unknown tools", {
  expect_s3_class(run_app(), "shiny.appobj")
  expect_s3_class(run_app("picker", data = mtcars), "shiny.appobj")
  expect_s3_class(cherry_picker(mtcars), "shiny.appobj")
  expect_error(run_app("nope"), 'Available tools: "picker"')
  expect_identical(get_tool(picker_tool())$id, "picker")
})

test_that("the page has no duplicate input ids in any mode", {
  for (preloaded in c(FALSE, TRUE)) {
    for (local in c(FALSE, TRUE)) {
      html <- as.character(app_ui(picker_tool(), preloaded, app_options(local = local)))
      ids <- regmatches(html, gregexpr(' id="[^"]+"', html))[[1]]
      expect_equal(ids[duplicated(ids)], character(0))
    }
  }
})

test_that("Export to R is offered only when running locally", {
  local <- as.character(app_ui(picker_tool(), options = local_options()))
  expect_match(local, 'id="picker-export_r-open"')
  expect_match(local, 'id="picker-export_csv-open"')

  hosted <- as.character(app_ui(picker_tool(), options = app_options(local = FALSE)))
  expect_no_match(hosted, "picker-export_r-open")
  expect_match(hosted, 'id="picker-export_csv-open"')
})

test_that("upload, select, filter, export and re-upload work together", {
  first <- write_csv(data.frame(a = 1:10, b = 11:20))
  second <- write_csv(data.frame(a = 101:105, b = 1:5))
  env <- new.env()
  folder <- withr::local_tempdir()

  shiny::testServer(app_server(picker_tool(), options = local_options(env)), {
    session$setInputs(`data-header` = TRUE, `data-file` = list(name = "first.csv", datapath = first))
    session$setInputs(`picker-vars-x` = "a", `picker-vars-y` = "b")
    expect_match(output[["picker-scatter-plot"]], "scattergl")

    lasso(session, c(2, 8))
    expect_match(counter_text(output), "Selected: 2 / 10")
    expect_match(output[["picker-table-table"]], ">\\s*18\\s*</td>")

    # export to R, twice, with comments
    session$setInputs(`picker-export_r-open` = 1)
    session$setInputs(`picker-export_r-comment` = "two points", `picker-export_r-confirm` = 1)

    # filtering hides row 8, so it is no longer counted or exported
    session$setInputs(`filter-open` = 1)
    session$setInputs(`filter-filter_1_1` = c(1, 5), `filter-apply` = 1)
    expect_match(counter_text(output), "Selected: 1 / 5")
    session$setInputs(`picker-export_r-open` = 2)
    session$setInputs(`picker-export_r-comment` = "after filter", `picker-export_r-confirm` = 2)

    # export to CSV
    session$setInputs(`picker-export_csv-open` = 1)
    session$setInputs(`picker-export_csv-folder` = folder, `picker-export_csv-file_name` = "x.csv",
                      `picker-export_csv-save` = 1)

    # clearing filters brings row 8 back, still selected
    session$setInputs(`filter-clear` = 1)
    expect_match(counter_text(output), "Selected: 2 / 10")

    # removing hides the selected rows from everything and clears the selection
    session$setInputs(`picker-remove-remove` = 1)
    expect_match(counter_text(output), "Selected: 0 / 8")

    lasso(session, c(1, 8))   # row 8 is gone, so only row 1 counts
    expect_match(counter_text(output), "Selected: 1 / 8")
    session$setInputs(`picker-remove-remove` = 2)
    expect_match(counter_text(output), "Selected: 0 / 7")

    # undo brings back the last removal only
    session$setInputs(`picker-remove-undo` = 1)
    expect_match(counter_text(output), "Selected: 0 / 8")

    # clicking a selected point deselects it
    lasso(session, c(3, 4))
    click(session, 3)
    expect_match(counter_text(output), "Selected: 1 / 8")

    # restoring brings every removed row back
    session$setInputs(`picker-remove-restore` = 1)
    expect_match(counter_text(output), "Selected: 1 / 10")

    # a new file starts with no selection and nothing removed
    lasso(session, 4)
    session$setInputs(`picker-remove-remove` = 3)
    session$setInputs(`data-file` = list(name = "second.csv", datapath = second))
    # one row is removed, so the upload asks first
    expect_match(counter_text(output), "Selected: 0 / 9")
    session$setInputs(`data-replace` = 1)
    expect_match(counter_text(output), "Selected: 0 / 5")

    lasso(session, 3)
    session$setInputs(`picker-clear` = 1)
    expect_match(counter_text(output), "Selected: 0 / 5")
  })

  out <- env[[EXPORT_OBJECT_NAME]]
  expect_length(out, 2)
  expect_equal(out[[1]]$data, data.frame(a = c(2L, 8L), b = c(12L, 18L), row.names = c(2L, 8L)))
  expect_equal(out[[1]]$comment, "two points")
  expect_equal(out[[2]]$row_ids, 2)
  expect_equal(out[[2]]$comment, "after filter")

  # each export records what was on screen
  expect_equal(out[[1]]$context$dataset, "first.csv")
  expect_equal(out[[1]]$context$variables, list(x = "a", y = "b"))
  expect_length(out[[1]]$context$filters, 0)
  expect_equal(out[[2]]$context$filters, list(a = c(1, 5)))
  expect_equal(out[[2]]$context$rows_removed, 0)

  expect_equal(utils::read.csv(file.path(folder, "x.csv"))$a, 2)
})

test_that("preloaded mode shows the data straight away and records its name", {
  env <- new.env()
  shiny::testServer(app_server(picker_tool(), preloaded_data = mtcars,
                               options = local_options(env), data_name = "mtcars"), {
    session$flushReact()
    expect_match(counter_text(output), "Selected: 0 / 32")
    session$setInputs(`picker-vars-x` = "mpg", `picker-vars-y` = "wt")
    lasso(session, 1)
    session$setInputs(`picker-export_r-open` = 1, `picker-export_r-confirm` = 1)
  })
  expect_equal(env[[EXPORT_OBJECT_NAME]][[1]]$context$dataset, "mtcars")
})

test_that("launchers record the data's name and warn about local mode when not interactive", {
  my_data <- data.frame(a = 1:2, b = 3:4)
  expect_s3_class(cherry_picker(my_data), "shiny.appobj")
  expect_warning(run_app(local = TRUE), "outside an interactive R session")
})

test_that("the footer names the tool", {
  tool <- new_tool("demo", "Demo Tool", function(id, options) list(), function(id, data, options) NULL)
  html <- as.character(footer_ui(tool$title))
  expect_match(html, "Demo Tool \\(Powered by cherryPicker Package\\)")
  expect_match(as.character(footer_ui("Demo Tool", preloaded = TRUE)), "Demo Tool \u00a9 2025")
})
