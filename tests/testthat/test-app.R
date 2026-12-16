write_csv <- function(df) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  utils::write.csv(df, path, row.names = FALSE)
  path
}

# Simulate the browser reporting a lasso selection of the given row ids.
lasso <- function(session, ids) {
  event <- jsonlite::toJSON(lapply(ids, function(id) list(customdata = id)), auto_unbox = TRUE)
  args <- stats::setNames(list(event), "plotly_selected-tool-scatter-plot")
  do.call(session$setInputs, args)
}

counter_text <- function(output) as.character(output[["tool-counter-counter"]]$html)

test_that("launchers return Shiny apps and reject unknown tools", {
  expect_s3_class(run_app(), "shiny.appobj")
  expect_s3_class(run_app("picker", data = mtcars), "shiny.appobj")
  expect_s3_class(cherry_picker(mtcars), "shiny.appobj")
  expect_error(run_app("nope"), 'Available tools: "picker"')
  expect_identical(get_tool(picker_tool())$id, "picker")
})

test_that("the page has no duplicate input ids in either mode", {
  for (preloaded in c(FALSE, TRUE)) {
    html <- as.character(app_ui(picker_tool(), preloaded = preloaded))
    ids <- regmatches(html, gregexpr('id="[^"]+"', html))[[1]]
    expect_equal(ids[duplicated(ids)], character(0))
  }
})

test_that("upload, select, filter, download and re-upload work together", {
  first <- write_csv(data.frame(a = 1:10, b = 11:20))
  second <- write_csv(data.frame(a = 101:105, b = 1:5))

  shiny::testServer(app_server(picker_tool()), {
    session$setInputs(`data-header` = TRUE, `data-file` = list(name = "first.csv", datapath = first))
    session$setInputs(`tool-vars-x` = "a", `tool-vars-y` = "b")
    expect_match(output[["tool-scatter-plot"]], "scattergl")

    lasso(session, c(2, 8))
    expect_match(counter_text(output), "Selected: 2 / 10")

    # filtering hides row 8, so it no longer counts or downloads
    session$setInputs(`filter-open` = 1)
    session$setInputs(`filter-filter_a` = c(1, 5), `filter-apply` = 1)
    expect_match(counter_text(output), "Selected: 1 / 5")
    expect_equal(utils::read.csv(output[["tool-download-download"]])$a, 2)

    # clearing filters brings row 8 back, still selected
    session$setInputs(`filter-clear` = 1)
    expect_match(counter_text(output), "Selected: 2 / 10")

    # a new file starts with no selection
    session$setInputs(`data-file` = list(name = "second.csv", datapath = second))
    expect_match(counter_text(output), "Selected: 0 / 5")

    lasso(session, 3)
    session$setInputs(`tool-clear` = 1)
    expect_match(counter_text(output), "Selected: 0 / 5")
  })
})

test_that("preloaded mode shows the data straight away", {
  shiny::testServer(app_server(picker_tool(), preloaded_data = mtcars), {
    session$flushReact()
    expect_match(counter_text(output), "Selected: 0 / 32")
  })
})
