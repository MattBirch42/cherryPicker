small <- prepare_data(data.frame(a = 1:10, g = rep(c("x", "y"), 5)))
large <- prepare_data(data.frame(a = seq_len(LARGE_DATA_ROWS + 1)))

test_that("small datasets are shown straight away and filters apply", {
  data <- shiny::reactiveVal(small)
  shiny::testServer(mod_filter_server, args = list(data = data), {
    session$flushReact()
    expect_equal(nrow(session$returned()), 10)

    session$setInputs(open = 1)
    session$setInputs(filter_a = c(1, 4), filter_g = "x")
    expect_match(as.character(output$counter$html), "Filtered rows: 2 / 10")
    session$setInputs(apply = 1)
    expect_equal(session$returned()$a, c(1, 3))

    session$setInputs(clear = 1)
    expect_equal(nrow(session$returned()), 10)

    session$setInputs(apply = 2)
    session$setInputs(cancel = 1)
    expect_equal(nrow(session$returned()), 10)
  })
})

test_that("large datasets wait for the user's choice", {
  data <- shiny::reactiveVal(large)
  shiny::testServer(mod_filter_server, args = list(data = data), {
    session$flushReact()
    expect_null(session$returned())
    session$setInputs(proceed = 1)
    expect_equal(nrow(session$returned()), LARGE_DATA_ROWS + 1)
  })

  shiny::testServer(mod_filter_server, args = list(data = data), {
    session$flushReact()
    session$setInputs(filter_first = 1)
    session$setInputs(filter_a = c(1, 100), apply = 1)
    expect_equal(nrow(session$returned()), 100)
  })
})

test_that("the large-data prompt can be turned off", {
  data <- shiny::reactiveVal(large)
  shiny::testServer(mod_filter_server, args = list(data = data, warn_large = FALSE), {
    session$flushReact()
    expect_equal(nrow(session$returned()), LARGE_DATA_ROWS + 1)
  })
})

test_that("a new dataset replaces the filtered data", {
  data <- shiny::reactiveVal(small)
  shiny::testServer(mod_filter_server, args = list(data = data), {
    session$flushReact()
    session$setInputs(filter_a = c(1, 2), apply = 1)
    data(prepare_data(data.frame(a = 1:3)))
    session$flushReact()
    expect_equal(nrow(session$returned()), 3)
  })
})

test_that("filter controls match column types and are namespaced", {
  html <- as.character(shiny::tagList(filter_controls(small, shiny::NS("f"))))
  expect_match(html, 'id="f-filter_a"')
  expect_match(html, "js-range-slider")
  expect_match(html, 'id="f-filter_g"')
  expect_no_match(html, ROW_ID, fixed = TRUE)
  expect_error(filter_control(list(type = "nope"), "id"), "No filter control")
})

test_that("both button layouts use the same ids", {
  for (compact in c(TRUE, FALSE)) {
    html <- as.character(mod_filter_ui("f", compact = compact))
    expect_match(html, 'id="f-open"')
    expect_match(html, 'id="f-clear"')
  }
})
