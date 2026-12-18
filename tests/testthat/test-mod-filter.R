small <- prepare_data(data.frame(a = 1:10, g = rep(c("x", "y"), 5)))
large <- prepare_data(data.frame(a = seq_len(LARGE_DATA_ROWS + 1)))

# Input ids of the controls in the n-th dialog: filter_<n>_<column position>
ids <- function(n, ...) {
  values <- list(...)
  stats::setNames(values, filter_input_id(n, seq_along(values)))
}

test_that("data is shown at once and filters apply when Apply is pressed", {
  data <- shiny::reactiveVal(small)
  shiny::testServer(mod_filter_server, args = list(data = data), {
    session$flushReact()
    expect_equal(nrow(session$returned$data()), 10)
    expect_match(as.character(output$controls$html), 'filter_1_1"')

    do.call(session$setInputs, ids(1, c(1, 4), "x"))
    expect_match(as.character(output$counter$html), "Rows kept: 2 / 10")
    expect_equal(nrow(session$returned$data()), 10)   # not applied yet
    session$setInputs(apply = 1)
    expect_equal(session$returned$data()$a, c(1, 3))
    expect_equal(session$returned$applied(), list(a = c(1, 4), g = "x"))

    session$setInputs(clear = 1)
    expect_equal(nrow(session$returned$data()), 10)
    expect_length(session$returned$applied(), 0)
  })
})

test_that("controls not drawn yet do not filter; an emptied list keeps none", {
  data <- shiny::reactiveVal(small)
  shiny::testServer(mod_filter_server, args = list(data = data), {
    session$flushReact()
    expect_match(as.character(output$counter$html), "Rows kept: 10 / 10")
    do.call(session$setInputs, ids(1, c(1, 10), NULL))
    expect_match(as.character(output$counter$html), "Rows kept: 0 / 10")
  })
})

test_that("clearing redraws the controls with fresh ids, so old values never leak in", {
  data <- shiny::reactiveVal(small)
  shiny::testServer(mod_filter_server, args = list(data = data), {
    session$flushReact()
    do.call(session$setInputs, ids(1, c(1, 2), "x"))
    session$setInputs(clear = 1)
    expect_match(as.character(output$controls$html), 'filter_2_1"')
    expect_match(as.character(output$counter$html), "Rows kept: 10 / 10")
  })
})

test_that("set() applies values and redraws the controls at them", {
  data <- shiny::reactiveVal(small)
  shiny::testServer(mod_filter_server, args = list(data = data), {
    session$flushReact()
    session$returned$set(list(a = c(3, 6)))
    session$flushReact()
    expect_equal(nrow(session$returned$data()), 4)
    html <- as.character(output$controls$html)
    expect_match(html, 'filter_2_1"')
    expect_match(html, 'data-from="3"')
    expect_match(html, 'data-to="6"')
  })
})

test_that("large datasets are shown with a note suggesting filtering", {
  data <- shiny::reactiveVal(large)
  shiny::testServer(mod_filter_server, args = list(data = data), {
    session$flushReact()
    expect_equal(nrow(session$returned$data()), LARGE_DATA_ROWS + 1)
    expect_match(as.character(output$note$html), "Larger datasets may slow down the app")
  })
  shiny::testServer(mod_filter_server, args = list(data = data, warn_large = FALSE), {
    session$flushReact()
    expect_false(grepl("slow down", paste(output$note$html, collapse = "")))
  })
})

test_that("a new dataset replaces the filtered data and forgets filters", {
  data <- shiny::reactiveVal(small)
  shiny::testServer(mod_filter_server, args = list(data = data), {
    session$flushReact()
    do.call(session$setInputs, ids(1, c(1, 2)))
    session$setInputs(apply = 1)
    expect_length(session$returned$applied(), 1)

    data(prepare_data(data.frame(a = 1:3)))
    session$flushReact()
    expect_equal(nrow(session$returned$data()), 3)
    expect_length(session$returned$applied(), 0)
    expect_match(as.character(output$controls$html), 'filter_2_1"')
  })
})

test_that("controls match column types, start from given values and are numbered", {
  specs <- filter_specs(small)
  html <- as.character(shiny::tagList(filter_controls(specs, 3, shiny::NS("f"))))
  expect_match(html, 'id="f-filter_3_1"')
  expect_match(html, "js-range-slider")
  expect_match(html, 'id="f-filter_3_2"')
  expect_no_match(html, ROW_ID, fixed = TRUE)

  html <- as.character(filter_control(specs$g, "g", value = "y"))
  expect_match(html, '<option value="y" selected>')
  expect_no_match(html, '<option value="x" selected>')

  html <- as.character(filter_control(list(type = "search", label = "id", n_values = 900),
                                      "s", value = text_search("abc")))
  expect_match(html, 'value="abc"')
  expect_match(html, "900 distinct values")

  expect_error(filter_control(list(type = "nope"), "id"), "No filter control")
})

test_that("date and date-time columns get date and time controls", {
  d <- prepare_data(data.frame(
    day = as.Date(c("2024-01-01", "2024-03-01")),
    time = as.POSIXct(c("2025-01-01 10:00", "2025-01-02 18:30"), tz = "UTC")
  ))
  html <- as.character(shiny::tagList(filter_controls(filter_specs(d))))
  expect_match(html, "shiny-date-range-input")
  expect_match(html, 'data-time-format="%Y-%m-%d %H:%M"')
  expect_match(html, 'data-timezone="\\+0000"')

  # all-missing date-times get no control
  expect_null(filter_spec(as.POSIXct(c(NA, NA)), "t"))
})

test_that("control values become filter values", {
  expect_equal(control_value(list(type = "choices"), NULL), character(0))
  expect_null(control_value(list(type = "search"), ""))
  expect_s3_class(control_value(list(type = "search"), "x"), "cherry_text_search")
  expect_equal(control_value(list(type = "range"), c(1, 2)), c(1, 2))
})

test_that("the filter UI has the controls, counter and buttons", {
  html <- as.character(mod_filter_ui("f"))
  expect_match(html, 'id="f-controls"')
  expect_match(html, 'id="f-apply"')
  expect_match(html, 'id="f-clear"')
})