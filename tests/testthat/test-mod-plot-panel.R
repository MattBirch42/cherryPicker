# Tests for the modules that make up the picker's plot area and sidebar.

df <- prepare_data(data.frame(a = 1:5, b = 6:10, c = letters[1:5]))

test_that("the variable picker returns one value per role", {
  data <- shiny::reactiveVal(df)
  shiny::testServer(mod_var_select_server, args = list(data = data), {
    session$setInputs(x = "b", y = "c")
    expect_equal(session$returned(), list(x = "b", y = "c"))
  })
  shiny::testServer(mod_var_select_server, args = list(roles = c("x", "y", "z")), {
    session$setInputs(z = "a")
    expect_named(session$returned(), c("x", "y", "z"))
  })
})

test_that("the variable picker only resets when the columns change", {
  updates <- list()
  testthat::local_mocked_bindings(
    updateSelectInput = function(session, inputId, choices = NULL, selected = NULL, ...) {
      updates[[length(updates) + 1]] <<- list(id = inputId, choices = choices, selected = selected)
    },
    .package = "shiny"
  )
  data <- shiny::reactiveVal(df)
  shiny::testServer(mod_var_select_server, args = list(data = data), {
    session$flushReact()
    expect_length(updates, 2)
    expect_equal(updates[[2]]$selected, "b")

    # the user picks columns, then rows change: no update
    session$setInputs(x = "c", y = "a")
    data(df[1:2, ])
    session$flushReact()
    expect_length(updates, 2)

    # new columns that include the user's choices: those are kept
    data(prepare_data(data.frame(a = 1, c = 2, d = 3)))
    session$flushReact()
    expect_length(updates, 4)
    expect_equal(updates[[3]]$selected, "c")
    expect_equal(updates[[4]]$choices, c("a", "c", "d"))

    # new columns without them: back to the first columns
    data(prepare_data(data.frame(p = 1, q = 2)))
    session$flushReact()
    expect_equal(updates[[5]]$selected, "p")
    expect_equal(updates[[6]]$selected, "q")
  })
})

test_that("the variable picker UI preselects the first columns when given choices", {
  html <- as.character(mod_var_select_ui("v", choices = c("a", "b", "c")))
  expect_match(html, '<option value="a" selected>')
  expect_match(html, '<option value="b" selected>')
  expect_match(html, "Y-axis variable")
})

# Simulate the browser reporting a plot event with the given row ids.
send_plot_event <- function(session, event, ids, source = "scatter-plot") {
  # curve 2 is the grey scatter points
  value <- jsonlite::toJSON(lapply(ids, function(id) list(curveNumber = 2, customdata = id)),
                           auto_unbox = TRUE)
  do.call(session$setInputs, stats::setNames(list(value), paste0(event, "-", source)))
}

# Test server: the scatter module plotting columns a and b, with a shared selection.
scatter_server <- function(data) {
  function(input, output, session) {
    sel <- new_selection()
    vars <- shiny::reactive(list(x = "a", y = "b"))
    mod_scatter_select_server("scatter", data, vars, sel)
  }
}

test_that("box select adds or removes points depending on the mode; clicks toggle", {
  data <- shiny::reactiveVal(df)
  shiny::testServer(scatter_server(data), {
    expect_match(output$`scatter-plot`, "scattergl")

    send_plot_event(session, "plotly_selected", c(1, 2, 3))
    expect_equal(sel$ids(), c(1, 2, 3))

    session$setInputs(`scatter-mode` = "remove")
    send_plot_event(session, "plotly_selected", c(2, 3, NA))
    expect_equal(sel$ids(), 1)

    send_plot_event(session, "plotly_click", 1)
    expect_null(sel$ids())
    send_plot_event(session, "plotly_click", 4)
    expect_equal(sel$ids(), 4)
  })
})

test_that("clicking a histogram bar selects its points, and clicking again deselects them", {
  data <- shiny::reactiveVal(df)
  shiny::testServer(scatter_server(data), {
    # the plot sends bar clicks to this module's input
    expect_match(output$`scatter-plot`, "scatter-bar_click", fixed = TRUE)

    session$setInputs(`scatter-bar_click` = list(2, 3))
    expect_equal(sel$ids(), c(2, 3))
    # partly selected: the rest are added
    sel$remove(3)
    session$setInputs(`scatter-bar_click` = list(2, 3))
    expect_setequal(sel$ids(), c(2, 3))
    # all selected: they are deselected
    session$setInputs(`scatter-bar_click` = list(2, 3))
    expect_null(sel$ids())

    # plotly's own click event for a bar is ignored (curve 0: top histogram)
    value <- jsonlite::toJSON(list(list(curveNumber = 0, customdata = 5)), auto_unbox = TRUE)
    session$setInputs(`plotly_click-scatter-plot` = value)
    expect_null(sel$ids())
  })
})

test_that("the plot explains when there is nothing it can draw", {
  data <- shiny::reactiveVal(prepare_data(data.frame(a = 1:3)))
  shiny::testServer(scatter_server(data), {
    expect_error(output$`scatter-plot`, "at least two columns")
    data(df[0, ])
    session$flushReact()
    expect_error(output$`scatter-plot`, "No rows to show")
  })
})

test_that("the variable picker leaves out nested columns", {
  nested <- df
  nested$l <- I(as.list(1:5))
  updates <- list()
  testthat::local_mocked_bindings(
    updateSelectInput = function(session, inputId, choices = NULL, ...) {
      updates[[length(updates) + 1]] <<- choices
    },
    .package = "shiny"
  )
  shiny::testServer(mod_var_select_server, args = list(data = shiny::reactiveVal(nested)), {
    session$flushReact()
    expect_equal(updates[[1]], c("a", "b", "c"))
  })
})

test_that("the counter shows selected rows out of rows shown", {
  data <- shiny::reactiveVal(df[1:4, ])
  sel <- shiny::reactiveVal(c(1, 5))
  shiny::testServer(mod_selection_counter_server, args = list(data = data, selected = sel), {
    expect_match(as.character(output$counter$html), "Selected: 1 / 4 \\(25.00%\\)")
    expect_match(as.character(output$counter$html), "color: red")
  })
})

test_that("the compare view plots the data without the selected rows", {
  data <- shiny::reactiveVal(df)
  sel <- shiny::reactiveVal(c(1, 2))
  shiny::testServer(mod_compare_server, args = list(data = data, selected = sel), {
    session$setInputs(open = 1)
    session$setInputs(`vars-x` = "a", `vars-y` = "b")
    expect_equal(remaining()$a, 3:5)
    expect_match(output$plot, "scattergl")
  })
})
