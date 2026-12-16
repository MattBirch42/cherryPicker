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

test_that("the scatter module renders, tracks and clears a selection", {
  data <- shiny::reactiveVal(df)
  vars <- shiny::reactive(list(x = "a", y = "b"))
  shiny::testServer(mod_scatter_select_server, args = list(data = data, vars = vars), {
    expect_null(session$returned$selected())
    expect_match(output$plot, "scattergl")
    selected(c(2, 3))
    expect_equal(session$returned$selected(), c(2, 3))
    session$returned$clear()
    expect_null(session$returned$selected())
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
