df <- prepare_data(data.frame(a = 1:10))

test_that("removing hides selected rows; removals build up; restore brings all back", {
  data <- shiny::reactiveVal(df)
  sel <- shiny::reactiveVal(c(2, 3))
  cleared <- 0
  args <- list(data = data, selected = sel, on_remove = function() cleared <<- cleared + 1)

  shiny::testServer(mod_remove_rows_server, args = args, {
    session$setInputs(remove = 1)
    expect_equal(session$returned$data()$a, c(1, 4:10))
    expect_match(as.character(output$status$html), "2 rows removed")

    sel(7)
    session$setInputs(remove = 2)
    expect_equal(nrow(session$returned$data()), 7)
    expect_setequal(session$returned$removed(), c(2, 3, 7))

    session$setInputs(restore = 1)
    expect_equal(nrow(session$returned$data()), 10)
    expect_null(session$returned$removed())
    expect_null(output$status$html)
  })
  expect_equal(cleared, 2)
})

test_that("nothing is removed without a visible selection", {
  data <- shiny::reactiveVal(df[1:5, ])
  sel <- shiny::reactiveVal(c(8, 9))   # selected, but filtered out
  shiny::testServer(mod_remove_rows_server, args = list(data = data, selected = sel), {
    session$setInputs(remove = 1)
    expect_null(session$returned$removed())
    session$setInputs(restore = 1)
    expect_equal(nrow(session$returned$data()), 5)
  })
})

test_that("removed rows stay hidden when the data changes, until reset", {
  data <- shiny::reactiveVal(df)
  sel <- shiny::reactiveVal(1)
  shiny::testServer(mod_remove_rows_server, args = list(data = data, selected = sel), {
    session$setInputs(remove = 1)
    data(df[1:5, ])
    expect_equal(session$returned$data()$a, 2:5)
    session$returned$reset()
    expect_equal(session$returned$data()$a, 1:5)
  })
})
