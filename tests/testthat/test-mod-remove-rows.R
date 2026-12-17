df <- prepare_data(data.frame(a = 1:10))

# Test server: the remove module with a shared selection holding `ids`, and
# shared removals. `removal` gives the data after removals.
remove_server <- function(data, ids) {
  function(input, output, session) {
    sel <- new_selection()
    sel$add(ids)
    removals <- new_removals()
    mod_remove_rows_server("remove", data, sel, removals)
    removal <- list(data = removals$apply(data), removed = removals$removed,
                    reset = removals$reset)
  }
}

test_that("removing hides selected rows and clears the selection; restore brings all back", {
  data <- shiny::reactiveVal(df)
  shiny::testServer(remove_server(data, c(2, 3)), {
    session$setInputs(`remove-remove` = 1)
    expect_equal(removal$data()$a, c(1, 4:10))
    expect_null(sel$ids())
    expect_match(as.character(output$`remove-status`$html), "2 rows removed")
    expect_match(as.character(output$`remove-status`$html), "View removed rows")

    sel$add(7)
    session$setInputs(`remove-remove` = 2)
    expect_setequal(removal$removed(), c(2, 3, 7))

    session$setInputs(`remove-restore` = 1)
    expect_equal(nrow(removal$data()), 10)
    expect_null(removal$removed())
    expect_null(output$`remove-status`$html)
  })
})

test_that("undo brings back only the last removal", {
  data <- shiny::reactiveVal(df)
  shiny::testServer(remove_server(data, c(2, 3)), {
    session$setInputs(`remove-remove` = 1)
    sel$add(7)
    session$setInputs(`remove-remove` = 2)

    session$setInputs(`remove-undo` = 1)
    expect_setequal(removal$removed(), c(2, 3))
    session$setInputs(`remove-undo` = 2)
    expect_null(removal$removed())
    # nothing left to undo: no error
    session$setInputs(`remove-undo` = 3)
    expect_equal(nrow(removal$data()), 10)
  })
})

test_that("removed rows can be viewed", {
  data <- shiny::reactiveVal(df)
  shiny::testServer(remove_server(data, c(2, 3)), {
    session$setInputs(`remove-remove` = 1)
    session$setInputs(`remove-view` = 1)
    html <- output$`remove-removed_table`
    expect_match(html, ">\\s*2\\s*</td>")
    expect_match(html, ">\\s*3\\s*</td>")

    # rows hidden by a filter are counted in the note
    data(df[3:10, ])
    session$flushReact()
    expect_match(as.character(output$`remove-removed_note`$html), "1 row also hidden")
  })
})

test_that("nothing is removed without a visible selection", {
  data <- shiny::reactiveVal(df[1:5, ])
  shiny::testServer(remove_server(data, c(8, 9)), {   # selected, but filtered out
    session$setInputs(`remove-remove` = 1)
    expect_null(removal$removed())
    session$setInputs(`remove-restore` = 1)
    expect_equal(nrow(removal$data()), 5)
  })
})

test_that("removed rows stay hidden when the data changes, until reset", {
  data <- shiny::reactiveVal(df)
  shiny::testServer(remove_server(data, 1), {
    session$setInputs(`remove-remove` = 1)
    data(df[1:5, ])
    session$flushReact()
    expect_equal(removal$data()$a, 2:5)
    removal$reset()
    expect_equal(removal$data()$a, 1:5)
  })
})
