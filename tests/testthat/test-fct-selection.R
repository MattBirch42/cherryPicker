df <- prepare_data(data.frame(a = 1:10))

test_that("selections add without duplicates and ignore missing ids", {
  expect_equal(add_to_selection(NULL, c(2, 3)), c(2, 3))
  expect_equal(add_to_selection(c(2, 3), c(3, 4, NA)), c(2, 3, 4))
  expect_null(add_to_selection(NULL, NA))
})

test_that("selections can lose ids and toggle them", {
  expect_equal(remove_from_selection(c(1, 2, 3), c(2, 9)), c(1, 3))
  expect_null(remove_from_selection(c(1, 2), c(1, 2)))
  expect_equal(toggle_selection(c(1, 2), 2), 1)
  expect_equal(toggle_selection(c(1, 2), 5), c(1, 2, 5))
  expect_null(toggle_selection(1, 1))
})

test_that("selected and remaining rows split the data", {
  expect_equal(selected_rows(df, c(2, 4))$a, c(2, 4))
  expect_equal(nrow(selected_rows(df, NULL)), 0)
  expect_equal(nrow(drop_rows(df, c(2, 4))), 8)
})

test_that("the summary counts only rows still shown", {
  shown <- df[1:5, ]
  s <- selection_summary(shown, c(2, 8))
  expect_equal(s[c("selected", "total", "pct")], list(selected = 1, total = 5, pct = 20))
  expect_equal(s$colour, "red")
  expect_equal(selection_summary(df[0, ], 1)$pct, 0)
})

test_that("counter colours follow the configured thresholds", {
  expect_equal(selection_colour(0.5), "green")
  expect_equal(selection_colour(1), "orange")
  expect_equal(selection_colour(5), "red")
})

test_that("the shared selection object changes its ids", {
  shiny::testServer(function(input, output, session) {
    sel <- new_selection()
  }, {
    expect_null(sel$ids())
    sel$add(c(1, 2))
    sel$add(3)
    expect_equal(sel$ids(), c(1, 2, 3))
    sel$remove(2)
    sel$toggle(c(1, 4))
    expect_equal(sel$ids(), c(3, 4))
    sel$clear()
    expect_null(sel$ids())
  })
})
