df <- prepare_data(data.frame(a = 1:10))

test_that("selections add without duplicates", {
  expect_equal(add_to_selection(NULL, c(2, 3)), c(2, 3))
  expect_equal(add_to_selection(c(2, 3), c(3, 4)), c(2, 3, 4))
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
