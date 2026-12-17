df <- prepare_data(data.frame(
  t = 1:10, g = rep(c("a", "b"), 5), x = c(2, 4, 6, 8, 10, 12, 14, 16, 18, 100),
  day = as.Date("2024-01-01") + 0:9,
  time = as.POSIXct("2024-01-01 00:00", tz = "UTC") + 3600 * 0:9,
  stringsAsFactors = FALSE
))

save_and_read <- function(state) {
  path <- withr::local_tempfile(fileext = ".json", .local_envir = parent.frame())
  writeLines(session_to_json(state), path)
  read_session(path)
}

test_that("a session round-trips filters, removals and imputations", {
  filters <- list(
    t = c(2, 9),
    g = "a",
    day = as.Date(c("2024-01-02", "2024-01-08")),
    time = as.POSIXct(c("2024-01-01 01:00", "2024-01-01 07:00"), tz = "UTC"),
    x = text_search("1")
  )
  recipes <- list(
    x = new_recipe("x", "group_mean", groups = "g"),
    t = new_recipe("t", "hot_deck", seed = 4)
  )
  state <- session_state(df, "my data", filters, list(c(3L, 5L), 7L), recipes)
  loaded <- save_and_read(state)

  expect_equal(loaded$dataset, list(name = "my data", rows = 10L, columns = c("t", "g", "x", "day", "time")))
  expect_equal(loaded$filters$t, c(2, 9))
  expect_equal(loaded$filters$g, "a")
  expect_equal(loaded$filters$day, filters$day)
  expect_equal(loaded$filters$time, filters$time)
  expect_s3_class(loaded$filters$x, "cherry_text_search")
  expect_equal(loaded$filters$x$text, "1")
  expect_equal(loaded$batches, list(c(3L, 5L), 7L))
  expect_equal(unname(loaded$recipes), unname(recipes))

  # the restored filters keep the same rows
  expect_equal(apply_filters(df, loaded$filters), apply_filters(df, filters))
  expect_silent(check_session(loaded, df))
  expect_match(describe_session(loaded), "5 filters, 3 rows removed, 2 imputations")
})

test_that("an emptied value list survives as 'keep none'", {
  loaded <- save_and_read(session_state(df, "d", list(g = character(0))))
  expect_identical(loaded$filters$g, character(0))
  expect_equal(nrow(apply_filters(df, loaded$filters)), 0)
})

test_that("an empty session loads as empty", {
  loaded <- save_and_read(session_state(df, NULL))
  expect_length(loaded$filters, 0)
  expect_length(loaded$batches, 0)
  expect_length(loaded$recipes, 0)
  expect_true(is.na(loaded$dataset$name))
})

test_that("sessions are checked against the current data", {
  loaded <- save_and_read(session_state(df, "my data", recipes = list(new_recipe("g", "mode"))))
  expect_error(check_session(loaded, df[1:5, ]), "'my data' with 10 rows; the current data has 5")
  other <- df
  names(other)[2] <- "group"
  expect_error(check_session(loaded, other), "columns differ")
})

test_that("other files are refused with a clear message", {
  path <- withr::local_tempfile(fileext = ".json")
  writeLines("not json {", path)
  expect_error(read_session(path), "not valid JSON")
  writeLines('{"something": 1}', path)
  expect_error(read_session(path), "not a cherryPicker session")
  writeLines('{"cherry_picker_session": 1, "dataset": {}, "filters": {"x": {"type": "evil"}}}', path)
  expect_error(read_session(path), "Unknown filter type")
  writeLines('{"cherry_picker_session": 1, "imputations": [{"variable": "x", "method": "nope"}]}', path)
  expect_error(read_session(path), "Unknown imputation method")
})
