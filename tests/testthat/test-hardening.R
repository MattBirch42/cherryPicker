# Cross-cutting checks: rules state, sessions and every tab.

# 1. Rules state ---------------------------------------------------------

test_that("the rules state ignores bad indexes and resets cleanly", {
  shiny::testServer(function(input, output, session) {}, {
    s <- new_outlier_rules()
    a <- new_rule("iqr", "x")
    b <- new_rule("zscore", "x")
    s$add(a)
    s$add(b)
    expect_length(s$rules(), 2)

    for (i in list(0, 3, NA, c(1, 2), -1)) {
      expect_false(s$replace(i, a))
      expect_false(s$remove(i))
    }
    expect_equal(s$rules(), list(a, b))

    expect_true(s$replace(2, a))
    expect_equal(s$rules(), list(a, a))
    expect_true(s$remove(1))
    expect_equal(s$rules(), list(a))

    s$set_combine("all")
    expect_equal(s$combine(), "all")
    expect_error(s$set_combine("some"))

    s$reset(list(first = b), "all")
    expect_equal(s$rules(), list(b))   # names dropped
    expect_equal(s$combine(), "all")
    s$reset()
    expect_equal(s$rules(), list())
    expect_equal(s$combine(), "any")

    s$add(a)
    s$clear()
    expect_equal(s$rules(), list())
  })
})

# 2. Every rule type survives a session file ------------------------------

rule_data <- data.frame(t = 1:30, x = c(1:28, 80, 95), y = c(30:3, 1, 0))

every_rule <- function() {
  list(
    new_rule("iqr", "x", list(k = 2.25), side = "high"),
    new_rule("mad", "x", list(z = 2.5), side = "low"),
    new_rule("zscore", "y", list(z = 1.75)),
    new_rule("percentile", "x", list(lower = 2.5, upper = 97.5), side = "high"),
    new_rule("bounds", "y", list(min = 2, max = 25)),
    new_rule("esd", "x", list(alpha = 0.01, max_outliers = 4), side = "high"),
    new_rule("hampel", "x", list(window = 3, t = 2.75), side = "low", order = "t"),
    new_rule("residuals", c("x", "y"), list(z = 2.25), side = "low"),
    new_rule("mahalanobis", c("x", "y"), list(p = 0.995))
  )
}

test_that("every test type, with its own settings, round-trips through a session", {
  rules <- every_rule()
  expect_setequal(vapply(rules, `[[`, "", "test"), vapply(outlier_tests(), `[[`, "", "id"))

  path <- withr::local_tempfile(fileext = ".json")
  writeLines(session_to_json(session_state(rule_data, "d", rules = rules, combine = "all")), path)
  loaded <- read_session(path)

  expect_equal(loaded$combine, "all")
  expect_equal(vapply(loaded$rules, describe_rule, ""), vapply(rules, describe_rule, ""))
  expect_equal(loaded$rules, rules)
  expect_equal(flag_rules(rule_data, loaded$rules, "any")$ids,
               flag_rules(rule_data, rules, "any")$ids)
})

# 3. Speed of the slower tests ---------------------------------------------

test_that("Mahalanobis, residuals and Hampel are quick on 100k rows", {
  skip_on_cran()
  set.seed(7)
  n <- 1e5
  big <- data.frame(t = seq_len(n), x = stats::rnorm(n))
  big$y <- 2 * big$x + stats::rnorm(n)
  for (rule in list(new_rule("mahalanobis", c("x", "y")),
                    new_rule("residuals", c("x", "y")),
                    new_rule("hampel", "x", order = "t"))) {
    time <- system.time(flags <- rule_flags(big, rule))[["elapsed"]]
    expect_length(flags, n)
    expect_lt(time, 2, label = paste(rule$test, "seconds"))
  }
})

# 4. Sessions saved before outlier rules existed --------------------------

test_that("a session file without outlier rules loads with none", {
  df <- prepare_data(rule_data)
  state <- session_state(df, "old", batches = list(c(2L, 4L)))
  state$outliers <- NULL       # as written by 0.6.0
  path <- withr::local_tempfile(fileext = ".json")
  writeLines(session_to_json(state), path)
  expect_false(grepl("outliers", paste(readLines(path), collapse = "\n")))

  loaded <- read_session(path)
  expect_equal(loaded$rules, list())
  expect_equal(loaded$combine, "any")
  expect_equal(loaded$batches, list(c(2L, 4L)))
  expect_silent(check_session(loaded, df))
  expect_false(grepl("outlier", describe_session(loaded)))
})

# 5. Every tab starts and survives a new upload -----------------------------

test_that("every tab starts and survives a new upload with other columns", {
  first <- withr::local_tempfile(fileext = ".csv")
  second <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(data.frame(a = 1:10, b = c(11:19, 90)), first, row.names = FALSE)
  utils::write.csv(data.frame(c = 101:105, d = 1:5), second, row.names = FALSE)

  for (id in names(available_tools())) {
    app <- app_server(get_tools(id), options = app_options(local = TRUE, export_env = new.env()))
    shiny::testServer(app, {
      session$setInputs(`data-header` = TRUE, `data-file` = list(name = "first.csv", datapath = first))
      expect_equal(nrow(data$working()), 10, label = id)
      if (id != "impute") {
        inputs <- stats::setNames(list("a", "b"), paste0(id, c("-vars-x", "-vars-y")))
        do.call(session$setInputs, inputs)
      }
      if (id == "outliers") {
        session$setInputs(`outliers-rules-test` = "iqr", `outliers-rules-var1` = "b",
                          `outliers-rules-param_k` = 1.5, `outliers-rules-side` = "both")
        session$setInputs(`outliers-rules-add` = 1)
        expect_length(data$outlier_rules$rules(), 1)
      }

      session$setInputs(`data-file` = list(name = "second.csv", datapath = second))
      if (id == "outliers") {
        # a rule would be lost, so the upload asks first
        expect_equal(nrow(data$working()), 10, label = id)
        session$setInputs(`data-replace` = 1)
      }
      session$flushReact()
      expect_equal(nrow(data$working()), 5, label = id)
      expect_length(data$removals$removed(), 0)
      expect_equal(data$outlier_rules$rules(), list(), label = id)
    })
  }
})

# 6. Exports stay out of the workspace --------------------------------------

test_that("exports go to a private store, returned by cherry_picker_exports()", {
  expect_false(exists("cherry_picker_output_list", envir = globalenv()))
  options <- app_options(local = TRUE)
  expect_false(identical(options$export_env, globalenv()))
  expect_identical(cherry_picker_exports(), collect_exports(options$export_env))
  expect_output(print(cherry_picker_exports()), "No exports")

  add_export(new_export_entry(prepare_data(mtcars)[1:2, ], "two"), options$export_env)

  out <- cherry_picker_exports()
  expect_s3_class(out, "cherry_exports")
  expect_named(out, c("selections", "imputed", "stats"))
  expect_length(out$selections, 1)
  expect_equal(out$selections[[1]]$comment, "two")
  expect_equal(out$stats, list())
  expect_output(print(out), "\\$selections +1")
  expect_false(exists("cherry_picker_output_list", envir = globalenv()))
  expect_false(exists("selections", envir = globalenv()))

  # a new run starts empty
  app_options(local = TRUE)
  expect_length(cherry_picker_exports()$selections, 0)
})

test_that("hosted and scripted runs return an app object, without a store", {
  expect_null(app_options(local = FALSE)$export_env)
  expect_s3_class(run_app(data = mtcars, local = FALSE), "shiny.appobj")
  app <- build_app(get_tools("picker"), mtcars, stop_on_close = TRUE)
  expect_s3_class(app, "shiny.appobj")
})