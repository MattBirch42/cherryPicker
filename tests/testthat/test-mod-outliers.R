stats_app <- function(data, env = new.env()) {
  app_server(get_tools(STATS_TOOLS), preloaded_data = data,
             options = app_options(local = TRUE, export_env = env))
}

# x: 1..20 plus two far points (rows 21, 22); y: 1..22
outlier_data <- data.frame(t = 1:22, x = c(1:20, 60, 90), y = 1:22)

add_rule <- function(session, test, ..., var1 = "x") {
  args <- list(...)
  names(args) <- paste0("outliers-rules-", names(args))
  do.call(session$setInputs, c(list(`outliers-rules-test` = test, `outliers-rules-var1` = var1), args))
  session$setInputs(`outliers-rules-add` = (session$input$`outliers-rules-add` %||% 0) + 1)
}
`%||%` <- function(a, b) if (is.null(a)) b else a
flagged_text <- function(output) as.character(output$`outliers-counter-counter`$html)
rules_html <- function(output) as.character(output$`outliers-rules-rules`$html)

test_that("cherry_picker_stats() opens Outliers, Imputation and Statistics", {
  html <- as.character(app_ui(get_tools(STATS_TOOLS), options = app_options(local = TRUE)))
  tabs <- regmatches(html, gregexpr('data-value="[a-z]+"', html))[[1]]
  expect_equal(unique(tabs), c('data-value="outliers"', 'data-value="impute"', 'data-value="stats"'))
  expect_match(html, "Cherry Picker Stats")
  expect_match(html, "Remove Flagged Points")
  expect_match(html, "Without Flagged Points")
  # view-only: no box / lasso mode choice
  expect_false(grepl("outliers-scatter-mode", html))
  expect_s3_class(cherry_picker_stats(mtcars), "shiny.appobj")
})

test_that("a rule flags rows, which show in the counter and table", {
  shiny::testServer(stats_app(outlier_data), {
    session$setInputs(`outliers-vars-x` = "t", `outliers-vars-y` = "x")
    expect_match(rules_html(output), "No rules yet")
    add_rule(session, "iqr", param_k = 1.5, side = "both")
    expect_equal(data$outlier_rules$rules()[[1]], new_rule("iqr", "x"))
    expect_match(flagged_text(output), "Flagged: 2 / 22")
    expect_match(rules_html(output), "1\\. x: IQR fences \\(Tukey\\), k = 1.5 \\(2 rows\\)")
    expect_match(as.character(output$`outliers-rules-round`$html), "Round 1: 2 rows flagged")
    table <- output$`outliers-table-table`
    expect_match(table, "Flagged by rule")
    expect_match(table, ">\\s*90(\\.00)?\\s*<")
  })
})

test_that("removing flagged rows starts a new round on the rows left", {
  shiny::testServer(stats_app(outlier_data), {
    session$setInputs(`outliers-vars-x` = "t", `outliers-vars-y` = "x")
    add_rule(session, "zscore", param_z = 2.5, side = "both")
    # 90 is the only point beyond 2.5 SDs while 60 is still there
    expect_match(flagged_text(output), "Flagged: 1 / 22")
    session$setInputs(`outliers-remove-remove` = 1)
    expect_equal(data$removals$removed(), 22L)
    # without 90 the spread shrinks, and 60 is now beyond 2.5 SDs
    expect_match(flagged_text(output), "Flagged: 1 / 21")
    expect_match(as.character(output$`outliers-rules-round`$html), "Round 2")
    session$setInputs(`outliers-remove-remove` = 2)
    expect_equal(sort(data$removals$removed()), 21:22)
    session$setInputs(`outliers-remove-undo` = 1)
    expect_match(flagged_text(output), "Flagged: 1 / 21")
  })
})

test_that("rules combine by any or all, and can be removed", {
  shiny::testServer(stats_app(outlier_data), {
    session$setInputs(`outliers-vars-x` = "t", `outliers-vars-y` = "x")
    add_rule(session, "iqr", param_k = 1.5, side = "both")
    add_rule(session, "bounds", param_min = 0, param_max = 70)
    expect_match(flagged_text(output), "Flagged: 2 / 22")
    session$setInputs(`outliers-rules-combine` = "all")
    expect_equal(data$outlier_rules$combine(), "all")
    expect_match(flagged_text(output), "Flagged: 1 / 22")
    session$setInputs(`outliers-rules-remove` = 2)
    expect_length(data$outlier_rules$rules(), 1)
    expect_match(flagged_text(output), "Flagged: 2 / 22")
  })
})

test_that("an edited rule follows the form as it changes", {
  shiny::testServer(stats_app(outlier_data), {
    session$setInputs(`outliers-vars-x` = "t", `outliers-vars-y` = "x")
    add_rule(session, "iqr", param_k = 1.5, side = "both")
    add_rule(session, "zscore", param_z = 3, side = "both")
    # editing rule 1 while the form still shows rule 2 changes nothing
    session$setInputs(`outliers-rules-edit` = 1)
    expect_equal(data$outlier_rules$rules()[[2]]$params$z, 3)
    expect_match(as.character(output$`outliers-rules-form_title`$html), "Editing rule 1")
    # once the form shows rule 1, changes apply to it
    session$setInputs(`outliers-rules-test` = "iqr", `outliers-rules-param_k` = 1.5)
    session$setInputs(`outliers-rules-param_k` = 20)
    expect_equal(data$outlier_rules$rules()[[1]]$params$k, 20)
    expect_equal(data$outlier_rules$rules()[[2]]$params$z, 3)
    session$setInputs(`outliers-rules-done` = 1)
    session$setInputs(`outliers-rules-param_k` = 1)
    expect_equal(data$outlier_rules$rules()[[1]]$params$k, 20)
    expect_match(as.character(output$`outliers-rules-form_title`$html), "Add a rule")
  })
})

test_that("editing the rule the form already shows applies changes at once", {
  # browsers do not resend unchanged inputs, so nothing arrives after "edit"
  shiny::testServer(stats_app(outlier_data), {
    add_rule(session, "iqr", param_k = 1.5, side = "both")
    session$setInputs(`outliers-rules-edit` = 1)
    session$setInputs(`outliers-rules-param_k` = 3)
    expect_equal(data$outlier_rules$rules()[[1]]$params$k, 3)
  })
})

test_that("an invalid form says why and adds nothing", {
  shiny::testServer(stats_app(outlier_data), {
    session$setInputs(`outliers-rules-test` = "percentile", `outliers-rules-var1` = "x",
                      `outliers-rules-param_lower` = 90, `outliers-rules-param_upper` = 10)
    expect_match(as.character(output$`outliers-rules-form_error`$html), "lower percentile")
    session$setInputs(`outliers-rules-add` = 1)
    expect_length(data$outlier_rules$rules(), 0)
  })
})

test_that("exports record the rules", {
  env <- new.env()
  shiny::testServer(stats_app(outlier_data, env), {
    session$setInputs(`outliers-vars-x` = "t", `outliers-vars-y` = "x")
    add_rule(session, "iqr", param_k = 1.5, side = "high")
    session$setInputs(`outliers-export_r-open` = 1)
    session$setInputs(`outliers-export_r-comment` = "", `outliers-export_r-confirm` = 1)
  })
  out <- env$cherry_picker_output_list[[1]]
  expect_equal(out$row_ids, 21:22)
  expect_equal(out$context$outlier_rules, "x: IQR fences (Tukey), k = 1.5, high only")
  expect_equal(out$context$rules_combined, "any")
  expect_false("Flagged by rule" %in% names(out$data))
})

test_that("sessions save and load the rules", {
  file <- tempfile(fileext = ".json")
  shiny::testServer(stats_app(outlier_data), {
    session$setInputs(`outliers-vars-x` = "t", `outliers-vars-y` = "x")
    add_rule(session, "hampel", param_window = 3, param_t = 3, side = "both", order = "t")
    session$setInputs(`outliers-rules-combine` = "all")
    file.copy(output$`session-save`, file)
  })
  saved <- read_session(file)
  expect_equal(saved$rules, list(new_rule("hampel", "x", list(window = 3, t = 3), order = "t")))
  expect_equal(saved$combine, "all")

  shiny::testServer(stats_app(outlier_data), {
    session$setInputs(`session-file` = list(datapath = file))
    expect_equal(data$outlier_rules$rules(), saved$rules)
    expect_equal(data$outlier_rules$combine(), "all")
  })
})

test_that("sessions saved before outlier rules still load", {
  state <- session_state(prepare_data(outlier_data), "d")
  state$outliers <- NULL
  file <- tempfile(fileext = ".json")
  writeLines(session_to_json(state), file)
  loaded <- read_session(file)
  expect_equal(loaded$rules, list())
  expect_equal(loaded$combine, "any")
  expect_equal(describe_session(loaded), "Loaded session: 0 filters, 0 rows removed, 0 imputations.")
})

test_that("a session's rules must use numeric columns of the data", {
  state <- session_state(prepare_data(outlier_data), "d", rules = list(new_rule("iqr", "x")))
  file <- tempfile(fileext = ".json")
  writeLines(session_to_json(state), file)
  other <- prepare_data(transform(outlier_data, x = as.character(x)))
  expect_error(check_session(read_session(file), other), "x is not")
})

test_that("outlier rule state can be replaced, cleared and kept in range", {
  shiny::testServer(function(input, output, session) {
    rules <- new_outlier_rules()
    rules$add(new_rule("iqr", "x"))
    rules$add(new_rule("iqr", "y"))
    expect_false(rules$replace(5, new_rule("iqr", "t")))
    expect_false(rules$remove(0))
    expect_true(rules$replace(2, new_rule("iqr", "t")))
    expect_equal(shiny::isolate(rules$rules())[[2]]$variables, "t")
    rules$clear()
    expect_length(shiny::isolate(rules$rules()), 0)
    rules$reset(list(a = new_rule("iqr", "x")), "all")
    expect_null(names(shiny::isolate(rules$rules())))
    expect_equal(shiny::isolate(rules$combine()), "all")
    expect_error(rules$set_combine("some"))
  }, {})
})
