df <- prepare_data(data.frame(
  t = 1:10, g = rep(c("a", "b"), 5),
  x = c(2, 4, 6, 8, 10, 12, 14, 16, 18, 100), y = 1:10,
  stringsAsFactors = FALSE
))

test_that("shared imputations keep one recipe per variable", {
  shiny::testServer(function(input, output, session) {
    imputations <- new_imputations()
    data <- shiny::reactiveVal(df)
    removed <- shiny::reactiveVal(c(2, 5))
    result <- imputations$result(data, removed)
  }, {
    expect_length(imputations$recipes(), 0)
    imputations$set(list(new_recipe("x", "mean"), new_recipe("y", "median")))
    imputations$set(list(new_recipe("x", "median")))
    expect_equal(names(imputations$recipes()), c("x", "y"))
    expect_equal(imputations$recipes()$x$method, "median")
    expect_equal(nrow(result()$details), 4)

    # values follow the removals
    removed(2)
    expect_equal(nrow(result()$details), 2)

    imputations$remove("y")
    expect_equal(names(imputations$recipes()), "x")
    imputations$clear()
    expect_length(imputations$recipes(), 0)
  })
})

test_that("the controls add recipes for the chosen variables", {
  imputations <- NULL
  notes <- character(0)
  local_mocked_bindings(
    showNotification = function(ui, ...) notes <<- c(notes, as.character(ui)),
    .package = "shiny"
  )
  shiny::testServer(function(input, output, session) {
    imputations <<- new_imputations()
    removed <- shiny::reactiveVal(c(2, 5))
    mod_impute_controls_server("c", shiny::reactive(df), imputations, removed)
  }, {
    session$setInputs(`c-apply` = 1)
    expect_match(notes[1], "Choose at least one variable")

    session$setInputs(`c-vars-vars` = c("x", "y"), `c-method` = "group_mean", `c-groups` = NULL,
                      `c-apply` = 2)
    expect_match(notes[2], "grouping column")
    expect_length(imputations$recipes(), 0)

    session$setInputs(`c-groups` = "g", `c-apply` = 3)
    expect_equal(names(imputations$recipes()), c("x", "y"))
    expect_equal(imputations$recipes()$x$groups, "g")
    expect_match(notes[3], "Imputing x, y: Grouped mean by g")

    # one method per variable: a new method replaces the old
    session$setInputs(`c-vars-vars` = "x", `c-method` = "interpolate", `c-order` = "t",
                      `c-apply` = 4)
    expect_equal(imputations$recipes()$x$method, "interpolate")
    expect_equal(imputations$recipes()$y$method, "group_mean")
  })
  expect_equal(order_columns(prepare_data(data.frame(a = 1, d = Sys.Date(), s = "x"))), c("a", "d"))
})

test_that("the summary lists imputations with accuracy, and removes them", {
  imputations <- NULL
  shiny::testServer(function(input, output, session) {
    imputations <<- new_imputations()
    removed <- shiny::reactiveVal(integer(0))
    data <- shiny::reactive(df)
    result <- imputations$result(data, removed)
    mod_impute_summary_server("s", result, imputations, removed)
  }, {
    expect_match(as.character(output$`s-summary`$html), "No rows removed yet")
    expect_match(as.character(output$`s-summary`$html), "No imputations yet")

    removed(c(2, 10))
    imputations$set(list(new_recipe("x", "mean")))
    session$flushReact()
    html <- as.character(output$`s-summary`$html)
    expect_match(html, "2 rows removed")
    expect_match(html, "<td>Mean</td>")
    expect_match(html, "Mean abs. error")
    expect_match(html, "s-remove")
    expect_match(output$`s-values`, "How")
    expect_match(output$`s-values`, ">\\s*100\\s*<")

    session$setInputs(`s-remove` = "x")
    expect_length(imputations$recipes(), 0)
    imputations$set(list(new_recipe("x", "mean")))
    session$setInputs(`s-clear` = 1)
    expect_length(imputations$recipes(), 0)
  })
})

test_that("the information box shows row, original and imputed values, or bar counts", {
  res <- impute_data(df, c(2, 5), list(new_recipe("x", "mean")))
  pd <- imputation_plot_data(res, "x", "y")
  m <- format_value(mean(df$x[-c(2, 5)]))

  expect_match(as.character(hover_info(NULL, pd, res$details, "x", "y")), "Hover over a point")

  blue <- data.frame(curveNumber = IMPUTE_TRACES$imputed, customdata = 2)
  html <- as.character(hover_info(blue, pd, res$details, "x", "y"))
  expect_match(html, "Row 2")
  expect_match(html, paste0("original 4, imputed ", m), fixed = TRUE)
  expect_match(html, "Mean of 8 kept rows")
  expect_no_match(html, ">t<|>g<")  # no full row

  grey <- data.frame(curveNumber = IMPUTE_TRACES$kept, customdata = 3)
  html <- as.character(hover_info(grey, pd, res$details, "x", "y"))
  expect_match(html, "Row 3")
  expect_match(html, "Not imputed")

  # the y histogram bar holding y = 5 (bins of 0.5): one imputed row
  bar <- data.frame(curveNumber = IMPUTE_TRACES$y_hist[2], x = 1, y = 5.25)
  html <- as.character(hover_info(bar, pd, res$details, "x", "y"))
  expect_match(html, "y: 5 to 5.5")
  expect_match(html, "0 kept, 1 imputed")

  # fallbacks are marked
  b_rows <- df$.row_uid[df$g == "b"]
  res <- impute_data(df, b_rows, list(new_recipe("x", "group_mean", groups = "g")))
  html <- as.character(point_info(2, res$details, "x"))
  expect_match(html, "text-warning")
})

# ---- the three tabs together ----

three_tabs <- function(data, env = new.env()) {
  app_server(get_tools(DEFAULT_TOOLS), preloaded_data = data,
             options = app_options(local = TRUE, export_env = env))
}

select_points <- function(session, ids) {
  event <- jsonlite::toJSON(lapply(ids, function(i) list(curveNumber = 2, customdata = i)),
                            auto_unbox = TRUE)
  do.call(session$setInputs, stats::setNames(list(event), "plotly_selected-picker-scatter-plot"))
}

test_that("the Imputation tab sits between Picker and Statistics", {
  html <- as.character(app_ui(get_tools(DEFAULT_TOOLS), options = app_options(local = TRUE)))
  tabs <- regmatches(html, gregexpr('data-value="[a-z]+"', html))[[1]]
  expect_equal(unique(tabs), c('data-value="picker"', 'data-value="impute"', 'data-value="stats"'))
  expect_match(html, ">Imputation<")
  expect_match(html, 'id="impute-export_r-open"')
})

test_that("removing, imputing and the Statistics tab work together", {
  env <- new.env()
  data <- data.frame(t = 1:10, x = c(2, 4, 6, 8, 10, 12, 14, 16, 18, 100))
  shiny::testServer(three_tabs(data, env), {
    session$setInputs(`picker-vars-x` = "t", `picker-vars-y` = "x",
                      `stats-vars-vars` = "x", `stats-stats-stats` = c("data_points", "mean"))
    select_points(session, 10)
    session$setInputs(`picker-remove-remove` = 1)

    session$setInputs(`impute-controls-vars-vars` = "x", `impute-controls-method` = "interpolate",
                      `impute-controls-order` = "t", `impute-controls-apply` = 1)
    # row 10 is after the last kept value: the nearest (18) is used
    expect_equal(data$imputed()$details$imputed, 18)
    expect_match(as.character(output$`impute-summary-summary`$html), "Linear interpolation by t")

    table <- output$`stats-table-table`
    expect_match(table, "With imputation")
    # data points: 10 full, 9 after removal, 10 with imputation; mean 19 -> 10 -> 10.8
    expect_match(table, ">\\s*10.8\\s*<")
    expect_match(as.character(output$`stats-table-note`$html), "filled in for x")

    session$setInputs(`impute-export_r-open` = 1)
    session$setInputs(`impute-export_r-comment` = "interpolated", `impute-export_r-confirm` = 1)
    out <- get(IMPUTED_EXPORT_OBJECT_NAME, envir = env)[[1]]
    expect_equal(out$data$x[10], 18)
    expect_equal(which(out$data$x_imputed), 10)
    expect_equal(out$imputations, c(x = "Linear interpolation by t"))
    expect_equal(out$accuracy$mae, 82)
    expect_equal(out$comment, "interpolated")

    # restoring the row leaves nothing to impute
    session$setInputs(`picker-remove-restore` = 1)
    expect_equal(nrow(data$imputed()$details), 0)
    expect_no_match(output$`stats-table-table`, "With imputation")
  })
})
