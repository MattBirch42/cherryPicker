df <- prepare_data(data.frame(
  a = c(1, 2, 3, 4, 100), b = c(10, 20, 30, 40, 50), c = 5:1, d = 1:5,
  txt = letters[1:5], day = as.Date("2024-01-01") + 0:4
))

test_that("shared removals keep batches, undo, restore and reset", {
  shiny::testServer(function(input, output, session) {
    removals <- new_removals()
    data <- shiny::reactiveVal(df)
    working <- removals$apply(data)
  }, {
    expect_null(removals$removed())
    removals$remove(c(1, 2))
    removals$remove(integer(0))
    removals$remove(c(5, NA))
    expect_length(removals$batches(), 2)
    expect_equal(removals$removed(), c(1, 2, 5))
    expect_equal(working()$a, c(3, 4))

    expect_equal(removals$undo(), 5)
    expect_equal(removals$removed(), c(1, 2))
    expect_equal(removals$restore(), c(1, 2))
    expect_null(removals$removed())
    expect_null(removals$undo())

    removals$remove(3)
    removals$reset()
    expect_equal(nrow(working()), 5)
  })
})

test_that("the variable picker offers numeric columns and starts with the first few", {
  data <- shiny::reactiveVal(df)
  updates <- list()
  local_mocked_bindings(
    updateSelectizeInput = function(session, inputId, choices = NULL, selected = NULL, ...) {
      updates[[length(updates) + 1]] <<- list(choices = choices, selected = selected)
    },
    .package = "shiny"
  )
  shiny::testServer(mod_var_multi_select_server,
                    args = list(data = data, columns = numeric_columns, n_default = 3), {
    session$flushReact()
    expect_equal(updates[[1]]$choices, c("a", "b", "c", "d"))
    expect_equal(updates[[1]]$selected, c("a", "b", "c"))

    session$setInputs(vars = c("d", "a"))
    # returned in data order
    expect_equal(session$returned(), c("a", "d"))

    # removing rows keeps the choices and does not update the dropdown
    data(df[1:3, ])
    session$flushReact()
    expect_length(updates, 1)

    session$setInputs(all = 1)
    expect_equal(updates[[2]]$selected, c("a", "b", "c", "d"))
    session$setInputs(none = 1)
    expect_equal(updates[[3]]$selected, character(0))

    # a new dataset keeps chosen columns that still exist
    session$setInputs(vars = c("b"))
    data(prepare_data(data.frame(b = 1:3, z = 3:1)))
    session$flushReact()
    expect_equal(updates[[4]]$choices, c("b", "z"))
    expect_equal(updates[[4]]$selected, "b")

    # and starts again when none do
    data(prepare_data(data.frame(p = 1:3, q = 3:1)))
    session$flushReact()
    expect_equal(updates[[5]]$selected, c("p", "q"))
  })
})

test_that("the statistic picker is one list that ticks the defaults and has hover text", {
  html <- as.character(mod_stat_select_ui("s"))
  expect_match(html, "<label>Statistics</label>")
  expect_match(html, ">Select all<")
  expect_match(html, ">Clear all<")
  expect_length(gregexpr('name="s-stats"', html)[[1]], length(stat_registry()))
  expect_no_match(html, "<strong>")
  expect_match(html, 'title="Values below Q1 - 1.5 x IQR', fixed = TRUE)
  expect_match(html, 'value="data_points" checked="checked"', fixed = TRUE)
  expect_no_match(html, 'value="kurtosis" checked', fixed = TRUE)
})

test_that("the statistic picker returns ticks in registry order, with select/clear all", {
  updates <- list()
  local_mocked_bindings(
    updateCheckboxGroupInput = function(session, inputId, selected = NULL, ...) {
      updates[[inputId]] <<- selected
    },
    .package = "shiny"
  )
  shiny::testServer(mod_stat_select_server, {
    session$setInputs(stats = c("max", "min", "n"))
    expect_equal(session$returned(), c("n", "min", "max"))

    session$setInputs(all = 1)
    expect_equal(updates$stats, vapply(stat_registry(), `[[`, character(1), "id"))
    session$setInputs(none = 1)
    expect_equal(updates$stats, character(0))
  })
})

test_that("the stats table shows a note and blanks until rows are removed", {
  table <- shiny::reactiveVal(stats_table(df, df, "a", "mean", removals_made = FALSE))
  rows <- shiny::reactiveVal(list(full = 5, after = 5))
  shiny::testServer(mod_stats_table_server, args = list(table = table, rows = rows), {
    expect_match(as.character(output$note$html), "No rows removed yet")
    expect_match(output$table, "Mean")
    expect_match(output$table, ">\\s*22\\s*</td>")

    table(stats_table(df, df[1:4, ], "a", "mean"))
    rows(list(full = 5, after = 4))
    session$flushReact()
    expect_match(as.character(output$note$html), "so 1 row removed")
    expect_match(output$table, ">\\s*2.5\\s*</td>")
    expect_match(output$table, "-88.64%")

    table(stats_table(df, df, character(0), "mean"))
    session$flushReact()
    expect_error(output$table, "Choose at least one variable")
  })
})

# ---- the two tabs together ----

two_tabs <- function(data = NULL, env = new.env()) {
  app_server(get_tools(c("picker", "stats")), preloaded_data = data,
             options = app_options(local = TRUE, export_env = env))
}

select_points <- function(session, ids) {
  event <- jsonlite::toJSON(lapply(ids, function(i) list(customdata = i)), auto_unbox = TRUE)
  args <- stats::setNames(list(event), "plotly_selected-picker-scatter-plot")
  do.call(session$setInputs, args)
}

test_that("the app shows one tab per tool, each with its own sidebar", {
  html <- as.character(app_ui(get_tools(c("picker", "stats")), options = app_options(local = TRUE)))
  expect_match(html, 'data-value="picker"')
  expect_match(html, 'data-value="stats"')
  expect_match(html, ">Statistics<")
  expect_match(html, "input.tab === &#39;stats&#39;|input.tab === 'stats'")
  expect_match(html, 'id="stats-export_r-open"')
  expect_match(html, 'id="picker-export_r-open"')
  expect_match(html, "<h2>Cherry Picker</h2>")

  # a single tool still comes after the Import tab, which opens first
  single <- as.character(app_ui(picker_tool()))
  tabs <- regmatches(single, gregexpr('data-value="[a-z]+"', single))[[1]]
  expect_equal(unique(tabs), c('data-value="import"', 'data-value="picker"'))
  expect_match(single, '<li class="active">\\s*<a [^>]*data-value="import"')
  preloaded <- as.character(app_ui(picker_tool(), preloaded = TRUE))
  expect_match(preloaded, '<li class="active">\\s*<a [^>]*data-value="picker"')
  expect_match(preloaded, "Import data first")
  expect_match(preloaded, "Continue to Picker")
  expect_error(as_tool_list(list(picker_tool(), picker_tool())), "only be added once")
})

test_that("removing points on the picker tab fills the after-removal column", {
  env <- new.env()
  data <- data.frame(a = c(1, 2, 3, 4, 100), b = c(5, 4, 3, 2, 1))
  shiny::testServer(two_tabs(data, env), {
    session$setInputs(`picker-vars-x` = "a", `picker-vars-y` = "b",
                      `stats-vars-vars` = "a",
                      `stats-stats-stats` = c("data_points", "n", "mean"))
    expect_match(output$`stats-table-table`, "Data points")
    expect_match(as.character(output$`stats-table-note`$html), "No rows removed yet")

    select_points(session, 5)
    session$setInputs(`picker-remove-remove` = 1)
    expect_match(as.character(output$`stats-table-note`$html), "so 1 row removed")
    # mean drops from 22 to 2.5
    expect_match(output$`stats-table-table`, ">\\s*22\\s*<")
    expect_match(output$`stats-table-table`, ">\\s*2.5\\s*<")
    expect_match(output$`stats-table-table`, "-88.64%")

    session$setInputs(`stats-export_r-open` = 1)
    session$setInputs(`stats-export_r-comment` = "without the outlier",
                      `stats-export_r-confirm` = 1)
    out <- get(STATS_EXPORT_OBJECT_NAME, envir = env)[[1]]
    expect_equal(out$comment, "without the outlier")
    expect_equal(out$table$after_removals, c(4, 4, 2.5))
    expect_equal(out$context$variables, "a")
    expect_equal(out$context$rows_removed, 1)

    session$setInputs(`picker-remove-restore` = 1)
    expect_match(as.character(output$`stats-table-note`$html), "No rows removed yet")
  })
})

test_that("a new upload forgets removals on every tab", {
  shiny::testServer(two_tabs(), {
    path1 <- withr::local_tempfile(fileext = ".csv")
    utils::write.csv(data.frame(a = 1:5, b = 5:1), path1, row.names = FALSE)
    session$setInputs(`data-file` = list(datapath = path1, name = "one.csv"),
                      `data-header` = TRUE)
    session$setInputs(`picker-vars-x` = "a", `picker-vars-y` = "b", `stats-vars-vars` = "a",
                      `stats-stats-stats` = "data_points")
    select_points(session, c(1, 2))
    session$setInputs(`picker-remove-remove` = 1)
    expect_match(as.character(output$`stats-table-note`$html), "so 2 rows removed")

    path2 <- withr::local_tempfile(fileext = ".csv")
    utils::write.csv(data.frame(a = 1:8, b = 8:1), path2, row.names = FALSE)
    session$setInputs(`data-file` = list(datapath = path2, name = "two.csv"))
    session$setInputs(`data-replace` = 1)   # confirms clearing the removed rows
    expect_match(as.character(output$`stats-table-note`$html), "Full data: 8 rows")
    expect_match(as.character(output$`stats-table-note`$html), "No rows removed yet")
  })
})
