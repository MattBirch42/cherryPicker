#' The Outliers tool
#'
#' The first tab of `cherry_picker_stats()`. Like the Picker, but points are
#' flagged by outlier rules (see `mod_outlier_rules_server()`) instead of
#' being clicked: the plot is view-only, shows flagged points in red and
#' draws the rules' cut-offs. Flagged rows can be exported and removed like
#' selected ones; the rules then run again on the remaining rows, so outliers
#' can be removed in rounds.
#'
#' @return A `cherry_tool` (see `new_tool()`).
#' @noRd
outliers_tool <- function() {
  new_tool(
    id = "outliers",
    title = "Cherry Picker Stats",
    tab_label = "Outliers",
    ui = outliers_ui,
    server = outliers_server
  )
}

#' @noRd
outliers_ui <- function(id, options = app_options()) {
  ns <- shiny::NS(id)
  list(
    sidebar = shiny::tagList(
      shiny::div(style = "margin: 20px 0;", mod_selection_counter_ui(ns("counter"))),
      mod_var_select_ui(ns("vars")),
      mod_outlier_rules_ui(ns("rules")),
      export_buttons_ui(ns, can_export_to_r(options)),
      shiny::div(style = "margin-top: 5px;", mod_compare_ui(ns("compare"), what = "Flagged")),
      shiny::div(style = "margin-top: 20px;",
                 mod_remove_rows_ui(ns("remove"), remove_label = "Remove Flagged Points"))
    ),
    main = shiny::tagList(
      mod_scatter_select_ui(ns("scatter"), selectable = FALSE),
      mod_selected_table_ui(ns("table"), title = "Flagged rows")
    )
  )
}

#' @noRd
outliers_server <- function(id, data, options = app_options()) {
  shiny::moduleServer(id, function(input, output, session) {
    # Data flow: working data (filtered, minus removed rows) -> rules ->
    # flagged rows -> plot, counter, table, exports. The flagged rows are
    # held in a selection, so the Picker's modules show and remove them.
    working <- data$working
    selection <- new_selection()
    vars <- mod_var_select_server("vars", data = working)

    round <- shiny::reactive(length(data$removals$batches()) + 1)
    rules <- mod_outlier_rules_server("rules", working, vars, data$outlier_rules, round)
    shiny::observe(selection$set(rules$flags()$ids))

    mod_scatter_select_server("scatter", working, vars, selection, selectable = FALSE,
                              guides = rules$guides)
    # Which round each removed row went in, and the rules that flagged it,
    # recorded as the remove button is pressed (before the removal: this
    # observer runs first). Rows brought back by Undo or Restore drop out;
    # a row removed again later keeps only its latest round.
    history <- shiny::reactiveVal(flag_record(list(), list(), 1))
    shiny::observeEvent(input[["remove-remove"]], {
      f <- rules$flags()
      f$ids <- intersect(f$ids, working()[[ROW_ID]])
      history(rbind(history(), flag_record(f, data$outlier_rules$rules(), round())))
    }, priority = 10)
    shiny::observeEvent(data$raw(), history(flag_record(list(), list(), 1)))
    removal_rounds <- shiny::reactive({
      h <- history()
      h <- h[h[[ROW_ID]] %in% data$removals$removed(), , drop = FALSE]
      h[!duplicated(h[[ROW_ID]], fromLast = TRUE), , drop = FALSE]
    })
    mod_remove_rows_server("remove", data$filtered, selection, data$removals,
                           details = removal_rounds)

    flagged <- shiny::reactive(selected_rows(working(), selection$ids()))
    # the table also says which rules flagged each row
    flagged_table <- shiny::reactive({
      rows <- flagged()
      f <- rules$flags()
      rows[["Flagged by rule"]] <- f$by[match(rows[[ROW_ID]], f$ids)]
      rows
    })
    context <- shiny::reactive({
      c(
        export_context(
          dataset = data$name(),
          variables = vars(),
          filters = data$filters(),
          rows_removed = length(data$removals$removed())
        ),
        list(outlier_rules = vapply(data$outlier_rules$rules(), describe_rule, character(1)),
             rules_combined = data$outlier_rules$combine(),
             removal_rounds = stats::setNames(removal_rounds(), c("row_id", "round", "flagged_by")))
      )
    })

    mod_selection_counter_server("counter", working, selection$ids, label = "Flagged")
    mod_selected_table_server("table", flagged_table,
                              empty_text = "Add an outlier rule to flag rows; they are listed here.",
                              noun = "flagged")
    mod_compare_server("compare", working, selection$ids)
    export_buttons_server(flagged, options, context)
  })
}
