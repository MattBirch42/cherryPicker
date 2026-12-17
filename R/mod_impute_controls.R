#' Imputation controls module
#'
#' Choose variables (any column; text columns need a method that copies
#' values) and a method, with the method's settings (grouping
#' columns, predictors, a column to order by, a seed), then "Impute" adds a
#' recipe for each chosen variable, replacing any it already had: one method
#' per variable.
#'
#' @param id Module id.
#' @noRd
mod_impute_controls_ui <- function(id) {
  ns <- shiny::NS(id)
  methods <- impute_methods()
  needing <- function(need) {
    ids <- vapply(Filter(function(m) any(need %in% m$needs), methods), `[[`, character(1), "id")
    sprintf("[%s].indexOf(input.method) >= 0", paste0("'", ids, "'", collapse = ","))
  }
  multi <- function(input_id, label) {
    shiny::selectizeInput(ns(input_id), label, choices = NULL, multiple = TRUE, width = "100%",
                          options = list(plugins = list("remove_button")))
  }
  shiny::tagList(
    mod_var_multi_select_ui(ns("vars"), "Variables to impute"),
    shiny::selectInput(ns("method"), "Method", choices = impute_method_choices(), width = "100%"),
    shiny::uiOutput(ns("method_help")),
    shiny::conditionalPanel(needing(c("groups", "groups_optional")), ns = ns,
                            multi("groups", "Group by")),
    shiny::conditionalPanel(needing("predictors"), ns = ns,
                            multi("predictors", "Predictors (numeric)")),
    shiny::conditionalPanel(needing("order"), ns = ns,
                            shiny::selectInput(ns("order"), "Order by", choices = NULL, width = "100%")),
    shiny::conditionalPanel(needing("seed"), ns = ns,
                            shiny::numericInput(ns("seed"), "Random seed", value = 1, step = 1)),
    shiny::actionButton(ns("apply"), "Impute", icon = shiny::icon("wand-magic-sparkles"),
                        class = "btn-primary", width = "100%")
  )
}

#' @param data Reactive data after filters (with `ROW_ID`).
#' @param imputations Shared imputations from `new_imputations()`.
#' @param removed Reactive removed row ids.
#' @noRd
mod_impute_controls_server <- function(id, data, imputations, removed) {
  shiny::moduleServer(id, function(input, output, session) {
    vars <- mod_var_multi_select_server("vars", data, columns = imputable_columns, n_default = 0)

    output$method_help <- shiny::renderUI({
      shiny::req(input$method)
      shiny::helpText(get_impute_method(input$method)$description)
    })

    # the settings' choices follow the columns
    columns <- shiny::reactive({
      shiny::req(data())
      list(all = user_columns(data()), numeric = numeric_columns(data()),
           order = order_columns(data()))
    })
    shiny::observeEvent(columns(), {
      cols <- columns()
      keep <- function(current, choices) intersect(current, choices)
      shiny::updateSelectizeInput(session, "groups", choices = cols$all,
                                  selected = keep(input$groups, cols$all))
      shiny::updateSelectizeInput(session, "predictors", choices = cols$numeric,
                                  selected = keep(input$predictors, cols$numeric))
      order <- keep(input$order, cols$order)
      shiny::updateSelectInput(session, "order", choices = cols$order,
                               selected = if (length(order)) order else cols$order[1])
    })

    shiny::observeEvent(input$apply, {
      chosen <- vars()
      if (length(chosen) == 0) {
        return(shiny::showNotification("Choose at least one variable to impute.", type = "warning"))
      }
      recipes <- tryCatch(
        check_recipe_types(lapply(chosen, function(v) new_recipe(
          v, input$method, groups = input$groups, predictors = input$predictors,
          order = input$order, seed = input$seed
        )), data()),
        error = notify_error
      )
      if (is.null(recipes)) return()
      imputations$set(recipes)
      message <- paste0("Imputing ", toString(chosen), ": ", describe_recipe(recipes[[1]]), ".")
      if (length(removed()) == 0) {
        message <- paste(message, "Values are imputed for removed rows: remove points on the Picker tab.")
      }
      shiny::showNotification(message, type = "message")
    })
  })
}

#' Columns that can order rows: numbers, dates and date-times
#' @noRd
order_columns <- function(df) {
  cols <- plot_columns(df)
  cols[vapply(df[cols], function(x) {
    (is.numeric(x) && !is.object(x)) || inherits(x, c("Date", "POSIXt"))
  }, logical(1))]
}
