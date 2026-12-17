#' Variable picker module
#'
#' One dropdown per variable a plot needs. The default is an x and a y axis;
#' other plots can ask for more or differently named variables.
#'
#' @param id Module id.
#' @param labels Named character vector: names are the variable roles (used as
#'   input ids and in the returned list), values are the dropdown labels.
#' @param choices Optional initial choices. Use this when the picker is built
#'   on demand (for example inside a dialog); otherwise leave `NULL` and let
#'   the server fill the choices from the data.
#' @noRd
mod_var_select_ui <- function(id, labels = default_axis_labels(), choices = NULL) {
  ns <- shiny::NS(id)
  roles <- names(labels)
  shiny::tagList(lapply(seq_along(roles), function(i) {
    shiny::selectInput(
      ns(roles[i]), labels[[i]],
      choices = choices,
      selected = if (length(choices) >= i) choices[[i]]
    )
  }))
}

#' @param roles The variable roles, matching `names(labels)` in the UI.
#' @param data Optional reactive data frame. When given, the choices follow
#'   its columns. They are only updated when the columns change (for example
#'   a new upload), not when rows are filtered or removed, and the user's
#'   choices are kept where those columns still exist.
#' @return A reactive returning a named list of chosen column names, one per
#'   role (for example `list(x = "mpg", y = "wt")`).
#' @noRd
mod_var_select_server <- function(id, roles = names(default_axis_labels()), data = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    if (!is.null(data)) {
      shown_columns <- NULL
      shiny::observe({
        df <- data()
        shiny::req(df)
        choices <- plot_columns(df)
        if (identical(choices, shown_columns)) return()
        shown_columns <<- choices
        for (i in seq_along(roles)) {
          if (length(choices) >= i) {
            current <- shiny::isolate(input[[roles[i]]])
            keep <- !is.null(current) && current %in% choices
            shiny::updateSelectInput(session, roles[i], choices = choices,
                                     selected = if (keep) current else choices[i])
          }
        }
      })
    }

    shiny::reactive(stats::setNames(lapply(roles, function(r) input[[r]]), roles))
  })
}

#' Multiple-variable picker module
#'
#' A searchable dropdown where several columns can be chosen, each shown as a
#' removable chip, with "All" and "Clear" links.
#'
#' @param id Module id.
#' @param label Label above the dropdown.
#' @noRd
mod_var_multi_select_ui <- function(id, label = "Variables") {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::selectizeInput(
      ns("vars"), label, choices = NULL, multiple = TRUE, width = "100%",
      options = list(plugins = list("remove_button"),
                     placeholder = "Type to search columns")
    ),
    shiny::div(
      style = "margin: -10px 0 10px 0; font-size: 0.9em;",
      shiny::actionLink(ns("all"), "All"), " | ",
      shiny::actionLink(ns("none"), "Clear")
    )
  )
}

#' @param data Reactive data frame.
#' @param columns Function returning the columns that can be chosen, e.g.
#'   `numeric_columns`.
#' @param n_default How many columns to choose when a dataset first appears.
#' @return A reactive returning the chosen column names, in data order.
#' @noRd
mod_var_multi_select_server <- function(id, data, columns = plot_columns,
                                        n_default = STATS_DEFAULT_VARIABLES) {
  shiny::moduleServer(id, function(input, output, session) {
    choices <- shiny::reactive({
      shiny::req(data())
      columns(data())
    })
    # the choices only change with the columns, not the rows
    choices_now <- shiny::reactiveVal(NULL)
    shiny::observe({
      new <- choices()
      if (identical(new, shiny::isolate(choices_now()))) return()
      choices_now(new)
      # keep the user's choices where the columns still exist; for new
      # columns (a new dataset), start with the first few
      current <- intersect(shiny::isolate(input$vars), new)
      if (length(current) == 0) current <- utils::head(new, n_default)
      choose(new, current)
    })

    choose <- function(choices, selected) {
      shiny::updateSelectizeInput(session, "vars", choices = choices,
                                  selected = if (length(selected)) selected else character(0))
    }
    shiny::observeEvent(input$all, choose(choices_now(), choices_now()))
    shiny::observeEvent(input$none, choose(choices_now(), character(0)))

    shiny::reactive(intersect(choices_now(), input$vars))
  })
}

#' @noRd
default_axis_labels <- function() {
  c(x = "X-axis variable", y = "Y-axis variable")
}
