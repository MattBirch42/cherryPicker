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
        choices <- user_columns(df)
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

#' @noRd
default_axis_labels <- function() {
  c(x = "X-axis variable", y = "Y-axis variable")
}
