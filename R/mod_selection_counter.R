#' Selection counter module
#'
#' Shows "Selected: x / y (z%)", coloured by `selection_colour()`.
#'
#' @param id Module id.
#' @noRd
mod_selection_counter_ui <- function(id) {
  shiny::uiOutput(shiny::NS(id)("counter"))
}

#' @param data Reactive data frame being shown.
#' @param selected Reactive vector of selected row ids.
#' @param label Word before the count, e.g. "Flagged".
#' @noRd
mod_selection_counter_server <- function(id, data, selected, label = "Selected") {
  shiny::moduleServer(id, function(input, output, session) {
    output$counter <- shiny::renderUI({
      shiny::req(data())
      s <- selection_summary(data(), selected())
      shiny::tags$p(
        paste0(label, ": ", s$selected, " / ", s$total, " (", sprintf("%.2f", s$pct), "%)"),
        style = paste0("font-weight: bold; color: ", s$colour, ";")
      )
    })
  })
}
