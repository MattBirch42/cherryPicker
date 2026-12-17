#' Statistic picker module
#'
#' One list of checkboxes, under a "Statistics" heading, for the statistics
#' in `stat_registry()`, with "Select all" and "Clear all" links. Each
#' statistic's description shows when hovering over it. The registry's
#' defaults start ticked.
#'
#' @param id Module id.
#' @param registry Statistics to offer; see `stat_registry()`.
#' @noRd
mod_stat_select_ui <- function(id, registry = stat_registry()) {
  ns <- shiny::NS(id)
  ids <- vapply(registry, `[[`, character(1), "id")
  shiny::div(
    class = "stat-list",
    shiny::div(
      shiny::tags$label("Statistics"), " ",
      shiny::tags$small(
        shiny::actionLink(ns("all"), "Select all"), " | ",
        shiny::actionLink(ns("none"), "Clear all")
      )
    ),
    shiny::checkboxGroupInput(
      ns("stats"), label = NULL,
      choiceNames = lapply(registry, function(s) shiny::span(s$label, title = s$description)),
      choiceValues = ids,
      selected = ids[vapply(registry, `[[`, logical(1), "default")]
    )
  )
}

#' @return A reactive returning the ticked statistic ids, in registry order.
#' @noRd
mod_stat_select_server <- function(id, registry = stat_registry()) {
  shiny::moduleServer(id, function(input, output, session) {
    ids <- vapply(registry, `[[`, character(1), "id")

    shiny::observeEvent(input$all, {
      shiny::updateCheckboxGroupInput(session, "stats", selected = ids)
    })
    shiny::observeEvent(input$none, {
      shiny::updateCheckboxGroupInput(session, "stats", selected = character(0))
    })

    shiny::reactive(intersect(ids, input$stats))
  })
}
