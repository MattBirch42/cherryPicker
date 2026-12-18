# The Import tab: the first tab of every app, owned by the shell rather than
# being a tool. It loads the data (upload, or a note that it came from R),
# shows the filters, a preview and a column summary, and holds Save / Load
# Session. Its modules keep their ids ("data", "filter", "session").

# Value of the Import tab in the tabset.
IMPORT_TAB <- "import"

# Rows shown in the Import tab's preview.
PREVIEW_ROWS <- 10

#' Sidebar of the Import tab
#' @param next_label Label of the tab "Continue" goes to.
#' @noRd
import_sidebar_ui <- function(next_label) {
  shiny::tagList(
    shiny::h4("Session"),
    shiny::helpText("Save your filters, removed rows, imputations and outlier rules, ",
                    "or load them for the same data later."),
    mod_session_ui("session"),
    shiny::hr(),
    shiny::conditionalPanel(
      "output.has_data",
      shiny::actionButton("continue", paste("Continue to", next_label, "\u2192"),
                          class = "btn-primary", width = "100%")
    )
  )
}

#' Main area of the Import tab
#' @noRd
import_main_ui <- function() {
  shiny::tagList(
    shiny::h4("1. Data"),
    mod_data_source_ui("data"),
    shiny::conditionalPanel(
      "output.has_data",
      shiny::h4("2. Filters (optional)"),
      mod_filter_ui("filter"),
      shiny::hr(),
      shiny::h4("Preview"),
      shiny::div(style = "overflow-x: auto;", shiny::tableOutput("import_preview")),
      shiny::h4("Columns"),
      shiny::tableOutput("import_columns")
    )
  )
}

#' Server parts of the Import tab that are not modules
#'
#' @param source,filter The data source and filter modules' return values.
#' @param first_tab Id of the tab "Continue" goes to.
#' @noRd
import_server <- function(input, output, session, source, filter, first_tab) {
  shiny::observeEvent(input$continue, {
    shiny::updateTabsetPanel(session, "tab", selected = first_tab)
  })

  output$import_preview <- shiny::renderTable({
    df <- filter$data()
    shiny::req(df)
    utils::head(df[user_columns(df)], PREVIEW_ROWS)
  }, striped = TRUE, spacing = "xs")

  output$import_columns <- shiny::renderTable({
    df <- source$data()
    shiny::req(df)
    column_summary(df)
  }, striped = TRUE, spacing = "xs")

  output$filter_status <- shiny::renderUI({
    df <- source$data()
    shiny::req(df)
    n <- length(filter$applied())
    if (n == 0) return(NULL)
    shiny::div(
      class = "text-info", style = "margin-bottom: 15px;",
      shiny::strong(sprintf("Filtered: %s / %s rows", format(nrow(filter$data()), big.mark = ","),
                            format(nrow(df), big.mark = ","))),
      sprintf(" (%d filter%s; change them on the Import tab)", n, if (n == 1) "" else "s")
    )
  })
}

#' One row per column: name, type, missing values and distinct values
#' @noRd
column_summary <- function(df) {
  cols <- user_columns(df)
  data.frame(
    Column = cols,
    Type = vapply(df[cols], column_type, character(1)),
    Missing = vapply(df[cols], function(x) sum(is.na(x)), integer(1)),
    Distinct = vapply(df[cols], function(x) length(unique(x[!is.na(x)])), integer(1)),
    row.names = NULL, check.names = FALSE
  )
}

#' A column's type, in words
#' @noRd
column_type <- function(x) {
  if (inherits(x, "POSIXt")) return("date-time")
  if (inherits(x, "Date")) return("date")
  if (is.factor(x)) return("factor")
  if (is.logical(x)) return("logical")
  if (is_plain_numeric(x)) return(if (is.integer(x)) "integer" else "number")
  if (is.character(x)) return("text")
  class(x)[1]
}

#' Work a new dataset would clear, in words, or NULL if there is none
#'
#' @param removals,imputations,outlier_rules The shell's shared state.
#' @noRd
unsaved_work <- function(removals, imputations, outlier_rules) {
  plural <- function(n, word) sprintf("%d %s%s", n, word, if (n == 1) "" else "s")
  n_removed <- length(shiny::isolate(removals$removed()))
  n_imputed <- length(shiny::isolate(imputations$recipes()))
  n_rules <- length(shiny::isolate(outlier_rules$rules()))
  parts <- c(
    if (n_removed > 0) plural(n_removed, "removed row"),
    if (n_imputed > 0) plural(n_imputed, "imputed variable"),
    if (n_rules > 0) plural(n_rules, "outlier rule")
  )
  if (length(parts) == 0) return(NULL)
  paste(parts, collapse = ", ")
}
