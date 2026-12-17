# Notifications shared by several modules.

#' Show an error as a notification that stays until closed
#'
#' Returns `NULL`, so it can be used directly as a `tryCatch()` handler.
#' @noRd
notify_error <- function(e) {
  shiny::showNotification(conditionMessage(e), type = "error", duration = NULL)
  NULL
}

#' @noRd
notify_nothing_selected <- function() {
  shiny::showNotification(NOTHING_SELECTED_MESSAGE, type = "warning")
}

NOTHING_SELECTED_MESSAGE <- "No points selected. Click, box or lasso points on the plot first."

#' Warn that an export has nothing in it
#' @param spec An `export_spec()`.
#' @noRd
notify_nothing_to_export <- function(spec) {
  shiny::showNotification(spec$nothing_message, type = "warning")
}

#' @noRd
notify_nothing_removed <- function() {
  shiny::showNotification("No rows have been removed.", type = "warning")
}
