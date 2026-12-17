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
  shiny::showNotification(
    "No points selected. Click, box or lasso points on the plot first.",
    type = "warning"
  )
}

#' @noRd
notify_nothing_removed <- function() {
  shiny::showNotification("No rows have been removed.", type = "warning")
}
