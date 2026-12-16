# Selections are vectors of row ids (the ROW_ID column). These helpers keep
# that convention in one place.

#' Add row ids to a selection
#' @noRd
add_to_selection <- function(current, ids) {
  union(current, ids)
}

#' Rows of `df` whose id is in `ids`
#' @noRd
selected_rows <- function(df, ids) {
  df[df[[ROW_ID]] %in% ids, , drop = FALSE]
}

#' Rows of `df` whose id is not in `ids`
#' @noRd
drop_rows <- function(df, ids) {
  df[!(df[[ROW_ID]] %in% ids), , drop = FALSE]
}

#' Summarise a selection against the rows currently shown
#'
#' Only selected rows still present in `df` are counted, so the summary agrees
#' with the plot and the download after filtering.
#'
#' @param df The data frame being shown.
#' @param ids Selected row ids.
#' @return List with `selected`, `total`, `pct` and `colour`.
#' @noRd
selection_summary <- function(df, ids) {
  total <- nrow(df)
  selected <- length(intersect(ids, df[[ROW_ID]]))
  pct <- if (total > 0) (selected / total) * 100 else 0
  list(selected = selected, total = total, pct = pct, colour = selection_colour(pct))
}

#' Counter colour for a selected percentage (see `SELECTION_WARN_PCT`)
#' @noRd
selection_colour <- function(pct) {
  if (pct < SELECTION_WARN_PCT[["green"]]) {
    "green"
  } else if (pct < SELECTION_WARN_PCT[["orange"]]) {
    "orange"
  } else {
    "red"
  }
}
