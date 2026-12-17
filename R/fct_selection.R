# Selections are vectors of row ids (the ROW_ID column). These helpers keep
# that convention in one place.

#' Add row ids to a selection
#' @noRd
add_to_selection <- function(current, ids) {
  as_selection(union(current, clean_ids(ids)))
}

#' Remove row ids from a selection
#' @noRd
remove_from_selection <- function(current, ids) {
  as_selection(setdiff(current, clean_ids(ids)))
}

#' Select unselected ids and deselect selected ones (for clicks)
#' @noRd
toggle_selection <- function(current, ids) {
  ids <- clean_ids(ids)
  as_selection(c(setdiff(current, ids), setdiff(ids, current)))
}

#' Drop missing ids, which plot events can contain
#' @noRd
clean_ids <- function(ids) {
  ids[!is.na(ids)]
}

#' Empty selections are NULL
#' @noRd
as_selection <- function(ids) {
  if (length(ids) == 0) NULL else ids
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
