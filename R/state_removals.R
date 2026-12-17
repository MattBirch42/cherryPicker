#' Rows removed from the session, shared by every tab
#'
#' Removals are kept as batches, one per "Remove" click, so the last one can
#' be undone. Rows are only hidden, never deleted. The shell creates one of
#' these and gives it to every tool, so a removal on one tab shows on all.
#'
#' Like `new_selection()`, the functions can be called from observers; they
#' do not take a dependency on the current state.
#'
#' @return A list:
#'   - `removed()`: reactive vector of all removed row ids, or `NULL`
#'   - `batches()`: reactive list of removed batches, oldest first
#'   - `remove(ids)`: remove a batch of rows (ignored when empty)
#'   - `undo()`: bring back the last batch; returns its ids
#'   - `restore()`: bring back everything; returns the ids
#'   - `reset()`: forget all removals, e.g. for a new dataset
#'   - `load(batches)`: replace all removals with a list of batches
#'   - `apply(data)`: reactive returning `data()` without the removed rows
#' @noRd
new_removals <- function() {
  batches <- shiny::reactiveVal(list())
  removed <- shiny::reactive({
    ids <- unlist(batches())
    if (length(ids) == 0) NULL else ids
  })

  list(
    removed = removed,
    batches = shiny::reactive(batches()),
    remove = function(ids) {
      ids <- clean_ids(ids)
      if (length(ids) > 0) batches(c(shiny::isolate(batches()), list(ids)))
      invisible(ids)
    },
    undo = function() {
      b <- shiny::isolate(batches())
      if (length(b) == 0) return(invisible(NULL))
      batches(b[-length(b)])
      invisible(b[[length(b)]])
    },
    restore = function() {
      ids <- shiny::isolate(removed())
      batches(list())
      invisible(ids)
    },
    reset = function() batches(list()),
    # replace all removals, e.g. from a saved session
    load = function(new) batches(Filter(length, lapply(new, clean_ids))),
    apply = function(data) {
      shiny::reactive({
        shiny::req(data())
        drop_rows(data(), removed())
      })
    }
  )
}
