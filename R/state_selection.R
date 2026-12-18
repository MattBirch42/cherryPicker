#' Shared selection state
#'
#' Holds the selected row ids for a tool. Create one per tool and pass it to
#' every module that reads or changes the selection (plot, counter, exports,
#' remove/restore), so none of them depends on another.
#'
#' Must be created inside a Shiny server function or module.
#'
#' @return A list with:
#'   - `ids()`: reactive, the selected row ids (`NULL` when empty)
#'   - `add(ids)`, `remove(ids)`, `toggle(ids)`: change the selection
#'   - `set(ids)`: replace it, e.g. with the rows flagged by outlier rules
#'   - `clear()`: empty it
#' @noRd
new_selection <- function() {
  ids <- shiny::reactiveVal(NULL)
  update <- function(f) function(new) ids(f(shiny::isolate(ids()), new))
  list(
    ids = shiny::reactive(ids()),
    add = update(add_to_selection),
    remove = update(remove_from_selection),
    toggle = update(toggle_selection),
    set = function(new) ids(add_to_selection(NULL, new)),
    clear = function() ids(NULL)
  )
}
