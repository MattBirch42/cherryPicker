#' Imputation recipes, shared by every tab
#'
#' Holds at most one recipe (see `new_recipe()`) per variable. Only recipes
#' are stored: imputed values are computed from them by `result()`, so they
#' follow any change in removals or filters. Every change can be undone.
#'
#' @return A list:
#'   - `recipes()`: reactive named list of recipes, keyed by variable
#'   - `set(recipes)`: add recipes, replacing any for the same variables
#'   - `remove(variable)`: drop one variable's recipe
#'   - `clear()`: drop all recipes
#'   - `undo()`: go back to the recipes before the last change
#'   - `can_undo()`: reactive, whether there is a change to undo
#'   - `reset(recipes = list())`: replace all recipes and forget the undo
#'     history, e.g. for a new dataset or a loaded session
#'   - `result(data, removed)`: reactive `impute_data()` result for the
#'     reactive `data` (after filters) and reactive `removed` (removed ids)
#' @noRd
new_imputations <- function() {
  recipes <- shiny::reactiveVal(list())
  history <- shiny::reactiveVal(list())

  change <- function(new) {
    current <- shiny::isolate(recipes())
    if (identical(new, current)) return(invisible(FALSE))
    history(c(shiny::isolate(history()), list(current)))
    recipes(new)
    invisible(TRUE)
  }

  list(
    recipes = shiny::reactive(recipes()),
    set = function(new) {
      current <- shiny::isolate(recipes())
      for (r in new) current[[r$variable]] <- r
      change(current)
    },
    remove = function(variable) {
      current <- shiny::isolate(recipes())
      current[[variable]] <- NULL
      change(current)
    },
    clear = function() change(list()),
    undo = function() {
      h <- shiny::isolate(history())
      if (length(h) == 0) return(invisible(FALSE))
      recipes(h[[length(h)]])
      history(h[-length(h)])
      invisible(TRUE)
    },
    can_undo = shiny::reactive(length(history()) > 0),
    reset = function(new = list()) {
      history(list())
      recipes(stats::setNames(new, vapply(new, `[[`, character(1), "variable")))
    },
    result = function(data, removed) {
      shiny::reactive({
        shiny::req(data())
        impute_data(data(), removed(), recipes())
      })
    }
  )
}
