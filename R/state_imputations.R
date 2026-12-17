#' Imputation recipes, shared by every tab
#'
#' Holds at most one recipe (see `new_recipe()`) per variable. Only recipes
#' are stored: imputed values are computed from them by `result()`, so they
#' follow any change in removals or filters.
#'
#' @return A list:
#'   - `recipes()`: reactive named list of recipes, keyed by variable
#'   - `set(recipes)`: add recipes, replacing any for the same variables
#'   - `remove(variable)`: drop one variable's recipe
#'   - `clear()`: drop all recipes
#'   - `result(data, removed)`: reactive `impute_data()` result for the
#'     reactive `data` (after filters) and reactive `removed` (removed ids)
#' @noRd
new_imputations <- function() {
  recipes <- shiny::reactiveVal(list())
  list(
    recipes = shiny::reactive(recipes()),
    set = function(new) {
      current <- shiny::isolate(recipes())
      for (r in new) current[[r$variable]] <- r
      recipes(current)
    },
    remove = function(variable) {
      current <- shiny::isolate(recipes())
      current[[variable]] <- NULL
      recipes(current)
    },
    clear = function() recipes(list()),
    result = function(data, removed) {
      shiny::reactive({
        shiny::req(data())
        impute_data(data(), removed(), recipes())
      })
    }
  )
}
