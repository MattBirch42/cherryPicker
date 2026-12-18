#' Outlier rules, shared through the shell
#'
#' Holds the rules of the Outliers tab (see `new_rule()`) and how they
#' combine. It lives in the shell, beside removals and imputations, so that
#' sessions can save and load it.
#'
#' @return A list:
#'   - `rules()`: reactive list of rules, in the order added
#'   - `combine()`: reactive, `"any"` or `"all"`
#'   - `add(rule)`, `replace(i, rule)`, `remove(i)`, `clear()`
#'   - `set_combine(how)`
#'   - `reset(rules = list(), combine = "any")`: replace everything, e.g.
#'     for a new dataset or a loaded session
#' @noRd
new_outlier_rules <- function() {
  rules <- shiny::reactiveVal(list())
  combine <- shiny::reactiveVal("any")
  current <- function() shiny::isolate(rules())
  valid_index <- function(i) length(i) == 1 && !is.na(i) && i >= 1 && i <= length(current())

  list(
    rules = shiny::reactive(rules()),
    combine = shiny::reactive(combine()),
    add = function(rule) rules(c(current(), list(rule))),
    replace = function(i, rule) {
      if (!valid_index(i)) return(invisible(FALSE))
      new <- current()
      new[[i]] <- rule
      if (!identical(new, current())) rules(new)
      invisible(TRUE)
    },
    remove = function(i) {
      if (!valid_index(i)) return(invisible(FALSE))
      rules(current()[-i])
      invisible(TRUE)
    },
    clear = function() rules(list()),
    set_combine = function(how) combine(match.arg(how, c("any", "all"))),
    reset = function(new = list(), how = "any") {
      rules(unname(new))
      combine(match.arg(how, c("any", "all")))
    }
  )
}
