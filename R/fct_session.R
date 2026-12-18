# Saving and loading a session: the work done on a dataset, so it can be
# picked up again later.
#
# A session file is JSON (plain text, safe to read even when uploaded by
# someone else) holding:
#   - which data it belongs to: dataset name, number of rows, columns
#   - the filters applied
#   - the removed rows, batch by batch (so Undo still works)
#   - the imputation recipes
#   - the outlier rules and how they combine (cherry_picker_stats());
#     optional, so files saved before rules existed still load
#
# The Picker's selection is not saved. Row ids are row numbers in the data
# as loaded, so a session only fits the same data: loading checks the rows
# and columns match.

SESSION_FORMAT <- 1
SESSION_FILE_NAME <- "cherry_picker_session.json"

#' Everything a session file holds
#'
#' @param data The data as loaded (with `ROW_ID`).
#' @param name Dataset name.
#' @param filters Applied filters, keyed by column (see `active_filters()`).
#' @param batches Removed row ids, a list of batches.
#' @param recipes Imputation recipes.
#' @param rules Outlier rules (see `new_rule()`).
#' @param combine How the rules combine, `"any"` or `"all"`.
#' @noRd
session_state <- function(data, name, filters = list(), batches = list(), recipes = list(),
                          rules = list(), combine = "any") {
  list(
    cherry_picker_session = SESSION_FORMAT,
    saved_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    dataset = list(name = if (is.null(name)) NA_character_ else name,
                   rows = nrow(data), columns = user_columns(data)),
    filters = lapply(filters, encode_filter),
    removed = lapply(batches, as.integer),
    imputations = unname(lapply(recipes, function(r) Filter(Negate(is.null), unclass(r)))),
    outliers = list(combine = combine,
                    rules = unname(lapply(rules, function(r) Filter(Negate(is.null), unclass(r)))))
  )
}

#' A session as JSON text
#' @noRd
session_to_json <- function(state) {
  as.character(jsonlite::toJSON(state, auto_unbox = TRUE, pretty = TRUE, digits = NA))
}

#' Read a session file
#'
#' @return The session, with filters, removals, recipes and rules turned back
#'   into their R forms: `dataset`, `filters`, `batches`, `recipes`,
#'   `rules`, `combine`. Errors with a
#'   readable message for files that are not cherryPicker sessions.
#' @noRd
read_session <- function(path) {
  state <- tryCatch(
    jsonlite::fromJSON(path, simplifyVector = FALSE),
    error = function(e) stop("This file is not a cherryPicker session (it is not valid JSON).", call. = FALSE)
  )
  if (!is.list(state) || !identical(as.numeric(state$cherry_picker_session), SESSION_FORMAT)) {
    stop("This file is not a cherryPicker session.", call. = FALSE)
  }
  as_text <- function(x) as.character(unlist(x))
  dataset <- state$dataset
  list(
    dataset = list(name = if (length(as_text(dataset$name))) as_text(dataset$name)[1] else NA_character_,
                   rows = as.integer(unlist(dataset$rows)),
                   columns = as_text(dataset$columns)),
    filters = lapply(state$filters, decode_filter),
    batches = lapply(state$removed, function(b) as.integer(unlist(b))),
    recipes = lapply(state$imputations, function(r) {
      new_recipe(
        variable = as_text(r$variable), method = as_text(r$method),
        groups = as_text(r$groups), predictors = as_text(r$predictors),
        order = if (length(r$order)) as_text(r$order), seed = as.integer(unlist(r$seed))
      )
    }),
    rules = lapply(state$outliers$rules, function(r) {
      new_rule(
        test = as_text(r$test), variables = as_text(r$variables),
        params = lapply(r$params, function(v) as.numeric(unlist(v))),
        side = if (length(r$side)) as_text(r$side) else "both",
        order = if (length(r$order)) as_text(r$order)
      )
    }),
    combine = if (identical(as_text(state$outliers$combine), "all")) "all" else "any"
  )
}

#' Check a session fits the current data
#'
#' Errors, saying why, when the data has different rows or columns from the
#' data the session was saved with.
#' @noRd
check_session <- function(session, data) {
  saved <- session$dataset
  name <- if (length(saved$name) && !is.na(saved$name)) paste0("'", saved$name, "'") else "another dataset"
  if (!identical(saved$rows, nrow(data))) {
    stop(sprintf("This session was saved for %s with %d rows; the current data has %d.",
                 name, saved$rows, nrow(data)), call. = FALSE)
  }
  if (!identical(saved$columns, user_columns(data))) {
    stop(sprintf("This session was saved for %s, whose columns differ from the current data's.", name),
         call. = FALSE)
  }
  check_recipe_types(session$recipes, data)
  check_rule_columns(session$rules, data)
  invisible(session)
}

#' A filter value in a form JSON can hold
#' @noRd
encode_filter <- function(value) {
  if (inherits(value, "cherry_text_search")) return(list(type = "search", text = value$text))
  if (inherits(value, "Date")) return(list(type = "date", value = format(value)))
  if (inherits(value, "POSIXct")) {
    tz <- attr(value, "tzone")
    return(list(type = "datetime", value = as.numeric(value), tz = if (is.null(tz)) "" else tz[1]))
  }
  if (is.numeric(value)) return(list(type = "range", value = as.numeric(value)))
  list(type = "values", value = I(as.character(value)))
}

#' A filter value back from its JSON form
#' @noRd
decode_filter <- function(f) {
  value <- unlist(f$value)
  switch(
    as.character(f$type),
    search = text_search(as.character(f$text)),
    date = as.Date(as.character(value)),
    datetime = as.POSIXct(as.numeric(value), origin = "1970-01-01", tz = as.character(f$tz)),
    range = as.numeric(value),
    values = as.character(value),
    stop("Unknown filter type in session: '", f$type, "'.", call. = FALSE)
  )
}

#' One-line summary of a loaded session
#' @noRd
describe_session <- function(session) {
  removed <- length(unlist(session$batches))
  plural <- function(n, word) sprintf("%d %s%s", n, word, if (n == 1) "" else "s")
  rules <- if (length(session$rules)) paste0(", ", plural(length(session$rules), "outlier rule"))
  sprintf("Loaded session: %s, %s removed, %s%s.",
          plural(length(session$filters), "filter"), rows_label(removed),
          plural(length(session$recipes), "imputation"), if (is.null(rules)) "" else rules)
}
