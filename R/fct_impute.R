# Imputation: filling in the values of removed rows.
#
# Rows removed on the Picker tab can be brought back with new values for
# chosen variables. Each variable has one "recipe" (see new_recipe()): which
# method to use and its settings. Recipes, not values, are stored, so the
# imputed values are recomputed whenever removals or filters change.
#
# - Donors: the kept rows (after filters, minus removed rows). Methods only
#   learn from these.
# - Targets: the removed rows. Each recipe replaces its variable's value in
#   every target row; the target's other columns keep their original values
#   (grouping, predictor and ordering columns are read from them).
#
# Every method is an entry in impute_methods(). Its function takes
# (donors, targets, var, recipe) and returns a data frame with one row per
# target: `imputed` (the value), `note` (how it was made) and `fallback`
# (TRUE when the method could not be used and a simpler one was).
#
# To add a method, add an entry to impute_methods().

#' All imputation methods, in menu order
#'
#' @return A list of entries with `id`, `label`, `description`, `needs`
#'   (settings the method requires: any of "groups", "predictors", "order";
#'   `"groups_optional"` and `"seed"` for optional ones) and `fun`.
#' @noRd
impute_methods <- function() {
  method <- function(id, label, description, fun, needs = character(0)) {
    list(id = id, label = label, description = description, fun = fun, needs = needs)
  }
  list(
    method("mean", "Mean", "The mean of the kept values",
           impute_overall(mean, "Mean")),
    method("median", "Median", "The median of the kept values",
           impute_overall(stats::median, "Median")),
    method("group_mean", "Grouped mean", "The mean of the kept values in the same group",
           impute_grouped(mean, "mean"), needs = "groups"),
    method("group_median", "Grouped median", "The median of the kept values in the same group",
           impute_grouped(stats::median, "median"), needs = "groups"),
    method("regression", "Linear regression", "Predicted from other columns by a linear model",
           impute_regression, needs = "predictors"),
    method("interpolate", "Linear interpolation",
           "A straight line between the nearest kept values before and after, in the order of a column",
           impute_ordered("interpolate"), needs = "order"),
    method("locf", "Last value carried forward",
           "The nearest kept value before, in the order of a column",
           impute_ordered("locf"), needs = "order"),
    method("nocb", "Next value carried back",
           "The nearest kept value after, in the order of a column",
           impute_ordered("nocb"), needs = "order"),
    method("hot_deck", "Random draw (hot deck)",
           "The value of a randomly chosen kept row, optionally from the same group",
           impute_hot_deck, needs = c("groups_optional", "seed"))
  )
}

#' Look up an imputation method by id
#' @noRd
get_impute_method <- function(id) {
  for (m in impute_methods()) if (identical(m$id, id)) return(m)
  stop("Unknown imputation method: '", id, "'.", call. = FALSE)
}

#' Method ids, named by label, for a dropdown
#' @noRd
impute_method_choices <- function() {
  methods <- impute_methods()
  stats::setNames(vapply(methods, `[[`, character(1), "id"),
                  vapply(methods, `[[`, character(1), "label"))
}

#' One variable's imputation recipe
#'
#' @param variable Column to impute.
#' @param method A method id from `impute_methods()`.
#' @param groups Grouping columns (grouped methods; optional for hot deck).
#' @param predictors Numeric predictor columns (regression).
#' @param order Column giving the order (interpolation, carried values).
#' @param seed Random seed (hot deck), so results can be repeated.
#' @return An object of class `cherry_recipe`. Errors if a setting the
#'   method needs is missing.
#' @noRd
new_recipe <- function(variable, method, groups = NULL, predictors = NULL,
                       order = NULL, seed = NULL) {
  m <- get_impute_method(method)
  groups <- setdiff(groups, variable)
  predictors <- setdiff(predictors, variable)
  if ("groups" %in% m$needs && length(groups) == 0) {
    stop(m$label, " needs at least one grouping column.", call. = FALSE)
  }
  if ("predictors" %in% m$needs && length(predictors) == 0) {
    stop(m$label, " needs at least one predictor column (other than ", variable, ").",
         call. = FALSE)
  }
  if ("order" %in% m$needs && (length(order) != 1 || !nzchar(order) || order == variable)) {
    stop(m$label, " needs a column to order by (other than ", variable, ").", call. = FALSE)
  }
  structure(
    list(
      variable = variable, method = method,
      groups = if ("groups" %in% m$needs || "groups_optional" %in% m$needs) groups,
      predictors = if ("predictors" %in% m$needs) predictors,
      order = if ("order" %in% m$needs) order,
      seed = if ("seed" %in% m$needs) as.integer(if (is.null(seed) || is.na(seed)) 1 else seed)
    ),
    class = "cherry_recipe"
  )
}

#' Short description of a recipe, e.g. "Grouped mean by region"
#' @noRd
describe_recipe <- function(recipe) {
  label <- get_impute_method(recipe$method)$label
  details <- c(
    if (length(recipe$groups)) paste(if (recipe$method == "hot_deck") "within" else "by",
                                     toString(recipe$groups)),
    if (length(recipe$predictors)) paste("on", toString(recipe$predictors)),
    if (length(recipe$order)) paste("by", recipe$order),
    if (!is.null(recipe$seed)) sprintf("(seed %d)", recipe$seed)
  )
  paste(c(label, details), collapse = " ")
}

# ---- methods ----

#' Result rows for `n` targets
#' @noRd
imputed_values <- function(imputed, note, fallback = FALSE) {
  n <- length(imputed)
  data.frame(
    imputed = as.numeric(imputed),
    note = rep_len(note, n),
    fallback = rep_len(fallback, n),
    stringsAsFactors = FALSE
  )
}

#' Kept values of a variable, missing values dropped
#' @noRd
kept_values <- function(donors, var) {
  v <- donors[[var]]
  as.numeric(v[!is.na(v)])
}

#' Mean of the kept values, for fallbacks (NA when there are none)
#' @noRd
overall_mean <- function(donors, var) {
  v <- kept_values(donors, var)
  if (length(v) == 0) NA_real_ else mean(v)
}

#' Mean or median of all kept values
#' @noRd
impute_overall <- function(stat, label) {
  function(donors, targets, var, recipe) {
    v <- kept_values(donors, var)
    if (length(v) == 0) {
      return(imputed_values(rep(NA_real_, nrow(targets)), "No kept values to use", TRUE))
    }
    imputed_values(rep(stat(v), nrow(targets)), sprintf("%s of %d kept rows", label, length(v)))
  }
}

#' Grouping key of each row: its values in the grouping columns
#' @noRd
group_key <- function(df, groups) {
  parts <- lapply(df[groups], function(x) ifelse(is.na(x), "(missing)", as.character(x)))
  do.call(paste, c(parts, sep = "\r"))
}

#' Readable group of each row, e.g. "region = North, sex = F"
#' @noRd
group_label <- function(df, groups) {
  parts <- lapply(groups, function(g) {
    x <- df[[g]]
    paste(g, "=", ifelse(is.na(x), "(missing)", as.character(x)))
  })
  do.call(paste, c(parts, sep = ", "))
}

#' Mean or median within groups, falling back to the overall mean
#' @noRd
impute_grouped <- function(stat, stat_name) {
  function(donors, targets, var, recipe) {
    keep <- !is.na(donors[[var]])
    by_group <- split(as.numeric(donors[[var]][keep]), group_key(donors[keep, , drop = FALSE], recipe$groups))
    keys <- group_key(targets, recipe$groups)
    labels <- group_label(targets, recipe$groups)
    overall <- overall_mean(donors, var)

    out <- lapply(seq_len(nrow(targets)), function(i) {
      v <- by_group[[keys[i]]]
      if (length(v) > 0) {
        imputed_values(stat(v), sprintf("Grouped %s (%s): %d kept rows", stat_name, labels[i], length(v)))
      } else {
        imputed_values(overall, sprintf("No kept rows with %s: overall mean used", labels[i]), TRUE)
      }
    })
    do.call(rbind, c(list(imputed_values(numeric(0), character(0))), out))
  }
}

#' Linear regression on numeric predictors, falling back to the mean
#' @noRd
impute_regression <- function(donors, targets, var, recipe) {
  preds <- recipe$predictors
  overall <- overall_mean(donors, var)
  n <- nrow(targets)
  fallback <- function(note) imputed_values(rep(overall, n), note, TRUE)

  if (!all(vapply(c(var, preds), function(p) is.numeric(donors[[p]]), logical(1)))) {
    return(fallback("Regression needs numeric predictors: mean used"))
  }
  cols <- c(var, preds)
  train <- donors[stats::complete.cases(donors[cols]), cols, drop = FALSE]
  if (nrow(train) <= length(preds) + 1) {
    return(fallback("Too few kept rows for regression: mean used"))
  }
  formula <- stats::reformulate(paste0("`", preds, "`"), response = as.name(var))
  fit <- stats::lm(formula, data = train)

  usable <- stats::complete.cases(targets[preds])
  predicted <- rep(NA_real_, n)
  if (any(usable)) {
    predicted[usable] <- stats::predict(fit, newdata = targets[usable, preds, drop = FALSE])
  }
  ok <- usable & !is.na(predicted)
  result <- imputed_values(
    ifelse(ok, predicted, overall),
    ifelse(ok, sprintf("Linear regression on %s (%d kept rows)", toString(preds), nrow(train)),
           "A predictor is missing for this row: mean used"),
    !ok
  )
  result
}

#' Methods that follow the order of a column
#'
#' @param kind `"interpolate"`, `"locf"` (last value carried forward) or
#'   `"nocb"` (next value carried back).
#' @noRd
impute_ordered <- function(kind) {
  function(donors, targets, var, recipe) {
    o <- recipe$order
    keep <- !is.na(donors[[var]]) & !is.na(donors[[o]])
    d <- donors[keep, , drop = FALSE]
    d <- d[order(as.numeric(d[[o]])), , drop = FALSE]
    pos <- as.numeric(d[[o]])
    val <- as.numeric(d[[var]])
    ids <- d[[ROW_ID]]
    overall <- overall_mean(donors, var)
    n_kept <- length(pos)

    out <- lapply(as.numeric(targets[[o]]), function(t) {
      if (is.na(t)) return(imputed_values(overall, paste("No", o, "value for this row: mean used"), TRUE))
      if (n_kept == 0) return(imputed_values(NA_real_, "No kept values to use", TRUE))
      before <- findInterval(t, pos)                         # last kept at or before t
      after <- findInterval(t, pos, left.open = TRUE) + 1    # first kept at or after t
      has_before <- before >= 1
      has_after <- after <= n_kept
      from <- function(i, what) {
        imputed_values(val[i], sprintf("%s row %s", what, ids[i]))
      }
      nearest <- function(i, where) {
        imputed_values(val[i], sprintf("No kept value %s: nearest (row %s) used", where, ids[i]), TRUE)
      }

      switch(kind,
        locf = if (has_before) from(before, "Carried forward from") else nearest(after, "before"),
        nocb = if (has_after) from(after, "Carried back from") else nearest(before, "after"),
        interpolate = {
          if (!has_before) {
            nearest(after, "before")
          } else if (!has_after) {
            nearest(before, "after")
          } else if (pos[before] == t) {
            same <- pos == t
            imputed_values(mean(val[same]), sprintf("Kept value at the same %s (row %s)", o, ids[before]))
          } else {
            share <- (t - pos[before]) / (pos[after] - pos[before])
            imputed_values(val[before] + share * (val[after] - val[before]),
                           sprintf("Between rows %s and %s", ids[before], ids[after]))
          }
        }
      )
    })
    do.call(rbind, c(list(imputed_values(numeric(0), character(0))), out))
  }
}

#' Random draw from the kept values, optionally within groups
#' @noRd
impute_hot_deck <- function(donors, targets, var, recipe) {
  keep <- !is.na(donors[[var]])
  d <- donors[keep, , drop = FALSE]
  if (nrow(d) == 0) {
    return(imputed_values(rep(NA_real_, nrow(targets)), "No kept values to use", TRUE))
  }
  grouped <- length(recipe$groups) > 0
  donor_keys <- if (grouped) group_key(d, recipe$groups)
  keys <- if (grouped) group_key(targets, recipe$groups)
  labels <- if (grouped) group_label(targets, recipe$groups)

  out <- withr::with_seed(recipe$seed, lapply(seq_len(nrow(targets)), function(i) {
    pool <- if (grouped) which(donor_keys == keys[i]) else seq_len(nrow(d))
    fell_back <- length(pool) == 0
    if (fell_back) pool <- seq_len(nrow(d))
    pick <- pool[sample.int(length(pool), 1)]
    note <- if (fell_back) {
      sprintf("No kept rows with %s: copied from row %s of all kept rows", labels[i], d[[ROW_ID]][pick])
    } else if (grouped) {
      sprintf("Copied from row %s (%s)", d[[ROW_ID]][pick], labels[i])
    } else {
      sprintf("Copied from row %s", d[[ROW_ID]][pick])
    }
    imputed_values(d[[var]][pick], note, fell_back)
  }))
  do.call(rbind, c(list(imputed_values(numeric(0), character(0))), out))
}

# ---- applying recipes ----

#' Impute the removed rows of a dataset
#'
#' @param data Data after filters, before removals (with `ROW_ID`).
#' @param removed_ids Ids of the removed rows.
#' @param recipes List of `new_recipe()`s, at most one per variable.
#' @return A list:
#'   - `data`: kept rows plus, when any recipe applies, the removed rows with
#'     their imputed values, in row order. Without recipes, the kept rows.
#'   - `details`: one row per imputed value: `row_id`, `variable`,
#'     `original`, `imputed`, `note`, `fallback`.
#'   - `recipes`: the recipes used.
#' @noRd
impute_data <- function(data, removed_ids, recipes) {
  removed <- data[[ROW_ID]] %in% removed_ids
  donors <- data[!removed, , drop = FALSE]
  targets <- data[removed, , drop = FALSE]
  recipes <- Filter(function(r) r$variable %in% names(data), recipes)

  details <- empty_details()
  if (length(recipes) == 0 || nrow(targets) == 0) {
    return(list(data = donors, details = details, recipes = recipes))
  }

  filled <- targets
  details <- do.call(rbind, c(list(details), lapply(recipes, function(r) {
    m <- get_impute_method(r$method)
    res <- m$fun(donors, targets, r$variable, r)
    filled[[r$variable]] <<- res$imputed
    data.frame(
      row_id = targets[[ROW_ID]],
      variable = r$variable,
      original = as.numeric(targets[[r$variable]]),
      imputed = res$imputed,
      note = res$note,
      fallback = res$fallback,
      stringsAsFactors = FALSE
    )
  })))

  combined <- rbind(donors, filled)
  combined <- combined[order(combined[[ROW_ID]]), , drop = FALSE]
  rownames(combined) <- NULL
  rownames(details) <- NULL
  list(data = combined, details = details, recipes = recipes)
}

#' @noRd
empty_details <- function() {
  data.frame(row_id = integer(0), variable = character(0), original = numeric(0),
             imputed = numeric(0), note = character(0), fallback = logical(0),
             stringsAsFactors = FALSE)
}

#' How well each recipe recovered the original values
#'
#' The removed values are known, so each imputation can be checked against
#' them.
#'
#' @param result The result of `impute_data()`.
#' @return A data frame with one row per recipe: `variable`, `method`
#'   (description), `imputed` (number of values), `mae` (mean absolute
#'   error), `bias` (mean of imputed minus original: positive when the
#'   imputation runs high) and `fallbacks` (values where the method fell back
#'   to a simpler one). Errors are `NA` when nothing could be compared.
#' @noRd
imputation_accuracy <- function(result) {
  rows <- lapply(result$recipes, function(r) {
    d <- result$details[result$details$variable == r$variable, , drop = FALSE]
    both <- !is.na(d$original) & !is.na(d$imputed)
    err <- d$imputed[both] - d$original[both]
    data.frame(
      variable = r$variable,
      method = describe_recipe(r),
      imputed = nrow(d),
      mae = if (length(err)) mean(abs(err)) else NA_real_,
      bias = if (length(err)) mean(err) else NA_real_,
      fallbacks = sum(d$fallback),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    out <- data.frame(variable = character(0), method = character(0), imputed = integer(0),
                      mae = numeric(0), bias = numeric(0), fallbacks = integer(0))
  }
  rownames(out) <- NULL
  out
}

#' Data with a TRUE/FALSE column per imputed variable marking imputed values
#'
#' The flag for `x` is called `x_imputed` (made unique if that name is
#' taken).
#' @noRd
add_imputed_flags <- function(result) {
  data <- result$data
  for (r in result$recipes) {
    v <- r$variable
    name <- utils::tail(make.unique(c(names(data), paste0(v, "_imputed")), sep = "_"), 1)
    ids <- result$details$row_id[result$details$variable == v]
    flag <- data[[ROW_ID]] %in% ids
    position <- match(v, names(data))
    data <- cbind(data[seq_len(position)], stats::setNames(data.frame(flag), name),
                  data[-seq_len(position)])
  }
  data
}
