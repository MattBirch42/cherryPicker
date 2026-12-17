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
# (TRUE when the method could not be used and a simpler one was). Methods
# work on all targets at once, so large removals stay fast.
#
# Methods marked `numeric_only` need a numeric variable; the others (most
# common value, random draw, carried values) also work for text, factor,
# logical and date columns. impute_data() turns imputed values back into
# the column's type.
#
# To add a method, add an entry to impute_methods().

#' All imputation methods, in menu order
#'
#' @return A list of entries with `id`, `label`, `description`, `needs`
#'   (settings the method requires: any of "groups", "predictors", "order";
#'   `"groups_optional"` and `"seed"` for optional ones), `numeric_only` and
#'   `fun`.
#' @noRd
impute_methods <- function() {
  method <- function(id, label, description, fun, needs = character(0), numeric_only = TRUE) {
    list(id = id, label = label, description = description, fun = fun, needs = needs,
         numeric_only = numeric_only)
  }
  list(
    method("mean", "Mean", "The mean of the kept values",
           impute_grouped(mean, "Mean")),
    method("median", "Median", "The median of the kept values",
           impute_grouped(stats::median, "Median")),
    method("group_mean", "Grouped mean", "The mean of the kept values in the same group",
           impute_grouped(mean, "Mean"), needs = "groups"),
    method("group_median", "Grouped median", "The median of the kept values in the same group",
           impute_grouped(stats::median, "Median"), needs = "groups"),
    method("mode", "Most common value",
           "The most common kept value, optionally within groups. Works for text columns too.",
           impute_grouped(most_common, "Most common value", numeric = FALSE),
           needs = "groups_optional", numeric_only = FALSE),
    method("regression", "Linear regression", "Predicted from other columns by a linear model",
           impute_regression, needs = "predictors"),
    method("interpolate", "Linear interpolation",
           "A straight line between the nearest kept values before and after, in the order of a column",
           impute_ordered("interpolate"), needs = "order"),
    method("locf", "Last value carried forward",
           "The nearest kept value before, in the order of a column. Works for text columns too.",
           impute_ordered("locf"), needs = "order", numeric_only = FALSE),
    method("nocb", "Next value carried back",
           "The nearest kept value after, in the order of a column. Works for text columns too.",
           impute_ordered("nocb"), needs = "order", numeric_only = FALSE),
    method("hot_deck", "Random draw (hot deck)",
           "The value of a randomly chosen kept row, optionally from the same group. Works for text columns too.",
           impute_hot_deck, needs = c("groups_optional", "seed"), numeric_only = FALSE)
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

#' Whether a column holds plain numbers (not dates, factors and the like)
#' @noRd
is_plain_numeric <- function(x) is.numeric(x) && !is.object(x)

#' Columns that can be imputed: every plain column
#' @noRd
imputable_columns <- function(df) plot_columns(df)

#' One variable's imputation recipe
#'
#' @param variable Column to impute.
#' @param method A method id from `impute_methods()`.
#' @param groups Grouping columns (grouped methods; optional for others).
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
      groups = if (any(c("groups", "groups_optional") %in% m$needs) && length(groups)) groups,
      predictors = if ("predictors" %in% m$needs) predictors,
      order = if ("order" %in% m$needs) order,
      seed = if ("seed" %in% m$needs) as.integer(if (is.null(seed) || is.na(seed)) 1 else seed)
    ),
    class = "cherry_recipe"
  )
}

#' Check recipes against the data's column types
#'
#' Errors when a numeric-only method is used for a non-numeric column.
#' @noRd
check_recipe_types <- function(recipes, data) {
  for (r in recipes) {
    m <- get_impute_method(r$method)
    if (m$numeric_only && !is_plain_numeric(data[[r$variable]])) {
      stop(m$label, " needs a numeric column; ", r$variable, " is not. ",
           "Use most common value, a random draw or a carried value instead.", call. = FALSE)
    }
  }
  invisible(recipes)
}

#' Short description of a recipe, e.g. "Grouped mean by region"
#' @noRd
describe_recipe <- function(recipe) {
  label <- get_impute_method(recipe$method)$label
  details <- c(
    if (length(recipe$groups)) paste(if (recipe$method %in% c("hot_deck", "mode")) "within" else "by",
                                     toString(recipe$groups)),
    if (length(recipe$predictors)) paste("on", toString(recipe$predictors)),
    if (length(recipe$order)) paste("by", recipe$order),
    if (!is.null(recipe$seed)) sprintf("(seed %d)", recipe$seed)
  )
  paste(c(label, details), collapse = " ")
}

#' Warnings about recipes that may not do what the user expects
#'
#' A regression whose predictor is itself imputed uses that predictor's
#' original (removed) values, not its imputed ones.
#'
#' @return A character vector of messages, one per problem.
#' @noRd
recipe_warnings <- function(recipes) {
  imputed <- names(recipes)
  unlist(lapply(recipes, function(r) {
    both <- intersect(r$predictors, imputed)
    if (length(both) == 0) return(NULL)
    sprintf("The regression for %s uses the original values of %s, which %s also imputed.",
            r$variable, toString(both), if (length(both) == 1) "is" else "are")
  }), use.names = FALSE)
}

# ---- methods ----

#' Result rows for the targets
#' @noRd
imputed_values <- function(imputed, note, fallback = FALSE) {
  n <- length(imputed)
  data.frame(
    imputed = I(imputed),
    note = rep_len(as.character(note), n),
    fallback = rep_len(as.logical(fallback), n),
    stringsAsFactors = FALSE
  )
}

#' Most common value; ties go to the first in sorted order
#' @noRd
most_common <- function(v) {
  counts <- table(as.character(v))
  names(counts)[which.max(counts)]
}

#' Grouping key of each row: its values in the grouping columns
#'
#' Without grouping columns every row is in one group.
#' @noRd
group_key <- function(df, groups) {
  if (length(groups) == 0) return(rep("", nrow(df)))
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

#' A statistic of the kept values, within groups when the recipe has them
#'
#' Groups without kept values fall back to the statistic of all kept
#' values. Used for mean, median and most common value, grouped or not.
#'
#' @param stat Function of a vector of kept values returning one value.
#' @param label Name of the statistic for notes ("Mean").
#' @param numeric Whether the variable is used as numbers.
#' @noRd
impute_grouped <- function(stat, label, numeric = TRUE) {
  function(donors, targets, var, recipe) {
    n <- nrow(targets)
    values <- donors[[var]]
    keep <- !is.na(values)
    values <- if (numeric) as.numeric(values[keep]) else values[keep]
    if (length(values) == 0) {
      return(imputed_values(rep(NA, n), "No kept values to use", TRUE))
    }
    overall <- stat(values)
    groups <- recipe$groups
    if (length(groups) == 0) {
      return(imputed_values(rep(overall, n), sprintf("%s of %d kept rows", label, length(values))))
    }

    donor_keys <- group_key(donors[keep, , drop = FALSE], groups)
    by_group <- split(values, donor_keys)
    group_stat <- if (numeric) {
      vapply(by_group, function(v) as.numeric(stat(v)), numeric(1))
    } else {
      vapply(by_group, function(v) as.character(stat(v)), character(1))
    }
    group_n <- lengths(by_group)

    keys <- group_key(targets, groups)
    labels <- group_label(targets, groups)
    found <- match(keys, names(by_group))
    ok <- !is.na(found)
    imputed <- rep(overall, n)
    if (any(ok)) imputed[ok] <- unname(group_stat[found[ok]])
    fallback_label <- if (numeric) "overall mean" else "overall most common value"
    if (numeric && !identical(label, "Mean")) {
      fallback_label <- paste("overall", tolower(label))
    }
    note <- ifelse(
      ok,
      sprintf("%s (%s): %d kept rows", label, labels, group_n[found]),
      sprintf("No kept rows with %s: %s used", labels, fallback_label)
    )
    imputed_values(imputed, note, !ok)
  }
}

#' Linear regression on numeric predictors, falling back to the mean
#' @noRd
impute_regression <- function(donors, targets, var, recipe) {
  preds <- recipe$predictors
  kept <- as.numeric(donors[[var]][!is.na(donors[[var]])])
  overall <- if (length(kept)) mean(kept) else NA_real_
  n <- nrow(targets)
  fallback <- function(note) imputed_values(rep(overall, n), note, TRUE)

  if (!all(vapply(c(var, preds), function(p) is_plain_numeric(donors[[p]]), logical(1)))) {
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
  imputed_values(
    ifelse(ok, predicted, overall),
    ifelse(ok, sprintf("Linear regression on %s (%d kept rows)", toString(preds), nrow(train)),
           "A predictor is missing for this row: mean used"),
    !ok
  )
}

#' Methods that follow the order of a column
#'
#' @param kind `"interpolate"`, `"locf"` (last value carried forward) or
#'   `"nocb"` (next value carried back).
#' @noRd
impute_ordered <- function(kind) {
  function(donors, targets, var, recipe) {
    o <- recipe$order
    n <- nrow(targets)
    keep <- !is.na(donors[[var]]) & !is.na(donors[[o]])
    d <- donors[keep, , drop = FALSE]
    d <- d[order(as.numeric(d[[o]])), , drop = FALSE]
    pos <- as.numeric(d[[o]])
    val <- d[[var]]
    ids <- d[[ROW_ID]]
    n_kept <- length(pos)
    if (n_kept == 0) return(imputed_values(rep(NA, n), "No kept values to use", TRUE))

    t <- as.numeric(targets[[o]])
    no_t <- is.na(t)
    t_safe <- ifelse(no_t, pos[1], t)
    before <- findInterval(t_safe, pos)                         # last kept at or before t
    after <- findInterval(t_safe, pos, left.open = TRUE) + 1    # first kept at or after t
    has_before <- before >= 1
    has_after <- after <= n_kept
    before_i <- pmax(before, 1)
    after_i <- pmin(after, n_kept)

    imputed <- rep(val[1], n)
    note <- character(n)
    fallback <- logical(n)
    nearest_note <- function(i, where) sprintf("No kept value %s: nearest (row %s) used", where, ids[i])

    if (kind == "locf") {
      imputed <- val[ifelse(has_before, before_i, after_i)]
      note <- ifelse(has_before, sprintf("Carried forward from row %s", ids[before_i]),
                     nearest_note(after_i, "before"))
      fallback <- !has_before
    } else if (kind == "nocb") {
      imputed <- val[ifelse(has_after, after_i, before_i)]
      note <- ifelse(has_after, sprintf("Carried back from row %s", ids[after_i]),
                     nearest_note(before_i, "after"))
      fallback <- !has_after
    } else {
      val <- as.numeric(val)
      exact <- has_before & pos[before_i] == t_safe
      # a kept value at the same position: the mean of those values
      same_mean <- if (any(exact)) {
        means <- tapply(val, pos, mean)
        means[as.character(pos[before_i])]
      } else {
        rep(NA_real_, n)
      }
      span <- pos[after_i] - pos[before_i]
      share <- ifelse(span > 0, (t_safe - pos[before_i]) / span, 0)
      line <- val[before_i] + share * (val[after_i] - val[before_i])
      imputed <- ifelse(!has_before, val[after_i],
                 ifelse(!has_after, val[before_i],
                 ifelse(exact, same_mean, line)))
      note <- ifelse(!has_before, nearest_note(after_i, "before"),
              ifelse(!has_after, nearest_note(before_i, "after"),
              ifelse(exact, sprintf("Kept value at the same %s (row %s)", o, ids[before_i]),
                     sprintf("Between rows %s and %s", ids[before_i], ids[after_i]))))
      fallback <- !has_before | !has_after
      imputed <- unname(imputed)
    }

    # targets without an order value: the mean, or for text the most common
    if (any(no_t)) {
      numeric <- is_plain_numeric(val)
      fill <- if (numeric) mean(as.numeric(val)) else most_common(val)
      imputed[no_t] <- if (is.factor(imputed)) as.character(fill) else fill
      note[no_t] <- sprintf("No %s value for this row: %s used", o,
                            if (numeric) "mean" else "most common value")
      fallback[no_t] <- TRUE
    }
    imputed_values(imputed, note, fallback)
  }
}

#' Random draw from the kept values, optionally within groups
#' @noRd
impute_hot_deck <- function(donors, targets, var, recipe) {
  n <- nrow(targets)
  keep <- !is.na(donors[[var]])
  d <- donors[keep, , drop = FALSE]
  if (nrow(d) == 0) return(imputed_values(rep(NA, n), "No kept values to use", TRUE))

  groups <- recipe$groups
  donor_keys <- group_key(d, groups)
  keys <- group_key(targets, groups)
  pools <- split(seq_len(nrow(d)), donor_keys)
  has_pool <- keys %in% names(pools)

  # draw for each group's targets at once
  pick <- integer(n)
  withr::with_seed(recipe$seed, {
    for (k in unique(keys)) {
      at <- which(keys == k)
      # by position: the key is "" without groups, which [[ ]] cannot look up
      found <- match(k, names(pools))
      pool <- if (!is.na(found)) pools[[found]] else seq_len(nrow(d))
      pick[at] <- pool[sample.int(length(pool), length(at), replace = TRUE)]
    }
  })

  from <- d[[ROW_ID]][pick]
  note <- if (length(groups) == 0) {
    sprintf("Copied from row %s", from)
  } else {
    labels <- group_label(targets, groups)
    ifelse(has_pool, sprintf("Copied from row %s (%s)", from, labels),
           sprintf("No kept rows with %s: copied from row %s of all kept rows", labels, from))
  }
  imputed_values(d[[var]][pick], note, length(groups) > 0 & !has_pool)
}

# ---- applying recipes ----

#' Values converted back to a column's type
#'
#' Methods may return numbers or text; the imputed column keeps the original
#' column's type (factor levels, dates, date-times, logical, text).
#' @noRd
restore_type <- function(values, template) {
  # drop the AsIs wrapper of imputed_values(), keeping any other class
  class(values) <- setdiff(oldClass(values), "AsIs")
  if (is.factor(values)) values <- as.character(values)
  if (is.factor(template)) return(factor(as.character(values), levels = levels(template)))
  if (inherits(template, "Date")) {
    if (inherits(values, "Date")) return(values)
    return(if (is.character(values)) as.Date(values) else structure(as.numeric(values), class = "Date"))
  }
  if (inherits(template, "POSIXct")) {
    tz <- attr(template, "tzone")
    tz <- if (is.null(tz)) "" else tz[1]
    if (inherits(values, "POSIXct")) return(as.POSIXct(values, tz = tz))
    if (is.character(values)) return(as.POSIXct(values, tz = tz))
    return(as.POSIXct(as.numeric(values), origin = "1970-01-01", tz = tz))
  }
  if (is.logical(template)) return(as.logical(values))
  if (is.character(template)) return(as.character(values))
  if (is.integer(template) && is.character(values)) return(as.integer(values))
  as.numeric(values)
}

#' Text of non-numeric values, for display
#'
#' Numbers get `NA` here: they are formatted only when shown (see
#' `detail_label()`), as formatting every value is slow for large removals.
#' @noRd
value_labels <- function(x) {
  if (is_plain_numeric(x)) return(rep(NA_character_, length(x)))
  out <- as.character(x)
  out[is.na(x)] <- "missing"
  out
}

#' Display text of imputed values, from `impute_data()` details
#'
#' @param number The numeric values (`original` or `imputed`).
#' @param label The text values (`original_label` or `imputed_label`).
#' @noRd
detail_label <- function(number, label) {
  ifelse(is.na(label), vapply(number, format_value, character(1), USE.NAMES = FALSE), label)
}

#' Impute the removed rows of a dataset
#'
#' @param data Data after filters, before removals (with `ROW_ID`).
#' @param removed_ids Ids of the removed rows.
#' @param recipes List of `new_recipe()`s, at most one per variable.
#' @return A list:
#'   - `data`: kept rows plus, when any recipe applies, the removed rows with
#'     their imputed values, in row order. Without recipes, the kept rows.
#'   - `details`: one row per imputed value: `row_id`, `variable`,
#'     `original` and `imputed` (numbers; `NA` for non-numeric columns),
#'     `original_label` and `imputed_label` (text for non-numeric columns;
#'     `NA` for numbers, see `detail_label()`), `note` and `fallback`.
#'   - `recipes`: the recipes used.
#' @noRd
impute_data <- function(data, removed_ids, recipes) {
  removed <- data[[ROW_ID]] %in% removed_ids
  donors <- data[!removed, , drop = FALSE]
  targets <- data[removed, , drop = FALSE]
  recipes <- Filter(function(r) {
    r$variable %in% names(data) &&
      (!get_impute_method(r$method)$numeric_only || is_plain_numeric(data[[r$variable]]))
  }, recipes)

  details <- empty_details()
  if (length(recipes) == 0 || nrow(targets) == 0) {
    return(list(data = donors, details = details, recipes = recipes))
  }

  filled <- targets
  details <- do.call(rbind, c(list(details), lapply(recipes, function(r) {
    v <- r$variable
    res <- get_impute_method(r$method)$fun(donors, targets, v, r)
    imputed <- restore_type(res$imputed, data[[v]])
    filled[[v]] <<- imputed
    numeric <- is_plain_numeric(data[[v]])
    data.frame(
      row_id = targets[[ROW_ID]],
      variable = v,
      original = if (numeric) as.numeric(targets[[v]]) else NA_real_,
      imputed = if (numeric) as.numeric(imputed) else NA_real_,
      original_label = value_labels(targets[[v]]),
      imputed_label = value_labels(imputed),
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
             imputed = numeric(0), original_label = character(0),
             imputed_label = character(0), note = character(0), fallback = logical(0),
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
#'   error) and `bias` (mean of imputed minus original: positive when the
#'   imputation runs high) for numeric columns, `matched` (share of values
#'   imputed exactly right) for other columns, and `fallbacks` (values where
#'   the method fell back to a simpler one). Measures are `NA` when they do
#'   not apply or nothing could be compared.
#' @noRd
imputation_accuracy <- function(result) {
  rows <- lapply(result$recipes, function(r) {
    d <- result$details[result$details$variable == r$variable, , drop = FALSE]
    numeric <- is_plain_numeric(result$data[[r$variable]])
    both <- !is.na(d$original) & !is.na(d$imputed)
    err <- d$imputed[both] - d$original[both]
    known <- d$original_label != "missing" & d$imputed_label != "missing"
    data.frame(
      variable = r$variable,
      method = describe_recipe(r),
      imputed = nrow(d),
      mae = if (numeric && length(err)) mean(abs(err)) else NA_real_,
      bias = if (numeric && length(err)) mean(err) else NA_real_,
      matched = if (!numeric && any(known)) {
        mean(d$original_label[known] == d$imputed_label[known])
      } else {
        NA_real_
      },
      fallbacks = sum(d$fallback),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    out <- data.frame(variable = character(0), method = character(0), imputed = integer(0),
                      mae = numeric(0), bias = numeric(0), matched = numeric(0),
                      fallbacks = integer(0))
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
