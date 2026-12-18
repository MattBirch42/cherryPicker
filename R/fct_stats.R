# Descriptive statistics for the Statistics tab.
#
# Every statistic is an entry in stat_registry(): an id, a label, a
# description (shown as hover text) and a function. Each function takes one
# numeric column, missing values included, and returns a single number, or
# NA when it cannot be computed (for example kurtosis of three values).
#
# To add a statistic, add an entry to stat_registry(). It then appears in the
# tab's list, in the table and in exports, in registry order.

#' All statistics, in display order
#' @return A list of entries with `id`, `label`, `description`,
#'   `default` (ticked at start) and `fun`.
#' @noRd
stat_registry <- function() {
  stat <- function(id, label, description, fun, default = FALSE) {
    list(id = id, label = label, description = description, fun = fun, default = default)
  }
  list(
    stat("data_points", "Data points",
         "Rows, including missing values", length, default = TRUE),
    stat("n", "n",
         "Rows with a value; the other statistics use these",
         function(x) sum(!is.na(x)), default = TRUE),
    stat("missing", "Missing",
         "Rows without a value", function(x) sum(is.na(x)), default = TRUE),

    stat("mean", "Mean", "Arithmetic mean",
         with_values(mean), default = TRUE),
    stat("median", "Median", "Middle value",
         with_values(stats::median), default = TRUE),

    stat("min", "Min", "Smallest value", with_values(min), default = TRUE),
    stat("q1", "Q1", "First quartile (25th percentile, R's default type 7)",
         with_values(function(v) unname(stats::quantile(v, 0.25)))),
    stat("q3", "Q3", "Third quartile (75th percentile, R's default type 7)",
         with_values(function(v) unname(stats::quantile(v, 0.75)))),
    stat("max", "Max", "Largest value", with_values(max), default = TRUE),
    stat("iqr", "IQR", "Interquartile range, Q3 - Q1", with_values(stats::IQR)),
    stat("sd", "Standard deviation", "Sample standard deviation (n - 1)",
         with_values(stats::sd, min_n = 2), default = TRUE),
    stat("variance", "Variance", "Sample variance (n - 1)",
         with_values(stats::var, min_n = 2)),

    stat("skewness", "Skewness",
         "Moment skewness: 0 for symmetric data, positive when the right tail is longer",
         with_values(skewness, min_n = 3)),
    stat("kurtosis", "Kurtosis (excess)",
         "Moment kurtosis minus 3: 0 for a normal distribution, positive for heavy tails",
         with_values(excess_kurtosis, min_n = 4)),

    stat("outliers_iqr", "Outliers: IQR rule",
         "Values below Q1 - 1.5 x IQR or above Q3 + 1.5 x IQR (Tukey's boxplot rule)",
         with_values(count_iqr_outliers)),
    stat("outliers_mad", "Outliers: robust z",
         "Values with |0.6745 x (x - median) / MAD| > 3.5 (Iglewicz-Hoaglin)",
         with_values(count_mad_outliers)),
    stat("outliers_z", "Outliers: z-score",
         "Values more than 3 standard deviations from the mean",
         with_values(count_z_outliers, min_n = 2))
  )
}

#' Wrap a function of the non-missing values
#'
#' @param f Function of a numeric vector without missing values.
#' @param min_n Fewest values `f` needs; with fewer, the result is `NA`.
#' @noRd
with_values <- function(f, min_n = 1) {
  function(x) {
    v <- as.numeric(x[!is.na(x)])
    if (length(v) < min_n) return(NA_real_)
    out <- f(v)
    if (length(out) != 1 || !is.finite(out)) NA_real_ else as.numeric(out)
  }
}

#' Central moments of order 2, 3 and 4
#' @noRd
central_moment <- function(v, k) {
  mean((v - mean(v))^k)
}

#' Moment skewness, g1
#' @noRd
skewness <- function(v) {
  m2 <- central_moment(v, 2)
  if (m2 == 0) return(NA_real_)
  central_moment(v, 3) / m2^1.5
}

#' Moment excess kurtosis, g2
#' @noRd
excess_kurtosis <- function(v) {
  m2 <- central_moment(v, 2)
  if (m2 == 0) return(NA_real_)
  central_moment(v, 4) / m2^2 - 3
}

# The outlier counts use the same cut-offs as the outlier tests of
# fct_outliers.R, so the Statistics tab and the Outliers tab agree.

#' Number of values outside two cut-offs; NA when there are none
#' @noRd
count_outside <- function(v, cutoffs) {
  if (is.null(cutoffs)) return(NA_real_)
  sum(v < cutoffs[1] | v > cutoffs[2])
}

#' @noRd
count_iqr_outliers <- function(v) count_outside(v, iqr_cutoffs(v, 1.5))

#' @noRd
count_mad_outliers <- function(v) count_outside(v, mad_cutoffs(v, 3.5))

#' @noRd
count_z_outliers <- function(v) count_outside(v, z_cutoffs(v, 3))

#' Columns statistics can be computed for
#'
#' Plain numeric columns; dates and text are left out.
#' @noRd
numeric_columns <- function(df) {
  cols <- plot_columns(df)
  cols[vapply(df[cols], function(col) is.numeric(col) && !is.object(col), logical(1))]
}

#' Compute statistics for some columns
#'
#' @param df A data frame.
#' @param vars Column names.
#' @param stats Statistic ids from `stat_registry()`.
#' @return A data frame with one row per variable and statistic (statistics
#'   in registry order): `variable`, `statistic` (id), `label` and `value`.
#' @noRd
compute_stats <- function(df, vars, stats) {
  registry <- Filter(function(s) s$id %in% stats, stat_registry())
  if (length(vars) == 0 || length(registry) == 0) {
    return(data.frame(variable = character(0), statistic = character(0),
                      label = character(0), value = numeric(0)))
  }
  rows <- lapply(vars, function(var) {
    data.frame(
      variable = var,
      statistic = vapply(registry, `[[`, character(1), "id"),
      label = vapply(registry, `[[`, character(1), "label"),
      value = vapply(registry, function(s) s$fun(df[[var]]), numeric(1)),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Statistics before and after removals, side by side
#'
#' @param full Data after filters, before removals.
#' @param after Data after filters and removals.
#' @param removals_made Whether any rows have been removed. When `FALSE`, the
#'   after-removal columns are left empty (`NA`).
#' @param imputed Optional data with imputed values: the `data` of an
#'   `impute_data()` result.
#' @param imputed_vars Variables that have been imputed. The imputation
#'   columns are empty (`NA`) for the others.
#' @return A data frame with `variable`, `statistic` (label), `full_data`,
#'   `after_removals`, `change` and `pct_change`, then `with_imputation`,
#'   `imputed_change` and `imputed_pct_change` (changes from the full data).
#' @noRd
stats_table <- function(full, after, vars, stats, removals_made = TRUE,
                        imputed = NULL, imputed_vars = character(0)) {
  before <- compute_stats(full, vars, stats)
  after_values <- if (removals_made) compute_stats(after, vars, stats)$value else NA_real_
  imputed_values <- rep(NA_real_, nrow(before))
  if (!is.null(imputed) && length(intersect(vars, imputed_vars)) > 0) {
    with_imputation <- compute_stats(imputed, vars, stats)$value
    use <- before$variable %in% imputed_vars
    imputed_values[use] <- with_imputation[use]
  }
  pct <- function(change) {
    ifelse(is.na(before$value) | before$value == 0, NA_real_, 100 * change / abs(before$value))
  }
  change <- after_values - before$value
  imputed_change <- imputed_values - before$value
  data.frame(
    variable = before$variable,
    statistic = before$label,
    full_data = before$value,
    after_removals = after_values,
    change = change,
    pct_change = pct(change),
    with_imputation = imputed_values,
    imputed_change = imputed_change,
    imputed_pct_change = pct(imputed_change),
    stringsAsFactors = FALSE
  )
}

#' Format a stats table for display
#'
#' Numbers are rounded to 4 significant digits with thousands separators;
#' missing values show as blanks. The imputation columns are shown only when
#' something has been imputed.
#' @noRd
format_stats_table <- function(table) {
  num <- function(x, suffix = "") {
    out <- vapply(x, function(v) {
      if (is.na(v)) return("")
      paste0(format(signif(v, 4), big.mark = ",", scientific = FALSE,
                    trim = TRUE, drop0trailing = TRUE), suffix)
    }, character(1))
    unname(out)
  }
  shown <- data.frame(
    Variable = table$variable,
    Statistic = table$statistic,
    `Full data` = num(table$full_data),
    `After removals` = num(table$after_removals),
    Change = num(table$change),
    `% change` = num(table$pct_change, "%"),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  if (any(!is.na(table$with_imputation))) {
    shown$`With imputation` <- num(table$with_imputation)
    shown$`Imputed change` <- num(table$imputed_change)
    shown$`Imputed % change` <- num(table$imputed_pct_change, "%")
  }
  shown
}
