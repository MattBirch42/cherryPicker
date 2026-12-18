# Outlier tests, for the Outliers tab of cherry_picker_stats().
#
# Users flag points with rules instead of clicking them. A rule (see
# new_rule()) applies one test to one variable (or two, for the tests that
# look at x and y together) with the user's thresholds. Points flagged by
# any rule (or by every rule, if chosen) are highlighted, and can be
# removed like selected points; the tests then run again on the remaining
# data, so removal can be repeated in rounds.
#
# Every test is an entry in outlier_tests(): its parameters, and a function
# taking (values, rule) and returning one TRUE/FALSE per row (TRUE =
# flagged; missing values are never flagged). Tests may also describe
# guides to draw on the plot (cut-off lines, a regression band, an
# ellipse); see rule_guides().
#
# To add a test, add an entry to outlier_tests().

# ---- cut-offs shared with the Statistics tab ----

#' Tukey's fences: Q1 - k * IQR and Q3 + k * IQR
#' @return Two cut-offs, or `NULL` without values.
#' @noRd
iqr_cutoffs <- function(v, k) {
  v <- v[!is.na(v)]
  if (length(v) == 0) return(NULL)
  q <- unname(stats::quantile(v, c(0.25, 0.75)))
  c(q[1] - k * (q[2] - q[1]), q[2] + k * (q[2] - q[1]))
}

#' Robust z cut-offs: |0.6745 * (x - median) / MAD| > z (Iglewicz-Hoaglin)
#' @return Two cut-offs, or `NULL` when the MAD is 0 or there are no values.
#' @noRd
mad_cutoffs <- function(v, z) {
  v <- v[!is.na(v)]
  if (length(v) == 0) return(NULL)
  med <- stats::median(v)
  mad <- stats::median(abs(v - med))
  if (mad == 0) return(NULL)
  med + c(-1, 1) * z * mad / 0.6745
}

#' z-score cut-offs: mean +/- z standard deviations
#' @return Two cut-offs, or `NULL` with fewer than two values or no spread.
#' @noRd
z_cutoffs <- function(v, z) {
  v <- v[!is.na(v)]
  if (length(v) < 2) return(NULL)
  s <- stats::sd(v)
  if (s == 0) return(NULL)
  mean(v) + c(-1, 1) * z * s
}

#' Percentile cut-offs
#' @noRd
percentile_cutoffs <- function(v, lower, upper) {
  v <- v[!is.na(v)]
  if (length(v) == 0) return(NULL)
  unname(stats::quantile(v, c(lower, upper) / 100))
}

#' Flag values outside two cut-offs, on one or both sides
#'
#' @param side `"both"`, `"high"` (only above) or `"low"` (only below).
#' @noRd
outside_cutoffs <- function(v, cutoffs, side = "both") {
  if (is.null(cutoffs)) return(rep(FALSE, length(v)))
  low <- !is.na(v) & v < cutoffs[1]
  high <- !is.na(v) & v > cutoffs[2]
  switch(side, both = low | high, high = high, low = low)
}

# ---- the tests ----

#' A test parameter
#'
#' @param default A number, or a function of the variable's values (for
#'   defaults that depend on the data, such as fixed bounds).
#' @noRd
test_param <- function(id, label, default, min = NA, max = NA, step = NA) {
  list(id = id, label = label, default = default, min = min, max = max, step = step)
}

#' All outlier tests, in menu order
#'
#' @return A list of entries with `id`, `label`, `description`, `n_vars`
#'   (1, or 2 for tests of x and y together), `params`, `sided` (whether
#'   the user chooses high, low or both sides), `needs_order` and `fun`.
#' @noRd
outlier_tests <- function() {
  test <- function(id, label, description, fun, params = list(), n_vars = 1,
                   sided = TRUE, needs_order = FALSE) {
    list(id = id, label = label, description = description, fun = fun, params = params,
         n_vars = n_vars, sided = sided, needs_order = needs_order)
  }
  list(
    test("iqr", "IQR fences (Tukey)",
         "Values below Q1 - k x IQR or above Q3 + k x IQR. The boxplot rule; works on skewed data.",
         function(v, rule) outside_cutoffs(v[[1]], iqr_cutoffs(v[[1]], rule$params$k), rule$side),
         params = list(test_param("k", "k (IQR multiplier)", 1.5, min = 0, step = 0.1))),
    test("mad", "Robust z-score (median/MAD)",
         "Values with |0.6745 x (x - median) / MAD| above the threshold. Not distorted by the outliers themselves.",
         function(v, rule) outside_cutoffs(v[[1]], mad_cutoffs(v[[1]], rule$params$z), rule$side),
         params = list(test_param("z", "Threshold", 3.5, min = 0, step = 0.1))),
    test("zscore", "z-score",
         "Values more than z standard deviations from the mean. Outliers inflate the spread, so they can hide themselves.",
         function(v, rule) outside_cutoffs(v[[1]], z_cutoffs(v[[1]], rule$params$z), rule$side),
         params = list(test_param("z", "z", 3, min = 0, step = 0.1))),
    test("percentile", "Percentile trim",
         "Values below the lower or above the upper percentile.",
         function(v, rule) {
           outside_cutoffs(v[[1]], percentile_cutoffs(v[[1]], rule$params$lower, rule$params$upper),
                           rule$side)
         },
         params = list(test_param("lower", "Lower percentile", 1, min = 0, max = 100, step = 0.5),
                       test_param("upper", "Upper percentile", 99, min = 0, max = 100, step = 0.5))),
    test("bounds", "Fixed bounds",
         "Values below the minimum or above the maximum you set, e.g. a known valid range.",
         function(v, rule) outside_cutoffs(v[[1]], c(rule$params$min, rule$params$max)),
         params = list(
           test_param("min", "Minimum", function(x) min(x, na.rm = TRUE)),
           test_param("max", "Maximum", function(x) max(x, na.rm = TRUE))
         ),
         sided = FALSE),
    test("esd", "Generalised ESD (Rosner)",
         "A statistical test for up to a set number of outliers. Assumes roughly normal data apart from the outliers.",
         function(v, rule) esd_flags(v[[1]], rule$params$alpha, rule$params$max_outliers, rule$side),
         params = list(test_param("alpha", "Significance level", 0.05, min = 0.0001, max = 0.5, step = 0.01),
                       test_param("max_outliers", "Most outliers to test for", 10, min = 1, step = 1))),
    test("hampel", "Hampel filter",
         "For series: values far from the median of their neighbours, in the order of a column.",
         function(v, rule) hampel_flags(v[[1]], v$order, rule$params$window, rule$params$t, rule$side),
         params = list(test_param("window", "Neighbours on each side", 5, min = 1, step = 1),
                       test_param("t", "Threshold (robust SDs)", 3, min = 0, step = 0.1)),
         needs_order = TRUE),
    test("residuals", "Regression residuals",
         "Points far from the line of y on x: standardised residuals beyond the threshold.",
         function(v, rule) residual_flags(v[[1]], v[[2]], rule$params$z, rule$side),
         params = list(test_param("z", "Threshold", 3, min = 0, step = 0.1)), n_vars = 2),
    test("mahalanobis", "Mahalanobis distance",
         "Points far from the centre of the x-y cloud, allowing for how x and y move together.",
         function(v, rule) mahalanobis_flags(v[[1]], v[[2]], rule$params$p),
         params = list(test_param("p", "Probability cut-off", 0.999, min = 0.5, max = 0.99999, step = 0.001)),
         n_vars = 2, sided = FALSE)
  )
}

#' Look up an outlier test by id
#' @noRd
get_outlier_test <- function(id) {
  for (t in outlier_tests()) if (identical(t$id, id)) return(t)
  stop("Unknown outlier test: '", id, "'.", call. = FALSE)
}

#' Test ids for a dropdown, grouped by how many variables they use
#' @noRd
outlier_test_choices <- function() {
  tests <- outlier_tests()
  pick <- function(n) {
    chosen <- Filter(function(t) t$n_vars == n, tests)
    stats::setNames(as.list(vapply(chosen, `[[`, character(1), "id")),
                    vapply(chosen, `[[`, character(1), "label"))
  }
  list(`One variable` = pick(1), `Two variables (x and y)` = pick(2))
}

#' Generalised ESD test (Rosner 1983)
#'
#' Tests for up to `max_outliers` outliers: repeatedly takes the value
#' furthest from the mean, and flags the most extreme values up to the last
#' one whose test statistic exceeds its critical value.
#' @noRd
esd_flags <- function(x, alpha, max_outliers, side = "both") {
  flags <- rep(FALSE, length(x))
  ok <- which(!is.na(x))
  rest <- as.numeric(x[ok])
  rest_at <- ok
  n <- length(rest)
  r <- min(as.integer(max_outliers), n - 2)
  if (r < 1) return(flags)
  removed <- integer(0)
  exceeds <- logical(0)
  for (i in seq_len(r)) {
    s <- stats::sd(rest)
    if (!is.finite(s) || s == 0) break
    deviation <- switch(side, both = abs(rest - mean(rest)), high = rest - mean(rest),
                        low = mean(rest) - rest)
    j <- which.max(deviation)
    statistic <- deviation[j] / s
    p <- if (side == "both") 1 - alpha / (2 * (n - i + 1)) else 1 - alpha / (n - i + 1)
    t <- stats::qt(p, n - i - 1)
    critical <- (n - i) * t / sqrt((n - i - 1 + t^2) * (n - i + 1))
    exceeds[i] <- statistic > critical
    removed[i] <- rest_at[j]
    rest <- rest[-j]
    rest_at <- rest_at[-j]
  }
  k <- if (any(exceeds)) max(which(exceeds)) else 0
  flags[removed[seq_len(k)]] <- TRUE
  flags
}

#' Hampel filter: values far from their neighbours' median
#'
#' Rows are put in the order of `order_by`. Each value is compared with the
#' median of the `window` values on each side; it is flagged when it is more
#' than `t` robust standard deviations (1.4826 x the neighbours' MAD) away.
#' @noRd
hampel_flags <- function(x, order_by, window, t, side = "both") {
  flags <- rep(FALSE, length(x))
  ok <- which(!is.na(x) & !is.na(order_by))
  if (length(ok) < 3) return(flags)
  at <- ok[order(as.numeric(order_by[ok]))]
  v <- as.numeric(x[at])
  width <- min(2 * as.integer(window) + 1, length(v))
  if (width %% 2 == 0) width <- width - 1
  centre <- stats::runmed(v, width, endrule = "median")
  spread <- 1.4826 * stats::runmed(abs(v - centre), width, endrule = "median")
  d <- v - centre
  flagged <- spread > 0 & switch(side, both = abs(d) > t * spread, high = d > t * spread,
                                 low = -d > t * spread)
  flags[at[flagged]] <- TRUE
  flags
}

#' Fit of y on x for the residual test, or NULL with too few points
#' @noRd
residual_fit <- function(x, y) {
  ok <- !is.na(x) & !is.na(y)
  if (sum(ok) < 3 || stats::var(x[ok]) == 0) return(NULL)
  list(fit = stats::lm(y[ok] ~ x[ok]), ok = ok)
}

#' Regression residuals: standardised residuals of y on x beyond z
#'
#' `side = "high"` flags points above the line, `"low"` points below.
#' @noRd
residual_flags <- function(x, y, z, side = "both") {
  flags <- rep(FALSE, length(x))
  f <- residual_fit(as.numeric(x), as.numeric(y))
  if (is.null(f)) return(flags)
  r <- suppressWarnings(stats::rstandard(f$fit))
  r[!is.finite(r)] <- 0
  flags[f$ok] <- switch(side, both = abs(r) > z, high = r > z, low = r < -z)
  flags
}

#' Centre, covariance and cut-off for the Mahalanobis test, or NULL
#' @noRd
mahalanobis_fit <- function(x, y, p) {
  ok <- !is.na(x) & !is.na(y)
  if (sum(ok) < 3) return(NULL)
  m <- cbind(as.numeric(x[ok]), as.numeric(y[ok]))
  S <- stats::cov(m)
  if (!is.finite(det(S)) || det(S) <= 1e-12 * prod(diag(S))) return(NULL)
  list(ok = ok, m = m, centre = colMeans(m), S = S, cutoff = stats::qchisq(p, df = 2))
}

#' Mahalanobis distance: points outside the probability-p ellipse
#' @noRd
mahalanobis_flags <- function(x, y, p) {
  flags <- rep(FALSE, length(x))
  f <- mahalanobis_fit(x, y, p)
  if (is.null(f)) return(flags)
  flags[f$ok] <- stats::mahalanobis(f$m, f$centre, f$S) > f$cutoff
  flags
}

# ---- rules ----

#' One outlier rule
#'
#' @param test A test id from `outlier_tests()`.
#' @param variables One column, or two (x then y) for two-variable tests.
#'   For regression residuals, y is regressed on x.
#' @param params Named list of the test's parameters; missing ones get
#'   their defaults (data-dependent defaults need `data`).
#' @param side `"both"`, `"high"` or `"low"`, for sided tests.
#' @param order Column giving the order, for tests that need one.
#' @param data Optional data, for data-dependent defaults.
#' @return An object of class `cherry_rule`.
#' @noRd
new_rule <- function(test, variables, params = list(), side = "both", order = NULL, data = NULL) {
  t <- get_outlier_test(test)
  variables <- as.character(variables)
  if (length(variables) != t$n_vars || any(!nzchar(variables))) {
    stop(t$label, " needs ", if (t$n_vars == 1) "one variable." else "two variables (x and y).",
         call. = FALSE)
  }
  if (t$n_vars == 2 && variables[1] == variables[2]) {
    stop(t$label, " needs two different variables.", call. = FALSE)
  }
  if (t$needs_order && (length(order) != 1 || !nzchar(order))) {
    stop(t$label, " needs a column to order by.", call. = FALSE)
  }
  values <- lapply(t$params, function(p) {
    given <- params[[p$id]]
    if (!is.null(given) && length(given) == 1 && !is.na(given)) return(as.numeric(given))
    if (is.function(p$default)) {
      if (is.null(data)) stop(t$label, " needs a value for ", p$label, ".", call. = FALSE)
      return(p$default(data[[variables[1]]]))
    }
    p$default
  })
  names(values) <- vapply(t$params, `[[`, character(1), "id")
  if (test == "percentile" && values$lower >= values$upper) {
    stop("The lower percentile must be below the upper one.", call. = FALSE)
  }
  if (test == "bounds" && values$min > values$max) {
    stop("The minimum must not be above the maximum.", call. = FALSE)
  }
  structure(
    list(test = test, variables = variables, params = values,
         side = if (t$sided) match.arg(side, c("both", "high", "low")) else "both",
         order = if (t$needs_order) order),
    class = "cherry_rule"
  )
}

#' Short description of a rule, e.g. "x: IQR fences (Tukey), k = 1.5"
#' @noRd
describe_rule <- function(rule) {
  t <- get_outlier_test(rule$test)
  vars <- if (t$n_vars == 2) {
    if (rule$test == "residuals") paste(rule$variables[2], "on", rule$variables[1])
    else paste(rule$variables, collapse = " & ")
  } else {
    rule$variables
  }
  params <- vapply(t$params, function(p) {
    paste(gsub("_", " ", p$id), "=", format(signif(rule$params[[p$id]], 6), big.mark = ",", trim = TRUE))
  }, character(1))
  side <- if (t$sided && rule$side != "both") {
    switch(rule$side, high = if (rule$test == "residuals") "above only" else "high only",
           low = if (rule$test == "residuals") "below only" else "low only")
  }
  order <- if (!is.null(rule$order)) paste("ordered by", rule$order)
  paste0(vars, ": ", paste(c(t$label, params, side, order), collapse = ", "))
}

#' Check rules only use numeric columns of the data
#'
#' Errors, saying which rule and column, e.g. for a loaded session.
#' @noRd
check_rule_columns <- function(rules, data) {
  for (r in rules) {
    missing <- setdiff(c(r$variables, r$order), names(data))
    if (length(missing)) {
      stop("An outlier rule uses ", missing[1], ", which is not in the data.", call. = FALSE)
    }
    wrong <- r$variables[!vapply(data[r$variables], is_plain_numeric, logical(1))]
    if (length(wrong)) {
      stop("Outlier rules need numeric columns; ", wrong[1], " is not.", call. = FALSE)
    }
  }
  invisible(rules)
}

#' Rows a rule flags
#' @return One TRUE/FALSE per row of `data`; all FALSE when a column is
#'   missing or not numeric.
#' @noRd
rule_flags <- function(data, rule) {
  t <- get_outlier_test(rule$test)
  cols <- c(rule$variables, rule$order)
  if (!all(cols %in% names(data)) ||
      !all(vapply(data[rule$variables], is_plain_numeric, logical(1)))) {
    return(rep(FALSE, nrow(data)))
  }
  values <- lapply(data[rule$variables], as.numeric)
  if (!is.null(rule$order)) values$order <- data[[rule$order]]
  flags <- t$fun(values, rule)
  flags & !is.na(flags)
}

#' Rows flagged by a set of rules
#'
#' @param data Data to test (with `ROW_ID`).
#' @param rules List of `new_rule()`s.
#' @param combine `"any"`: flagged by at least one rule; `"all"`: by every
#'   rule.
#' @return A list: `ids` (flagged row ids), `counts` (rows flagged by each
#'   rule on its own) and `by` (for each flagged row, the numbers of the
#'   rules that flag it, e.g. "1, 3").
#' @noRd
flag_rules <- function(data, rules, combine = c("any", "all")) {
  combine <- match.arg(combine)
  if (length(rules) == 0 || nrow(data) == 0) {
    return(list(ids = NULL, counts = integer(length(rules)), by = character(0)))
  }
  flags <- vapply(rules, function(r) rule_flags(data, r), logical(nrow(data)))
  flags <- matrix(flags, nrow = nrow(data))
  flagged <- if (combine == "any") rowSums(flags) > 0 else rowSums(flags) == ncol(flags)
  by <- apply(flags[flagged, , drop = FALSE], 1, function(row) paste(which(row), collapse = ", "))
  list(ids = data[[ROW_ID]][flagged], counts = colSums(flags), by = as.character(by))
}

# ---- guides to draw on the plot ----

#' What a rule draws on the plot
#'
#' @return A list of guides, each one of:
#'   - `list(kind = "cutoffs", variable, values)`: lines at these values
#'   - `list(kind = "line", x, y, intercept, slope, band)`: the regression
#'     line of `y` on `x`, with lines `band` above and below
#'   - `list(kind = "ellipse", x, y, px, py)`: an outline through the points
#'     (`px`, `py`)
#'   Tests without fixed cut-offs (ESD, Hampel) draw nothing.
#' @noRd
rule_guides <- function(data, rule) {
  if (!all(c(rule$variables, rule$order) %in% names(data))) return(list())
  v <- lapply(data[rule$variables], as.numeric)
  p <- rule$params
  cutoffs <- switch(rule$test,
    iqr = iqr_cutoffs(v[[1]], p$k),
    mad = mad_cutoffs(v[[1]], p$z),
    zscore = z_cutoffs(v[[1]], p$z),
    percentile = percentile_cutoffs(v[[1]], p$lower, p$upper),
    bounds = c(p$min, p$max),
    NULL
  )
  if (!is.null(cutoffs)) {
    keep <- switch(rule$side, both = 1:2, high = 2, low = 1)
    return(list(list(kind = "cutoffs", variable = rule$variables, values = cutoffs[keep])))
  }
  if (rule$test == "residuals") {
    f <- residual_fit(v[[1]], v[[2]])
    if (is.null(f)) return(list())
    co <- unname(stats::coef(f$fit))
    return(list(list(kind = "line", x = rule$variables[1], y = rule$variables[2],
                     intercept = co[1], slope = co[2], band = p$z * stats::sigma(f$fit),
                     side = rule$side)))
  }
  if (rule$test == "mahalanobis") {
    f <- mahalanobis_fit(v[[1]], v[[2]], p$p)
    if (is.null(f)) return(list())
    e <- eigen(f$S, symmetric = TRUE)
    angle <- seq(0, 2 * pi, length.out = 73)
    circle <- rbind(cos(angle), sin(angle))
    pts <- e$vectors %*% diag(sqrt(pmax(e$values, 0) * f$cutoff)) %*% circle
    return(list(list(kind = "ellipse", x = rule$variables[1], y = rule$variables[2],
                     px = f$centre[1] + pts[1, ], py = f$centre[2] + pts[2, ])))
  }
  list()
}
