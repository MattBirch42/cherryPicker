# cherryPicker <img src="man/figures/logo.png" align="right" height="139" alt="cherryPicker logo" />

cherryPicker is an R package of interactive Shiny apps for exploring tabular data.
It has two apps:

- **Cherry Picker** (`cherry_picker()`): pick out individual points on a scatter plot by hand, and export or remove those rows.
- **Cherry Picker Stats** (`cherry_picker_stats()`): flag points with outlier tests and thresholds instead, and remove them in rounds.

Both open with an Import tab (upload, filters, preview and sessions) and share the Imputation and Statistics tabs and exports. With data from R, they open straight on the first tool's tab.

---

## Features

- **Scatter plot with marginal histograms**: choose any two columns; points are drawn with WebGL, so larger datasets stay responsive.
- **Point selection**: drag a box (or lasso) to select points; click a point to select it, or click a selected point (a red cross) to deselect it. Click a histogram bar to select every point in it (click again to deselect). Switch to "Remove from selection" to make box and lasso deselect. Your zoom is kept while you select. A counter shows how much of the data is selected.
- **Selected rows table**: the full rows of the current selection appear under the plot as you pick them.
- **Compare**: view the plot without the selected points.
- **Remove and restore**: hide the selected points from the session (plot, table, counter and exports), remove more as you go, undo the last removal, view what was removed, and bring it all back with "Restore Original Data".
- **Export to R**: add the selected rows, with an optional comment and a record of what was on screen, returned to R when you close the app. Each export becomes a new element of a list (local use only).
- **Export to CSV**: save the selected rows to a folder you choose (or download them, when the app is hosted).
- **Imputation tab**: fill in the removed rows' values for chosen variables, one method per variable (mean, median, grouped mean or median, most common value, linear regression, interpolation, carried values, random draw). Text, factor and date columns can be imputed too, by the methods that copy values. Changes can be undone. See how close each method comes to the removed values, view kept (grey) and imputed (blue) points with a hover box, and export the imputed data with flags marking imputed values.
- **Statistics tab**: pick numeric columns and statistics (counts, mean, median, quartiles, spread, skewness, kurtosis, and outlier counts by three rules). A table shows each statistic for the full data (after filters), after the rows you removed on the Picker tab, and with imputed values, with the changes. Export the table to R, with an optional comment, or to CSV.
- **Outlier rules** (Cherry Picker Stats): flag points with IQR fences, robust or plain z-scores, percentile trims, fixed bounds, the generalised ESD test, a Hampel filter, or, for x and y together, regression residuals and Mahalanobis distance. Flagged points become red crosses on a view-only plot that draws each rule's cut-offs. Combine rules by any or all; edit thresholds and watch the flags move; remove flagged points and the rules run again on what's left. The removed rows record which round and which rules removed them.
- **Sessions**: save your filters, removed rows, imputations and outlier rules to a file, and load them later to carry on where you left off.
- **Import tab**: upload `.csv` or `.parquet` files (Parquet needs the `arrow` package), or pass a data frame, tibble or tsibble from R; data from R can be replaced by an upload, with a check before any removals, imputations or rules are lost. A preview and a column summary show what was loaded.
- **Filtering**: optional filters for every column (date and date-time ranges, numeric sliders, value lists, and a text search for columns with many values), set on the Import tab with a live row count. Other tabs show when filters are on.
- **Date detection**: text columns holding dates or date-times (including Excel serial dates) are converted when every value reads as one, and a notification says which. Turn it off with `detect_dates = FALSE`.

---

## Installation

You can install the development version directly from GitHub:

```r
# install.packages("devtools")
devtools::install_github("mattbirch42/cherryPicker")
```

## Usage

```r
library(cherryPicker)

# explore a dataset you already have
cherry_picker(mtcars)

# or flag outliers with tests instead of picking by hand
cherry_picker_stats(mtcars)

# or start in upload mode, as used for hosted deployments
run_app()                              # Cherry Picker (deploy/cherry_picker/app.R)
run_app(c("outliers", "impute", "stats"))  # Cherry Picker Stats (deploy/cherry_picker_stats/app.R)
```

"Export to R" keeps what you export while the app runs. When you close the app's browser tab, the app stops and returns everything exported in that run. Nothing is written to your workspace. If you didn't assign the result, or stopped the app with Esc, `cherry_picker_exports()` returns the last run's exports.

```r
out <- cherry_picker(mtcars)   # export some selections, then close the tab
out                            # how many of each kind

picks <- out$selections
picks[[1]]$data         # the selected rows, all columns
picks[[1]]$comment      # the comment typed when exporting (NA if none)
picks[[1]]$row_ids      # the rows' numbers in the original data
picks[[1]]$exported_at  # when it was exported
picks[[1]]$context      # dataset name, plotted variables, active filters, rows removed
                        # (from Cherry Picker Stats, also outlier_rules and rules_combined)
sapply(picks, `[[`, "comment")   # comments of all exports

out$stats[[1]]$table    # Statistics tab: variable, statistic, full_data, after_removals, change, pct_change
out$imputed[[1]]$data   # Imputation tab: kept and imputed rows, with <variable>_imputed flags
out$imputed[[1]]$imputations  # each variable's method
out$imputed[[1]]$accuracy     # mean absolute error and bias against the removed values

cherry_picker_exports()  # the same, for the last run
```

---

## Package structure

The code is split in layers, so new apps can reuse everything except their own plot and controls:

| Files | Layer |
|---|---|
| `R/fct_*.R`, `R/plot_*.R` | Plain functions with no Shiny: reading files, preparing data, filtering, selections, plots |
| `R/mod_*.R` | Shiny modules, one per piece of the screen |
| `R/state_*.R` | Shared state: the selection (within a tool), removed rows, imputations and outlier rules (across tabs) |
| `R/tool_*.R` | Tools, one tab each (Picker, Outliers, Imputation, Statistics). Each defines its own sidebar, main panel and server |
| `R/app_shell.R` | The frame the tools run in: tabs, removals, footer |
| `R/import_tab.R` | The Import tab: data upload, filters, preview, column summary, sessions |
| `R/app_config.R` | Shared settings such as the large-data threshold |
| `R/run_app.R` | Exported launchers |

To add a new app, see the notes at the top of `R/tool_registry.R`.

## Development

`devtools::test()` runs the tests. The browser tests in `tests/testthat/test-browser.R` drive the app in headless Chrome with real mouse events; they need the `shinytest2` package and Chrome, and are skipped without them.
