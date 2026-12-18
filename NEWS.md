# cherryPicker (development version)

## Breaking changes

* "Export to R" no longer writes `cherry_picker_output_list`,
  `cherry_picker_stats_list` or `cherry_picker_imputed_list` into your
  workspace (CRAN policy). In an interactive session, the apps now wait
  while open and, when you close the browser tab, return the run's exports
  invisibly: a list with `selections`, `imputed` and `stats`. Use
  `out <- cherry_picker(mtcars)` to keep them, or the new
  `cherry_picker_exports()` to get the last run's exports.
* Hosted deployments and scripts still get a Shiny app object.
* Uploading, filtering and sessions moved from the sidebar to a new Import
  tab, the first tab of every app. Filters sit on the page instead of in a
  dialog, so the large-data "filter first?" prompt is now a note.

## New features

* Import tab: opens first in upload mode; with data from R the app opens on
  the first tool's tab and Import notes where the data came from. An upload
  can replace data from R, and asks first when it would clear removed rows,
  imputations or outlier rules. Shows a preview and a column summary, and a
  "Continue" button.
* Other tabs say "Import data first" until data is loaded, and show when
  filters are on.

## Package

* Prepared for CRAN: deployment entry points moved to `deploy/`, logo to
  `man/figures/`, examples run only in interactive sessions, and the
  description covers both apps.
# cherryPicker 0.7.1

## Improvements

* Selected and flagged points are red crosses, not red dots, so they stand
  out without relying on colour (both apps).
* Outlier guides are clipped to the plotted data: a far-off cut-off, wide
  regression band or large ellipse no longer squashes the points into a
  corner.
* The generalised ESD test is much faster: testing for 5,000 outliers in
  100,000 rows takes about a tenth of a second.
* Removed rows record their round and the rules that flagged them, in "View
  removed rows" and in exports (`context$removal_rounds`).
* The rules panel reminds you that every test flags some ordinary points
  by chance.
* `deploy/cherry_picker_stats/app.R` hosts Cherry Picker Stats.
* Rules that cannot work on the data say why, in the rule list and in the
  form before adding: a zero IQR (more than half the values the same, so
  every other value is flagged), a zero MAD (nothing is flagged), z-scores
  that cannot reach the threshold in small data, and too few rows.
* Each test's description and caution (e.g. "percentile trim always flags
  about this share of rows") show when hovering over it in the test
  dropdown, and under the dropdown once chosen.
* Edited thresholds apply once typing pauses, not on every keystroke.
* Hampel filter defaults are now 7 neighbours each side and a threshold of
  3.5: the old 5 and 3 flagged about 7% of plain noise.

## Bug fixes

* Uploading a new file while points were selected (or flagged) could stop
  the app updating, because the plot briefly looked for the old file's
  columns. In Cherry Picker Stats this also left a rule stuck in editing.

# cherryPicker 0.7.0

## New app: `cherry_picker_stats()`

* A second app in the package: the Cherry Picker with outlier tests instead
  of hand-picking. Its Outliers tab replaces the Picker; the Imputation and
  Statistics tabs are the same.
* Add rules: a test, its variable(s) and thresholds. Flagged points turn red
  on a view-only plot (dragging zooms), which draws each rule's cut-offs,
  regression band or ellipse. "edit" on a rule applies changes as you make
  them, so the flags follow the thresholds.
* Tests: IQR fences, robust z-score (median/MAD), z-score, percentile trim,
  fixed bounds, generalised ESD (Rosner), Hampel filter, and for x and y
  together, regression residuals and Mahalanobis distance. One-variable
  tests can flag high values, low values or both.
* A row is flagged when it breaks any rule, or every rule if chosen. The
  flagged rows table says which rules flag each row.
* "Remove Flagged Points" removes them; the rules then run again on the rows
  left, in rounds. Undo and Restore work as on the Picker.
* Exports record the rules (`context$outlier_rules`, `context$rules_combined`);
  sessions save and load them. Older session files still load.
* Upload mode: `run_app(c("outliers", "impute", "stats"))`.

## Other

* The Statistics tab's outlier counts now share their cut-offs with the
  outlier tests, so both apps always agree. The counts are unchanged.

# cherryPicker 0.6.0

## New features

* Save and load sessions. "Save Session" downloads the filters, removed
  rows (batch by batch) and imputations as a JSON file; "Load Session"
  restores them, after checking the file was saved for the same data.
* Text, factor, true/false and date columns can now be imputed, by the new
  "Most common value" method (optionally within groups), a random draw, or
  a carried value. Their accuracy is shown as the share matched.
* "Undo last imputation change" on the Imputation tab.
* A warning when a regression uses a predictor that is itself imputed (it
  uses that predictor's original values).

## Improvements

* Imputation is much faster: methods work on all removed rows at once, so
  50,000 removed rows take well under a second for most methods.

## Other

* Maintainer email filled in.

# cherryPicker 0.5.0

## New features

* New Imputation tab, between Picker and Statistics. Rows removed on the
  Picker tab can be filled in with new values for chosen variables, one
  method per variable, learned from the kept rows only: mean, median,
  grouped mean or median, linear regression, linear interpolation, last
  value carried forward, next value carried back, or a random draw (hot
  deck, optionally within groups, with a seed).
* Imputations are stored as recipes, so imputed values follow later
  removals, restores and filters (a notification says when they change).
* The tab shows how close each imputation came to the removed values (mean
  absolute error and bias), any fallbacks to a simpler method, and a table
  of imputed values. "Clear all imputations" removes them.
* A plot shows kept points in grey and imputed points in blue, with each
  histogram bar split the same way. Hovering over a point shows its row
  number, original and imputed value in a box beside the plot.
* Imputed data can be exported to `cherry_picker_imputed_list` in R or to
  CSV, with a `<variable>_imputed` TRUE/FALSE column per imputed variable.
* The Statistics table gains "With imputation" columns, shown once
  something has been imputed.

# cherryPicker 0.4.0

## New features

* New Statistics tab. Choose numeric columns (a searchable dropdown) and
  statistics (one list with Select all / Clear all, and a definition on hover): data points,
  n, missing, mean, median, min, Q1, Q3, max, IQR, standard deviation,
  variance, skewness, excess kurtosis, and outlier counts by the IQR rule,
  robust z-score (median/MAD) and z-score. The table compares the full data
  (after filters) with the data after rows removed on the Picker tab.
* The statistics table can be exported to R, with an optional comment, as a
  new element of `cherry_picker_stats_list`, or saved as CSV
  (`cherry_picker_stats.csv` suggested).
* `run_app()` and `cherry_picker()` open both tabs. `run_app("picker")`
  still gives the picker alone. The `tool` argument is now `tools`.

* Clicking a bar of either histogram selects all the points in it again;
  clicking it once more deselects them.

## Internal

* Removed rows are shared state (`new_removals()`), held by the shell, so
  every tab sees the same removals.
* The export modules take an "export spec" describing what is exported, so
  rows and statistics tables share one implementation.
* Tool ids namespace each tool's inputs (`picker-...`, `stats-...`).

# cherryPicker 0.3.0

## New features

* Box select is the default way to select points; lasso is in the plot
  toolbar. Clicking a selected (red) point deselects it, and "Remove from
  selection" above the plot makes box and lasso deselect.
* "Undo Last Removal" brings back the most recent batch of removed rows, and
  "View removed rows" lists them.
* Each "Export to R" now records its `context`: the dataset's name, the
  plotted variables, the filters that were removing rows and how many rows
  had been removed.
* Date-time columns get a date-time range filter.
* Text columns with more than 500 distinct values get a "contains" search
  box instead of a list of every value.
* The filter dialog reopens with the filters currently applied.
* `run_app()` and `cherry_picker()` gain `detect_dates`, to keep date-like
  text as text.

## Bug fixes

* Date detection no longer changes data it is unsure about. A text column
  is only converted when every value reads as a date with a 4-digit year,
  so ids like `"20210315"` and day-first dates like `"25/12/2024"` are no
  longer turned into wrong dates or `NA`. Date-time text is recognised, and
  a notification says which columns were converted.
* Selecting points no longer resets the plot's zoom: selections update the
  red points in place instead of redrawing the plot, which is also faster
  on large data. When the plot is redrawn (filters, removed rows), the zoom
  is reapplied; double-click the plot to reset it.
* Emptying a list of values in the filter dialog now keeps no rows (other
  than missing values), instead of keeping all rows.
* Nested (list) columns no longer crash the filter dialog; they are left out
  of the filters and the axis choices.
* Any column name now works in the filter dialog.
* A user column called `.row_uid` is kept, renamed to `.row_uid_original`.
* Changing "Data has Header" after uploading re-reads the file.
* Plots explain when there is nothing to draw (one column, or no rows).
* The footer uses the app's title.

## Other changes

* `arrow` is now optional: install it to read Parquet files.
* `run_app(local = TRUE)` warns outside an interactive session, since a
  hosted app in local mode lets its users write to the server.
* New browser tests (shinytest2) drive the app in headless Chrome.

# cherryPicker 0.2.0

* Restructured into plain functions, Shiny modules, an app shell and
  "tools", so new app variants can reuse the data loading and filtering.
* `run_app()` launches any tool; `cherry_picker()` is unchanged.
* "Export to R" adds selections, with comments, to
  `cherry_picker_output_list`; "Export to CSV" saves to a chosen folder.
* A live table shows the selected rows.
* Selected points can be removed from the session and restored.
* Fixed: stale selections after a new upload, Excel dates read as 1970,
  and duplicate button ids.

# cherryPicker 0.1.0

* First version: the Cherry Picker app.
