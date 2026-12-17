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
