# Settings shared across the package. Change values here, not in the code
# that uses them.

# Name of the hidden column that gives every row a stable id. Selections,
# highlighting and exports all refer to rows by this id. A user column with
# this name is renamed (see prepare_data()).
ROW_ID <- ".row_uid"

# Uploads with more rows than this get a "filter first?" prompt.
LARGE_DATA_ROWS <- 20000

# Text columns with more distinct values than this get a "contains" search
# filter instead of a list of every value.
FILTER_MAX_CHOICES <- 500

# Plain numbers in a date column are read as Excel serial dates only inside
# this range (1 = 1899-12-31, 100000 = 2173-10-14). Larger numbers, such as
# ids, stop the column from being converted.
EXCEL_SERIAL_RANGE <- c(1, 100000)

# Selection counter colours: below `green` percent of rows selected the
# counter is green, below `orange` it is orange, otherwise red.
SELECTION_WARN_PCT <- c(green = 1, orange = 5)

COPYRIGHT <- "\u00a9 2025 Matt Birch"
GITHUB_URL <- "github.com/MattBirch42/cherryPicker"

# "Export to R" keeps exports in a private store for the app run (see
# run_app()); these are their names in the list returned when the app closes.
EXPORT_OBJECT_NAME <- "selections"

# File name suggested by "Export to CSV".
CSV_DEFAULT_NAME <- "cherry_picker_selections.csv"

# Where the Statistics tab's "Export to R" keeps tables, and the file name
# its "Export to CSV" suggests.
STATS_EXPORT_OBJECT_NAME <- "stats"
STATS_CSV_DEFAULT_NAME <- "cherry_picker_stats.csv"

# Where the Imputation tab's "Export to R" keeps datasets, and the file name
# its "Export to CSV" suggests.
IMPUTED_EXPORT_OBJECT_NAME <- "imputed"
IMPUTED_CSV_DEFAULT_NAME <- "cherry_picker_imputed.csv"

# Variables chosen when the Statistics tab first shows a dataset.
STATS_DEFAULT_VARIABLES <- 3

# Most rows shown in the selected-rows table under the plot. Exports always
# include every selected row.
SELECTED_TABLE_MAX_ROWS <- 500
