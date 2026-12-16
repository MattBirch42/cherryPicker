# Settings shared across the package. Change values here, not in the code
# that uses them.

# Name of the hidden column that gives every row a stable id. Selections,
# highlighting and downloads all refer to rows by this id.
ROW_ID <- ".row_uid"

# Uploads with more rows than this get a "filter first?" prompt.
LARGE_DATA_ROWS <- 20000

# Selection counter colours: below `green` percent of rows selected the
# counter is green, below `orange` it is orange, otherwise red.
SELECTION_WARN_PCT <- c(green = 1, orange = 5)

GITHUB_URL <- "github.com/MattBirch42/cherryPicker"

# Name of the list that "Export to R" adds selections to, in the R session.
EXPORT_OBJECT_NAME <- "cherry_picker_output_list"

# File name suggested by "Export to CSV".
CSV_DEFAULT_NAME <- "cherry_picker_selections.csv"

# Most rows shown in the selected-rows table under the plot. Exports always
# include every selected row.
SELECTED_TABLE_MAX_ROWS <- 500
