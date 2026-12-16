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
