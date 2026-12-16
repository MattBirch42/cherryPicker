#' Supported upload formats
#'
#' One entry per file extension (lower case). Each entry has a `label` used in
#' messages and a `read` function taking `(path, header)` and returning a data
#' frame. To support a new format, add an entry here.
#'
#' @noRd
data_readers <- function() {
  list(
    csv = list(
      label = "CSV",
      read = function(path, header = TRUE) {
        utils::read.csv(path, header = header, stringsAsFactors = FALSE)
      }
    ),
    parquet = list(
      label = "Parquet",
      read = function(path, header = TRUE) {
        as.data.frame(arrow::read_parquet(path))
      }
    )
  )
}

#' Read an uploaded data file
#'
#' @param path Path to the file on disk.
#' @param name Original file name, used to detect the format. Shiny stores
#'   uploads under temporary names, so this can differ from `path`.
#' @param header Whether the first row holds column names (CSV only).
#' @return A data frame. Errors with a user-facing message if the format is
#'   not supported.
#' @noRd
read_data_file <- function(path, name = path, header = TRUE) {
  readers <- data_readers()
  ext <- tolower(tools::file_ext(name))
  if (!ext %in% names(readers)) {
    labels <- vapply(readers, function(r) r$label, character(1))
    stop(
      "Unsupported file type. Please upload a ",
      paste(labels, collapse = " or "), " file.",
      call. = FALSE
    )
  }
  readers[[ext]]$read(path, header = header)
}
