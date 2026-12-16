#' CSV download module
#'
#' @param id Module id.
#' @param label Button label.
#' @noRd
mod_download_ui <- function(id, label = "Download") {
  shiny::downloadButton(shiny::NS(id)("download"), label)
}

#' @param rows Reactive data frame to write.
#' @param filename File name offered to the user.
#' @noRd
mod_download_server <- function(id, rows, filename = "cherry_picker_output.csv") {
  shiny::moduleServer(id, function(input, output, session) {
    output$download <- shiny::downloadHandler(
      filename = function() filename,
      content = function(file) {
        utils::write.csv(rows(), file, row.names = FALSE)
      }
    )
  })
}
