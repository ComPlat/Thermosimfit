#' Offers a GUI for the optimization of
#' algebraic systems describing thermodynamic binding systems
#'
#' @export
#' @param port is a number defining the port to use.
#' @rawNamespace import(shiny, except=c(dataTableOutput, renderDataTable, runExample))
#' @import shinyjs
#' @import openxlsx
#' @import DT
#' @import callr
#' @examples
#' \donttest{
#' tsf::runApp()
#' }
runApp <- function(port) {
  ui <- app_ui()

  options(shiny.host = "0.0.0.0", shiny.port = 3838)
  shinyApp(ui, server, options = list(port = port))
}
