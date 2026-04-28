#' Launch the Salary App
#'
#' Runs the interactive SHiny application that visualizes all four statistical models
#'
#' @export
#' @importFrom shiny shinyAppDir
#'
#' @examples
#' runMySalaryApp()
runMySalaryApp <- function() {
  app_dir <- system.file("app", package = "Project2MATH5793Korb")
  shiny::shinyAppDir(appDir = app_dir)
}
