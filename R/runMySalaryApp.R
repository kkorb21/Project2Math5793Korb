#' Launch the Salary App
#'
#' Runs the interactive Shiny application that visualizes all four statistical models.
#'
#' @export
#' @importFrom shiny shinyAppDir
#'
#' @examples
#' \dontrun{runMySalaryApp()}
runMySalaryApp <- function() {
  app_dir <- system.file("app", package = "Project2MATH5793Korb")
  shiny::shinyAppDir(appDir = app_dir)
}
