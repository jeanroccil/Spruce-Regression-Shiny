#' Launch the piecewise regression Shiny app
#'
#' @export
launchSpruceApp <- function() {
  appDir <- system.file("shiny", "spruceApp", package = "PROJECT2OCCIL")
  if (appDir == "") stop("App not found.")
  shiny::runApp(appDir, display.mode = "normal")
}
