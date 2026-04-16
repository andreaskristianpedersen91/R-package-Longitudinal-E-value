#' LongitudinalEvalueApp
#'
#' A laucher for the LongitudinalEvalueApp. The app is also available online at https://andreaskpedersen.shinyapps.io/LongitudinalEvalue/
#' @export
LongitudinalEvalueApp <- function() {
  appDir <- system.file("shiny", "LongitudinalEvalueApp", package = "LongitudinalEvalue")
  if (appDir == "") {
    stop("Could not find app directory. Try re-installing the package.", call. = FALSE)
  }
  shiny::runApp(appDir, display.mode = "normal")
}
