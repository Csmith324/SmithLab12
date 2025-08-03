#' Launch the mypower Shiny App
#'
#' This function launches a Shiny app to interactively explore the statistical power
#' of a two-sided test with known variance.
#'
#' @return A Shiny app
#' @export
runMyPowerApp <- function() {
  appDir <- system.file("shinyapps", "mypower", package = "SmithLab12")
  if (appDir == "") {
    stop("Could not find app directory. Try re-installing `SmithLab12`.", call. = FALSE)
  }
  shiny::runApp(appDir, display.mode = "normal")
}
