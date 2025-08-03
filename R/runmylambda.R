#' Launch the mylambda Shiny App
#'
#' This function launches the Shiny app that performs a bootstrap simulation
#' of log(lambda) and the sample mean (Ybar).
#'
#' @return A Shiny app
#'
#' @export
runMyLambdaApp <- function() {
  appDir <- system.file("shinyapps", "mylambda", package = "SmithLab12")
  if (appDir == "") {
    stop("Could not find example directory. Try re-installing `SmithLab12`.", call. = FALSE)
  }
  shiny::runApp(appDir, display.mode = "normal")
}

