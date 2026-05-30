#' Run the ER Injuries Shiny App
#'
#' This function launches the Shiny app included in the erinjuriesapp package.
#' The app explores the 2017 NEISS ER injuries data from Mastering Shiny.
#'
#' @return A running Shiny application.
#' @export
run_app <- function() {
  app_dir <- system.file("app", package = "erinjuriesapp")

  if (app_dir == "") {
    stop("Could not find the Shiny app directory. Try reinstalling the package.", call. = FALSE)
  }

  shiny::runApp(app_dir, display.mode = "normal")
}
