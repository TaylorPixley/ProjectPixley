#' Run the Madison PCA Shiny app
#'
#' Launches an interactive Shiny app to explore the Madison
#' socioeconomic principal component analysis.
#'
#' @export
run_madisonPCA_app <- function() {
  app_dir <- system.file("shiny", "madisonPCA", package = "ProjectPixley")
  if (app_dir == "") {
    stop("Could not find the Madison PCA app directory.", call. = FALSE)
  }
  shiny::runApp(app_dir, display.mode = "normal")
}
