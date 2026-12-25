#' @title Graphical user interface (GUI) of the eirm package
#' @description
#' An interactive Shiny application for explanatory item response modeling. Users can import response data in a
#' wide or long format (or open an example), choose the variables and a model from menus, and see the
#' estimated parameters, model fit, and plots. The application also shows the R code of the analysis.
#'
#' @param launch.browser Whether to open the application in a web browser.
#' @param ... Other arguments for \code{\link[shiny]{runApp}}, such as \code{port}.
#'
#' @details
#' The application needs the packages \pkg{shiny} and \pkg{bslib}, as well as \pkg{readxl} for Excel files.
#'
#' @examples
#' if (interactive()) {
#'   eirmShiny()
#' }
#' @export

eirmShiny <- function(launch.browser = TRUE, ...) {
  needed <- c("shiny", "bslib")
  missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("The application needs more packages. Please run install.packages(c(",
         paste0("\"", missing, "\"", collapse = ", "), ")).", call. = FALSE)
  }
  shiny::runApp(appDir = system.file("shiny", package = "eirm"), launch.browser = launch.browser, ...)
}
