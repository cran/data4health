#' Opens the data4health user interface
#'
#' @description The 'd4h_ui()' function opens the data4health user interface
#' in a web browser. It provides an interactive environment for users to
#' explore and manipulate health-related datasets. The interface allows for
#' data cleaning, filtering, aggregation, and visualization, making it easier
#' to work with epidemiological line list data.
#' @return Called for its side effects. Opens the Shiny app in the browser.
#' @examples
#' if(interactive()){
#'    # open the data4health user interface
#'    d4h_ui()
#' }
#' @importFrom shiny runApp
#' @importFrom plotly plotlyOutput
#' @importFrom shinyAce aceEditor
#' @export

d4h_ui <- function() {
  app_dir <- system.file("shiny", package = "data4health")
  shiny::runApp(app_dir)
}
