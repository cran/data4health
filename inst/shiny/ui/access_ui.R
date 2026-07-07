access_ui <- function(id) {
  ns <- NS(id)
  tabPanel(
    # navbarMenu(
    "Access",
    tags$br(),
    shiny::includeHTML("www/access_health_data.html")
  )
}