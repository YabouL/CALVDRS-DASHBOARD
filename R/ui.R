#' This is the UI function that generates the UI component of the Shiny app for the dashboard
#' @export
#' @import shiny ggiraph flexdashboard shinyWidgets dplyr tidyr stringr ggplot2 gt readr purrr ggpattern
#'
ui <- function() {
  addResourcePath("cdph", system.file("www", package = "cdphcalvdrs"))
  addResourcePath(
    "flexdashboard",
    system.file("www", "flex_dashboard", package = "flexdashboard")
  )
  tagList(
    # setup metadata and import css/js
    tags$head(
      # set default language to english for ADA
      tags$html(lang = "en"),
      insert_dependencies()
    ),
    navbarPage(
      "CalVDRS",
      id = "main_tab",
      home_module_ui("home"),
      about_module_ui("about"),
      dashboard_module_ui("suicide"),
      dashboard_module_ui("homicide", FALSE)
    )
  )
}
