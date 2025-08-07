#' This generates the server function for the Shiny app
#' @export
#'
server <- function(all_data) {
  # load data outside server function to speed up app startup time
  ca_counties = all_data$ca_counties

  circ = all_data$circ
  toxicology = all_data$toxicology
  mental_health = all_data$mental_health
  data_in = all_data$data_in

  circ2 = all_data$circ2
  toxicology2 = all_data$toxicology2
  firearms = all_data$firearms
  suspect = all_data$suspect
  data_in2 = all_data$data_in2

  county_long <- ca_counties %>%
    filter(participate == "Participating") %>%
    distinct(subregion, year) %>%
    mutate(subregion = tools::toTitleCase(subregion)) %>%
    rename(county = subregion)

  function(input, output, session) {
    home_module_server(
      "home",
      ca_counties,
      data_in %>% summarise(max(DeathDate_year, na.rm = TRUE)) %>% pull(1)
    )
    dashboard_module_server(
      "suicide",
      county_long,
      data_in,
      circ,
      toxicology,
      mental_health
    )
    dashboard_module_server(
      "homicide",
      county_long,
      data_in2,
      circ2,
      toxicology2,
      mental_health2,
      firearms,
      suspect,
      FALSE,
      # annoying hack to allow us to filter from firearms tab
      reactive(input$only_firearms)
    )
  }
}
