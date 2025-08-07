dashboard_module_ui <- function(id, is_suicide = TRUE) {
  ns <- NS(id)
  tabPanel(
    ifelse(is_suicide, "Deaths by Suicide", "Deaths by Homicide"),
    sidebarLayout(
      sidebar_ui(ns("sidebar"), is_suicide),
      main_panel_ui(ns("main_panel"), is_suicide)
    )
  )
}

dashboard_module_server <- function(
  id,
  county_long,
  data_in,
  circ,
  toxicology,
  mental_health,
  firearms = NULL,
  suspect = NULL,
  is_suicide = TRUE,
  firearm_trigger = NULL
) {
  moduleServer(id, function(input, output, session) {
    sidebar_inputs <- sidebar_server(
      "sidebar",
      county_long,
      data_in %>% summarise(max(DeathDate_year, na.rm = TRUE)) %>% pull(1),
      firearm_trigger = firearm_trigger
    )
    main_panel_server(
      "main_panel",
      sidebar_inputs,
      county_long,
      data_in,
      circ,
      toxicology,
      mental_health,
      firearms = firearms,
      suspect = suspect,
      is_suicide = is_suicide
    )
  })
}
