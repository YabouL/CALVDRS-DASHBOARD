main_panel_ui <- function(id, is_suicide = TRUE) {
  ns <- NS(id)
  mainPanel(
    total_ui(ns("totals")),
    fluidRow(
      tabsetPanel(
        tabPanel(
          "Circumstances",
          circumstances_ui(ns("circumstances"))
        ),
        if (is_suicide) {
          tabPanel(
            "Current Mental Health Diagnosis",
            mh_ui(ns("mh"))
          )
        },
        tabPanel(
          "Fatal Injury Location",
          fil_ui(ns("fil"))
        ),
        if (!is_suicide) {
          tabPanel(
            "Suspect",
            suspect_ui(ns("suspect"))
          )
        },
        tabPanel(
          "Toxicology",
          tox_ui(ns("tox"))
        ),
        if (!is_suicide) {
          tabPanel(
            "Firearm Information",
            firearms_ui(ns("firearm"))
          )
        },
        tabPanel("Download", download_ui(ns("download"), is_suicide))
      )
    ),
    tags$p(
      "* counts <11 are suppressed",
      tags$br(),
      "Note: Data presented here are not representative of all violent deaths. Please see the ",
      tags$a("About page", href = "#about"),
      " for details about participating counties and limitations. Data represent deaths that occurred in California and include both California residents and non-residents. The data presented here summarize violent deaths for which CalVDRS received an investigative narrative, autopsy, or toxicology report. Please use the ",
      tags$a("EpiCenter", href = "https://skylab4.cdph.ca.gov/epicenter/"),
      " to determine the total number of suicide deaths in a given group."
    )
  )

  # fluidRow('\* counts <11 are suppressed\
  # Note: Data presented here are not representative of all violent deaths. Data represent deaths that occurred in California and include both California residents and non-residents. The data presented here summarize violent deaths for which CalVDRS received an investigative narrative, autopsy, or toxicology report. Please use the [EpiCenter](https://skylab4.cdph.ca.gov/epicenter/){target="_blank"} to determine the total number of suicide deaths in a given group.  '))
}

main_panel_server <- function(
  id,
  sidebar_inputs,
  county_long,
  data_in,
  circ,
  toxicology,
  mental_health,
  firearms = NULL,
  suspect = NULL,
  is_suicide = TRUE
) {
  moduleServer(id, function(input, output, session) {
    total_server("totals", sidebar_inputs, county_long, data_in, is_suicide)
    circ_summary <- circumstances_server(
      "circumstances",
      sidebar_inputs,
      county_long,
      data_in,
      circ,
      is_suicide
    )
    if (is_suicide) {
      mh_summary <- mh_server(
        "mh",
        sidebar_inputs,
        county_long,
        data_in,
        mental_health
      )
    }
    fil_summary <- fil_server(
      "fil",
      sidebar_inputs,
      county_long,
      data_in,
      is_suicide
    )
    if (!is_suicide) {
      suspect_summary <- suspect_server(
        "suspect",
        sidebar_inputs,
        county_long,
        data_in,
        suspect
      )
    }
    tox_summary <- tox_server(
      "tox",
      sidebar_inputs,
      county_long,
      data_in,
      toxicology,
      is_suicide
    )
    if (!is_suicide) {
      firearm_summary <- firearms_server(
        "firearm",
        sidebar_inputs,
        county_long,
        data_in,
        firearms
      )
    }
    download_server(
      "download",
      sidebar_inputs,
      data_in,
      circ_summary,
      tox_summary,
      mh_summary,
      fil_summary,
      firearm_summary,
      suspect_summary,
      is_suicide
    )
  })
}
