home_module_ui <- function(id) {
  ns <- NS(id)
  tabPanel(
    "Home",
    fillRow(
      fillCol(
        h1(
          tags$a(
            href = "https://www.cdph.ca.gov/Programs/CCDPHP/DCDIC/SACB/Pages/California-Violent-Death-Reporting-System-(CalVDRS).aspx",
            "California Violent Death Reporting System",
            target = "_blank"
          )
        ),
        class = "chart-wrapper"
      ),
      fillCol(
        tags$img(
          src = "cdph/newlogo.png",
          alt = "CDPH site logo",
          class = "home-img"
        ),
        class = "chart-wrapper"
      ),
      height = "100px",
      flex = c(3, 1)
    ),
    fillRow(
      fillCol(
        class = "chart-wrapper",
        style = "text-align:left;",
        p(
          'The California Department of Public Health is funded by the Centers for Disease Control and Prevention (CDC) to participate in the ',
          tags$a(
            "National Violent Death Reporting System (NVDRS)",
            href = "https://www.cdc.gov/nvdrs/about/index.html",
            target = "_blank"
          ),
          ' to compile information on violent deaths that occur in California.',
          tags$ul(
            tags$li(
              "CalVDRS combines data on violent deaths from various data providers (i.e., vital records, law enforcement, and coroners/medical examiners) in one secure and confidential database."
            ),
            tags$li(
              "Data presented here are not representative of all violent deaths. The data presented here summarize violent deaths for which CalVDRS received an investigative narrative, autopsy, or toxicology report."
            ),
            tags$li(
              "Violent deaths include suicides, homicides, and deaths where law enforcement is involved. CalVDRS also includes deaths of undetermined intent and unintentional firearm deaths."
            ),
            tags$li(
              "CalVDRS enables us to integrate data reports to piece together a more complete picture of the circumstances and underlying causes of violent deaths, to track trends in communities across California, and to translate these findings into actionable information for local and state action."
            )
          )
        )
      ),
      fillCol(
        tags$img(src = "cdph/flowchart.png", class = "home-img"),
        class = "chart-wrapper"
      ),
      height = "400px"
    ),
    fillRow(
      fillCol(
        wellPanel(
          uiOutput(ns("year_picker"))
        ),
        class = "chart-wrapper"
      ),
      fillCol(girafeOutput(ns("home_map")), class = "chart-wrapper"),
      height = "680.69px",
      flex = c(1, 3)
    )
  )
}

home_module_server <- function(id, ca_counties, max_year) {
  moduleServer(id, function(input, output, session) {
    output$year_picker <- renderUI({
      pickerInput(
        inputId = session$ns("year"),
        label = "Year of Death",
        choices = seq(from = 2018, to = max_year, by = 1),
        selected = max_year,
        multiple = F,
        options = list("style-base" = "form-control", style = ""),
        choicesOpt = list(style = "color: black;")
      )
    })
    # generating the map on the home page
    output$home_map <- renderGirafe({
      req(input$year)
      girafe(
        ggobj = ca_counties %>%
          filter(year == input$year) %>%
          ggplot(
            aes(
              long,
              lat,
              group = group,
              fill = participate,
              tooltip = paste(
                tools::toTitleCase(subregion),
                "County is",
                tolower(participate)
              )
            )
          ) +
          coord_fixed(1.3) +
          geom_polygon_interactive(color = 'white') +
          scale_fill_manual(
            values = c(
              "Participating" = cdph_dark_blue,
              "Not Participating" = "#9F928E",
              family = "Calibri"
            ),
            limits = c("Participating", "Not Participating")
          ) +
          labs(fill = "CalVDRS Participation", alt = "Cal alt test") +
          theme(
            legend.title = element_text(
              size = 14,
              face = "bold"
            ),
            legend.text = element_text(size = 12),
            panel.background = element_blank(),
            axis.text = element_blank(),
            axis.ticks = element_blank(),
            axis.title = element_blank(),
            panel.border = element_blank(),
            panel.grid = element_blank()
          ),
        width_svg = 8,
        options = list(
          opts_selection(type = "none"),
          opts_toolbar(saveaspng = F) #,
          # opts_sizing(rescale = F)
        ),
        title = case_match(
          input$year,
          "2018" ~
            "Map of California with counties participating in CalVDRS in 2018 highlighted. Participating counties are Amador, Butte, Fresno, Humboldt, Imperial, Kern, Kings, Lake, Los Angeles, Marin, Mono, Placer, Sacramento, San Benito, San Diego, San Francisco, San Mateo, Shasta, Siskiyou, Ventura, and Yolo Counties.",
          "2019" ~
            "Map of California with counties participating in CalVDRS in 2019 highlighted. Participating counties are Amador, Butte, Colusa, Fresno, Glenn, Humboldt, Imperial, Kern, Kings, Lake, Lassen, Los Angeles, Marin, Modoc, Mono, Orange, Placer, Sacramento, San Benito, San Francisco, San Mateo, Santa Cruz, Shasta, Siskiyou, Solano, Sonoma, Tehama, Trinity, Ventura, and Yolo Counties.",
          "2020" ~
            "Map of California with counties participating in CalVDRS in 2020 highlighted. Participating counties are Amador, Butte, Colusa, Contra Costa, Fresno, Glenn, Humboldt, Imperial, Kern, Kings, Lake, Lassen, Los Angeles, Marin, Mendocino, Merced, Modoc, Mono, Orange, Placer, Sacramento, San Benito, San Diego, San Francisco, San Mateo, Santa Cruz, Shasta, Siskiyou, Sonoma, Stanislaus, Tehama, Trinity, Ventura, and Yolo Counties."
        )
      )
    })
  })
}
