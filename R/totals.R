total_ui <- function(id) {
  ns <- NS(id)
  fluidRow(
    column(uiOutput(ns("slct_tot")), width = 6, class = "total-box"),
    column(uiOutput(ns("slct_ttl")), width = 6, class = "total-box")
  )
}

total_server <- function(id, inputs, county_long, data_in, is_suicide) {
  moduleServer(id, function(input, output, session) {
    # this generates the boxes at the top that displays the totals by county
    output$slct_tot <- renderUI({
      req(inputs$year())
      req(inputs$county())
      assign(
        "total",
        data_in %>%
          filter(
            DeathDate_year %in% inputs$year() #,
            # deathCountyText_126 %in% counties_available
          ),
        envir = globalenv()
      )
      assign(
        "filtered",
        data_in %>%
          filter(
            DeathDate_year %in% inputs$year(),
            if (
              length(inputs$county()) == 34 &
                length(inputs$year()) == 1 &&
                inputs$year() == 2020
            ) {
              deathCountyText_126 %in% data_in$deathCountyText_126
            } else if (
              length(inputs$county()) == 30 &
                length(inputs$year()) == 1 &&
                inputs$year() == 2019
            ) {
              deathCountyText_126 %in% data_in$deathCountyText_126
            } else if (
              length(inputs$county()) == 21 &
                length(inputs$year()) == 1 &&
                inputs$year() == 2018
            ) {
              deathCountyText_126 %in% data_in$deathCountyText_126
            } else if (
              length(inputs$county()) == 31 &
                length(inputs$year()) == 1 &&
                inputs$year() == 2021
            ) {
              deathCountyText_126 %in% data_in$deathCountyText_126
            } else if (
              length(inputs$county()) == 32 &
                length(inputs$year()) == 1 &&
                inputs$year() == 2022
            ) {
              deathCountyText_126 %in% data_in$deathCountyText_126
            } else {
              deathCountyText_126 %in% inputs$county()
            },
            method_fatal_injury %in% inputs$method_fatal_injury(),
            Sex %in% inputs$sex(),
            RaceEthnicity_c %in% inputs$race_ethn(),
            EducationLevel %in% inputs$education(),
            MaritalStatus %in% inputs$marital_status(),
            Military %in% inputs$veteran_status(),
            AgeYears_c >= inputs$age()[1] &
              AgeYears_c <= inputs$age()[2]
          ),
        envir = globalenv()
      )
      tags$div(
        class = "value-box",
        tags$div(
          class = "inner",
          tags$p(
            class = "value",
            tags$div(
              tags$span(
                class = "value-output value",
                data_in %>%
                  filter(
                    DeathDate_year %in% inputs$year() #,
                    # deathCountyText_126 %in% counties_available
                  ) %>%
                  count() %>%
                  pull(n)
              ),
              class = "shiny-valuebox-output"
            )
          ),
          tags$p(
            class = "caption",
            tags$p(
              paste0(
                if_else(is_suicide, "Suicides", "Homicides"),
                " in Participating Counties, ",
                paste0(inputs$year(), collapse = ", ")
              ),
              class = "totals-text"
            )
          )
        )
      )
    })

    output$slct_ttl <- renderUI({
      req(inputs$year())
      req(inputs$county())

      tags$div(
        class = "value-box",
        tags$div(
          class = "inner",
          tags$p(
            class = "value",
            tags$div(
              tags$span(
                class = "value-output value",
                data_in %>%
                  filter(
                    DeathDate_year %in% inputs$year(),
                    if (
                      length(inputs$county()) == 34 &
                        length(inputs$year()) == 1 &&
                        inputs$year() == 2020
                    ) {
                      deathCountyText_126 %in% data_in$deathCountyText_126
                    } else if (
                      length(inputs$county()) == 30 &
                        length(inputs$year()) == 1 &&
                        inputs$year() == 2019
                    ) {
                      deathCountyText_126 %in% data_in$deathCountyText_126
                    } else if (
                      length(inputs$county()) == 21 &
                        length(inputs$year()) == 1 &&
                        inputs$year() == 2018
                    ) {
                      deathCountyText_126 %in% data_in$deathCountyText_126
                    } else if (
                      length(inputs$county()) == 31 &
                        length(inputs$year()) == 1 &&
                        inputs$year() == 2021
                    ) {
                      deathCountyText_126 %in% data_in$deathCountyText_126
                    } else if (
                      length(inputs$county()) == 32 &
                        length(inputs$year()) == 1 &&
                        inputs$year() == 2022
                    ) {
                      deathCountyText_126 %in% data_in$deathCountyText_126
                    } else {
                      deathCountyText_126 %in% inputs$county()
                    },
                    method_fatal_injury %in% inputs$method_fatal_injury(),
                    Sex %in% inputs$sex(),
                    RaceEthnicity_c %in% inputs$race_ethn(),
                    EducationLevel %in% inputs$education(),
                    MaritalStatus %in% inputs$marital_status(),
                    Military %in% inputs$veteran_status(),
                    AgeYears_c >= inputs$age()[1] &
                      AgeYears_c <= inputs$age()[2]
                  ) %>%
                  count() %>%
                  pull(n)
              ),
              class = "shiny-valuebox-output"
            )
          ),
          tags$p(
            class = "caption",
            tags$p(
              paste(
                "Selected",
                if_else(is_suicide, "Suicides", "Homicides"),
                "in Participating Counties, ",
                paste0(inputs$year(), collapse = ", ")
              ),
              class = "totals-text"
            )
          )
        )
      )
    })
  })
}
