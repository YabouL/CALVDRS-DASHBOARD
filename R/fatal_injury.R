fil_ui <- function(id) {
  ns <- NS(id)
  # for this section, we do not have to worry about plot sizing so we just use regular output
  div(
    style = 'height:100%; overflow-y: scroll',
    girafeOutput(ns("plot_fjl"), height = "100%", width = "auto")
  )
}

fil_server <- function(id, inputs, county_long, data_in, is_suicide) {
  moduleServer(id, function(input, output, session) {
    # this is same steps as above but for fatal injury location
    mfi_tot_data <- reactive({
      req(inputs$method_fatal_injury())
      req(inputs$year())
      req(inputs$county())
      req(inputs$sex())
      req(inputs$race_ethn())
      req(inputs$education())
      req(inputs$marital_status())
      req(inputs$veteran_status())
      req(inputs$age())

      counties_available <- county_long %>%
        filter(year %in% inputs$year()) %>%
        count(county, name = "n") %>%
        filter(n == length(inputs$year())) %>%
        pull(county) %>%
        toupper
      t_data <- data_in %>%
        filter(
          DeathDate_year %in% inputs$year(),
          # deathCountyText_126 %in% counties_available
        ) %>%
        group_by(inj_location) %>%
        summarise(count = n()) %>%
        mutate(
          inj_location = as.factor(inj_location),
          pct = count / sum(count) * 100,
          pct = case_when(
            pct < 1 ~ round(pct, 2),
            pct >= 1 ~ round(pct, 0)
          ),
          pct = ifelse(count < 11, NA, pct),
          count = ifelse(count < 11, NA, count),
          inj_location = reorder(inj_location, pct),
          totals_fixed = case_when(
            !is.na(pct) & pct >= 1 ~ paste(pct, "%"),
            !is.na(pct) & pct < 1 ~ "< 1%",
            is.na(pct) ~ "*"
          )
        ) %>%
        arrange(inj_location) %>%
        filter(
          !is.na(inj_location)
        ) %>%
        rename(total = pct)
    })
    mfi_data <- reactive({
      req(inputs$method_fatal_injury())
      req(inputs$year())
      req(inputs$county())
      req(inputs$sex())
      req(inputs$race_ethn())
      req(inputs$education())
      req(inputs$marital_status())
      req(inputs$veteran_status())
      req(inputs$age())

      t_data <- mfi_tot_data()

      p_data <- data_in %>%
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
          AgeYears_c >= inputs$age()[1] & AgeYears_c <= inputs$age()[2]
        ) %>%
        group_by(inj_location) %>%
        summarise(count = n()) %>%
        mutate(
          inj_location = as.factor(inj_location),
          pct = count / sum(count) * 100,
          pct = case_when(
            pct < 1 ~ round(pct, 2),
            pct >= 1 ~ round(pct, 0)
          ),
          count = ifelse(count < 11, NA, count),
          pct = ifelse(count < 11, NULL, pct),
          inj_location = reorder(inj_location, pct),
          labels_fixed = case_when(
            !is.na(pct) & pct >= 1 ~ paste(pct, "%"),
            !is.na(pct) & pct < 1 ~ "< 1%",
            is.na(pct) ~ "*"
          ),
          color = cdph_light_blue2
        ) %>%
        arrange(inj_location) %>%
        filter(
          !is.na(inj_location)
        ) %>%
        left_join(
          t_data %>%
            select(inj_location, total, totals_fixed)
        )
    })

    output$plot_fjl <- renderGirafe({
      test_text(mfi_data(), mfi_tot_data(), inj_location, is_suicide)
    })

    return(reactive(mfi_data()))
  })
}
