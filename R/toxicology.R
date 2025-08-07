tox_ui <- function(id) {
  ns <- NS(id)
  fillCol(
    flex = c(2, 4),
    height = 600,
    wellPanel(style = "background: #edeae5", gt_output(ns("tox"))),
    div(
      style = 'height:100%; overflow-y: scroll',
      girafeOutput(ns("plot_tox"), height = "100%", width = "auto")
    )
  )
}

tox_server <- function(
  id,
  inputs,
  county_long,
  data_in,
  toxicology,
  is_suicide
) {
  moduleServer(id, function(input, output, session) {
    # this creates the data for toxicology tab
    tox_tot_data <- reactive({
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
      denominator_circ <- length(
        data_in %>%
          filter(
            DeathDate_year %in% inputs$year(),
            # deathCountyText_126 %in% counties_available,
            NoToxicologyAvailable == "No, Not Available, Unknown"
          ) %>%
          pull(DeathDate_year)
      )

      t_data <- toxicology %>%
        filter(
          DeathDate_year %in% inputs$year(),
          # deathCountyText_126 %in% counties_available
        ) %>%
        group_by(toxicology) %>%
        summarise(count = sum(count, na.rm = T)) %>%
        mutate(
          toxicology = case_when(
            toxicology == "ar" ~ "Alcohol Present",
            toxicology == "or" ~ "Opiate Present",
            toxicology == "mjr" ~ "Marijuana Present",
            toxicology == "apr" ~ "Antipsychotic",
            toxicology == "acr" ~ "Anticonvulsants Present",
            toxicology == "cr" ~ "Cocaine Present",
            toxicology == "aph" ~ "Amphetamine Present",
            toxicology == "cmr" ~ "Carbon Monoxide Present",
            toxicology == "mr" ~ "Muscle Relaxant Present",
            toxicology == "br" ~ "Barbiturates Present",
            toxicology == "adr" ~ "Anti Depressant Present",
            toxicology == "bzr" ~ "Benzodiazepines Present"
          )
        ) %>%
        mutate(
          toxicology = as.factor(toxicology),
          pct = count / denominator_circ * 100,
          pct = case_when(
            pct < 1 ~ round(pct, 2),
            pct >= 1 ~ round(pct, 0)
          ),
          toxicology = reorder(toxicology, pct),
          totals_fixed = case_when(
            !is.na(pct) & pct >= 1 ~ paste(pct, "%"),
            !is.na(pct) & pct < 1 ~ "< 1%",
            is.na(pct) ~ "*"
          )
        ) %>%
        arrange(toxicology) %>%
        filter(
          !is.na(toxicology)
        ) %>%
        rename(total = pct)
    })

    tox_data <- reactive({
      req(inputs$method_fatal_injury())
      req(inputs$year())
      req(inputs$county())
      req(inputs$sex())
      req(inputs$race_ethn())
      req(inputs$education())
      req(inputs$marital_status())
      req(inputs$veteran_status())
      req(inputs$age())

      denominator_circ <- length(
        data_in %>%
          filter(
            DeathDate_year %in% inputs$year(),
            NoToxicologyAvailable == "No, Not Available, Unknown",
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
              length(inputs$county()) == 32 &
                length(inputs$year()) == 1 &&
                inputs$year() == 2022
            ) {
              deathCountyText_126 %in% data_in$deathCountyText_126
            } else if (
              length(inputs$county()) == 31 &
                length(inputs$year()) == 1 &&
                inputs$year() == 2021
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
          pull(DeathDate_year)
      )

      t_data <- tox_tot_data()

      p_data <- toxicology %>%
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
            length(inputs$county()) == 32 &
              length(inputs$year()) == 1 &&
              inputs$year() == 2022
          ) {
            deathCountyText_126 %in% data_in$deathCountyText_126
          } else if (
            length(inputs$county()) == 31 &
              length(inputs$year()) == 1 &&
              inputs$year() == 2021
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
        group_by(toxicology) %>%
        summarise(count = sum(count, na.rm = T)) %>%
        mutate(
          toxicology = case_when(
            toxicology == "ar" ~ "Alcohol Present",
            toxicology == "or" ~ "Opiate Present",
            toxicology == "mjr" ~ "Marijuana Present",
            toxicology == "apr" ~ "Antipsychotic",
            toxicology == "acr" ~ "Anticonvulsants Present",
            toxicology == "cr" ~ "Cocaine Present",
            toxicology == "aph" ~ "Amphetamine Present",
            toxicology == "cmr" ~ "Carbon Monoxide Present",
            toxicology == "mr" ~ "Muscle Relaxant Present",
            toxicology == "br" ~ "Barbiturates Present",
            toxicology == "adr" ~ "Anti Depressant Present",
            toxicology == "bzr" ~ "Benzodiazepines Present"
          )
        ) %>%
        mutate(
          toxicology = as.factor(toxicology),
          pct = count / denominator_circ * 100,
          pct = case_when(
            pct < 1 ~ round(pct, 2),
            pct >= 1 ~ round(pct, 0)
          ),
          toxicology = reorder(toxicology, pct),
          labels_fixed = case_when(
            !is.na(pct) & pct >= 1 ~ paste(pct, "%"),
            !is.na(pct) & pct < 1 ~ "< 1%",
            is.na(pct) ~ "*"
          ),
          color = cdph_pink
        ) %>%
        arrange(toxicology) %>%
        filter(
          !is.na(toxicology)
        ) %>%
        left_join(
          t_data %>%
            select(toxicology, total, totals_fixed)
        )

      return(p_data)
    })

    # this generates the table above the plot
    output$tox <- render_gt({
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
      table_tox <- data_in %>%
        filter(
          DeathDate_year %in% inputs$year(),
          # deathCountyText_126 %in% counties_available
        ) %>%
        mutate(
          tox_known = case_when(
            NoToxicologyAvailable != "Yes" ~ "Toxicology known",
            NoToxicologyAvailable == "Yes" ~ "Toxicology unknown"
          )
        ) %>%
        group_by(tox_known) %>%
        summarise(count = n()) %>%
        hp_table()

      temp <- data_in %>%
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
            length(inputs$county()) == 32 &
              length(inputs$year()) == 1 &&
              inputs$year() == 2022
          ) {
            deathCountyText_126 %in% data_in$deathCountyText_126
          } else if (
            length(inputs$county()) == 31 &
              length(inputs$year()) == 1 &&
              inputs$year() == 2021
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
        mutate(
          tox_known = case_when(
            NoToxicologyAvailable != "Yes" ~ "Toxicology known",
            NoToxicologyAvailable == "Yes" ~ "Toxicology unknown"
          )
        ) %>%
        group_by(tox_known) %>%
        summarise(count = n()) %>%
        hp_table()

      comb_gt <-
        data.frame(
          state_wide = table_tox,
          select_wide = temp
        )

      comb_gt %>%
        gt() %>%
        fmt_markdown(columns = everything()) %>% #render cell contents as html
        cols_label(
          state_wide = paste(
            "CalDVRS",
            if (is_suicide) "Suicide" else "Homicide",
            "Deaths,",
            paste0(inputs$year(), collapse = ", ")
          ),
          select_wide = paste(
            "Selected",
            if (is_suicide) "Suicide" else "Homicide",
            "Deaths,",
            paste0(inputs$year(), collapse = ", ")
          )
        ) %>%
        tab_style(
          style = cell_text(color = "#F9F6EE", weight = "bold", size = "large"),
          location = cells_column_labels(columns = everything())
        ) %>%
        tab_options(
          table.width = pct(100),
          column_labels.background.color = cdph_dark_blue
        ) %>%
        opt_interactive(
          active = FALSE
        )
    })

    output$plot_tox <- renderGirafe({
      test_text(tox_data(), tox_tot_data(), toxicology, is_suicide)
    })

    return(reactive(tox_data()))
  })
}
