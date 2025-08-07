mh_ui <- function(id) {
  ns <- NS(id)
  fillCol(
    flex = c(2, 4),
    height = 600,
    wellPanel(style = "background: #edeae5", gt_output(ns("mh"))),
    div(
      style = 'height:120%; overflow-y: scroll',
      girafeOutput(ns("plot_mh"), height = "100%", width = "auto")
    )
  )
}

mh_server <- function(id, inputs, county_long, data_in, mental_health) {
  moduleServer(id, function(input, output, session) {
    # this prepares the data for current mental health diagnosis tab
    mh_tot_data <- reactive({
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
            MentalHealthProblem_c == "Yes",
            # deathCountyText_126 %in% counties_available
          ) %>%
          pull(DeathDate_year)
      )

      t_data <- mental_health %>%
        filter(
          DeathDate_year %in% inputs$year(),
          deathCountyText_126 %in% counties_available
        ) %>%
        group_by(mental_health) %>%
        summarise(count = sum(count, na.rm = T)) %>%
        mutate(
          mental_health = case_when(
            mental_health == "mental_health1" ~ "Anxiety Disorder",
            mental_health == "mental_health2" ~ "ADD or hyperactivity disorder",
            mental_health == "mental_health3" ~ "Autism Spectrum",
            mental_health == "mental_health4" ~ "Bipolar disorder",
            mental_health == "mental_health5" ~ "Depression",
            mental_health == "mental_health6" ~
              "Dementia (e.g. Alzheimer’s disease,\nLewy Body Dementia)",
            mental_health == "mental_health7" ~ "Fetal Alcohol Syndrome",
            mental_health == "mental_health8" ~ "Obsessive-compulsive disorder",
            mental_health == "mental_health9" ~
              "Post-traumatic stress disorder",
            mental_health == "mental_health10" ~ "Schizophrenia",
            mental_health == "mental_health11" ~ "Eating disorder",
            mental_health == "mental_health12" ~ "Other diagnosis",
            mental_health == "mental_health13" ~ "Unknown diagnosis",
            mental_health == "mental_health14" ~ "Down Syndrome"
          )
        ) %>%
        mutate(
          mental_health = as.factor(mental_health),
          pct = count / denominator_circ * 100,
          pct = case_when(pct < 1 ~ round(pct, 2), pct >= 1 ~ round(pct, 0)),
          pct = ifelse(count < 11, NA, pct),
          count = ifelse(count < 11, NA, count),
          mental_health = reorder(mental_health, pct),
          totals_fixed = case_when(
            !is.na(pct) & pct >= 1 ~ paste(pct, "%"),
            !is.na(pct) &
              pct < 1 ~
              "< 1%",
            is.na(pct) ~ "*"
          )
        ) %>%
        arrange(mental_health) %>%
        filter(!is.na(mental_health)) %>%
        rename(total = pct)
    })

    mh_data <- reactive({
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
            MentalHealthProblem_c == "Yes",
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

      t_data <- mh_tot_data()

      p_data <- mental_health %>%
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
        group_by(mental_health) %>%
        summarise(count = sum(count, na.rm = T)) %>%
        mutate(
          mental_health = case_when(
            mental_health == "mental_health1" ~ "Anxiety Disorder",
            mental_health == "mental_health2" ~ "ADD or hyperactivity disorder",
            mental_health == "mental_health3" ~ "Autism Spectrum",
            mental_health == "mental_health4" ~ "Bipolar disorder",
            mental_health == "mental_health5" ~ "Depression",
            mental_health == "mental_health6" ~
              "Dementia (e.g. Alzheimer’s disease,\nLewy Body Dementia)",
            mental_health == "mental_health7" ~ "Fetal Alcohol Syndrome",
            mental_health == "mental_health8" ~ "Obsessive-compulsive disorder",
            mental_health == "mental_health9" ~
              "Post-traumatic stress disorder",
            mental_health == "mental_health10" ~ "Schizophrenia",
            mental_health == "mental_health11" ~ "Eating disorder",
            mental_health == "mental_health12" ~ "Other diagnosis",
            mental_health == "mental_health13" ~ "Unknown diagnosis",
            mental_health == "mental_health14" ~ "Down Syndrome"
          )
        ) %>%
        mutate(
          mental_health = as.factor(mental_health),
          pct = count / denominator_circ * 100,
          pct = case_when(pct < 1 ~ round(pct, 2), pct >= 1 ~ round(pct, 0)),
          count = ifelse(count < 11, NA, count),
          pct = ifelse(count < 11, NULL, pct),
          mental_health = reorder(mental_health, pct),
          labels_fixed = case_when(
            !is.na(pct) & pct >= 1 ~ paste(pct, "%"),
            !is.na(pct) &
              pct < 1 ~
              "< 1%",
            is.na(pct) ~ "*"
          ),
          color = cdph_orange2
        ) %>%
        arrange(mental_health) %>%
        filter(!is.na(mental_health)) %>%
        left_join(
          t_data %>%
            select(mental_health, total, totals_fixed)
        )
    })

    # this generates the table at the top of the plot
    output$mh <- render_gt({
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
      table_circ <- data_in %>%
        filter(DeathDate_year %in% inputs$year()) %>%
        mutate(
          circ_known = case_when(
            MentalHealthProblem_c == "Yes" ~
              "At least one mental health diagnosis",
            MentalHealthProblem_c == "No, Not Available, Unknown" ~
              "No known mental health diagnoses"
          )
        ) %>%
        group_by(circ_known) %>%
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
          circ_known = case_when(
            MentalHealthProblem_c == "Yes" ~
              "At least one mental health diagnosis",
            MentalHealthProblem_c == "No, Not Available, Unknown" ~
              "No known mental health diagnoses"
          )
        ) %>%
        group_by(circ_known) %>%
        summarise(count = n()) %>%
        print %>%
        hp_table()

      comb_gt <-
        data.frame(state_wide = table_circ, select_wide = temp)

      comb_gt %>%
        gt() %>%
        fmt_markdown(columns = everything()) %>% #render cell contents as html
        cols_label(
          state_wide = paste(
            "CalVDRS Suicide Deaths,",
            paste0(inputs$year(), collapse = ", ")
          ),
          select_wide = paste(
            "Selected Suicide Deaths,",
            paste0(inputs$year(), collapse = ", ")
          )
        ) %>%
        tab_style(
          style = cell_text(
            color = "#F9F6EE",
            weight = "bold",
            size = "large"
          ),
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

    # this puts the plot on the screen as before
    output$plot_mh <- renderGirafe({
      test_text(mh_data(), mh_tot_data(), mental_health)
    })

    return(reactive(mh_data()))
  })
}
