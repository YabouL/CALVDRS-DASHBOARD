# function to plot suspect
suspect_plot <- function(p_data, t_data, grps) {
  # test is created to check on main data file "p_data" for missingness.
  # Missing data implies less than 11 count thuse asterisk is forced on plot, however, if all columns have low values,
  # this needs to done manually and is captured in last step of this function
  test <- p_data %>%
    select_if(function(x) any(is.na(p_data))) %>%
    summarise(across(where(~ any(is.na(.))), ~ sum(is.na(.))))

  # this is testing again for missingness in columns to ensure plot is generated correctly
  test_missing <- p_data %>%
    summarise_all(~ all(is.na(pct))) %>%
    dplyr::select(pct)

  # since changes can be done to p_data, x_data is a placeholder
  x_data <- p_data

  # this if checks if there are no rows, which means very low count of data (Colusa county has 2 people)
  # thus it puts "Not enough data" and a blank ggplot instead of real plot
  if (dim(p_data)[1] == 0) {
    girafe(
      ggobj = t_data %>%
        ggplot(aes(total, y = suspect)) +
        geom_blank() +
        geom_text_interactive(
          x = 30,
          y = 15,
          size = 10,
          label = "Not Enough Data",
          color = "red",
          angle = 45
        ) +
        theme_minimal() +
        theme(
          axis.title.x = element_blank(),
          panel.grid.major.y = element_blank(),
          panel.grid.minor.y = element_blank(),
          axis.text = element_text(color = "#000000", size = 12),
          axis.title.y = element_blank(),
          axis.ticks.y = element_blank(),
          axis.text.y = element_text(hjust = 0),
          legend.position = "none",
        ),
      width_svg = 8,
      height_svg = 5,
      options = list(
        opts_selection(type = "none"),
        opts_toolbar(saveaspng = F)
      ),
      title = "Not enough data to display chart."
    )
  } else if (test_missing == T) {
    # we check for all missing and ensure that only asterisk are assigned to each circumstance
    girafe(
      ggobj = p_data %>%
        ggplot(
          aes(
            pct,
            y = suspect,
            tooltip = paste(
              "Selected homicide deaths:",
              labels_fixed,
              "\n",
              "CalVDRS homicide deaths:",
              totals_fixed
            ),
            data_id = suspect
          )
        ) +
        geom_col_interactive(
          size = 11
        ) +
        geom_text_interactive(
          aes(x = 2, y = suspect, label = "*"),
          # size controls height of indicator bar
          size = 8,
          color = "#000000"
        ) +
        scale_x_discrete(na.translate = FALSE, labels = function(x) {
          paste0(x, "%")
        }) +
        theme_minimal() +
        theme(
          axis.title.x = element_blank(),
          panel.grid.major.y = element_blank(),
          panel.grid.minor.y = element_blank(),
          axis.text = element_text(color = "#000000", size = 12),
          axis.title.y = element_blank(),
          axis.ticks.y = element_blank(),
          axis.text.y = element_text(hjust = 0),
          legend.position = "none",
          aspect.ratio = 1
        ),
      width_svg = 8,
      height_svg = 5,
      options = list(
        opts_selection(type = "none"),
        opts_toolbar(saveaspng = F)
      ),
      title = table_data_to_screen_reader_title(p_data)
    )
  } else {
    # if(length(test) > 0) {
    # this is for when all data make sense and regular plot is generated
    girafe(
      ggobj = x_data %>%
        # reorder function separated values of suspect, in this step, we take non-asterik data
        ggplot(
          aes(
            pct,
            y = reorder(suspect, pct, function(x) -is.na(x)),
            tooltip = paste(
              "Selected homicide deaths:",
              labels_fixed,
              "\n",
              "CalVDRS homicide deaths:",
              totals_fixed
            ),
            data_id = suspect
          )
        ) +
        # generate bar chart with grouping
        geom_col_interactive(
          aes(fill = groups),
          width = 0.8,
          position = position_dodge2(width = 0.8, preserve = "single")
        ) +
        scale_size_identity(guide = "none") +
        # assign proper color to each group
        scale_fill_manual_interactive(
          values = color_group3,
          name = "Suspect Groupings"
        ) +
        # this controls labeling of bars
        geom_text_interactive(
          aes(label = labels_fixed),
          hjust = -0.75,
          color = "#000000"
        ) +
        # this controls labeling of asterisks
        geom_text_interactive(
          data = subset(p_data, is.na(pct)),
          aes(x = 2, y = suspect, label = " * "),
          color = "#000000"
        ) +
        # this controls how wide the plot should be. It looks at the pct column and adds a 15 point buffer
        scale_x_continuous(
          limits = c(0, (max(p_data$pct, na.rm = T) + 20)),
          expand = c(0, 0),
          labels = function(x) paste0(x, "%")
        ) +
        theme_minimal() +
        theme(
          # legend.position = "none",
          axis.title.x = element_blank(),
          panel.grid.major.y = element_blank(),
          panel.grid.minor.y = element_blank(),
          axis.text = element_text(color = "#000000", size = 12),
          axis.title.y = element_blank(),
          axis.ticks.y = element_blank(),
          axis.text.y = element_text(hjust = 0),
          legend.position = "none"
        ),
      width_svg = 8,
      height_svg = 5,
      options = list(
        opts_selection(type = "none"),
        opts_toolbar(saveaspng = F)
      ),
      title = table_data_to_screen_reader_title(p_data)
    )
  }
}

# function to plot suspect
suspect_plot2 <- function(p_data) {
  # test is created to check on main data file "p_data" for missingness.
  # Missing data implies less than 11 count thuse asterisk is forced on plot, however, if all columns have low values,
  # this needs to done manually and is captured in last step of this function
  test <- p_data %>%
    select_if(function(x) any(is.na(p_data))) %>%
    summarise(across(where(~ any(is.na(.))), ~ sum(is.na(.))))

  # this is testing again for missingness in columns to ensure plot is generated correctly
  test_missing <- p_data %>%
    summarise_all(~ all(is.na(pct))) %>%
    dplyr::select(pct)

  # since changes can be done to p_data, x_data is a placeholder
  x_data <- p_data

  # this if checks if there are no rows, which means very low count of data (Colusa county has 2 people)
  # thus it puts "Not enough data" and a blank ggplot instead of real plot
  if (dim(p_data)[1] == 0) {
    girafe(
      ggobj = p_data %>%
        ggplot(aes(total, y = VictimRelationshipToSuspect)) +
        geom_blank() +
        geom_text_interactive(
          x = 30,
          y = 15,
          size = 10,
          label = "Not Enough Data",
          color = "red",
          angle = 45
        ) +
        theme_minimal() +
        theme(
          axis.title.x = element_blank(),
          panel.grid.major.y = element_blank(),
          panel.grid.minor.y = element_blank(),
          axis.text = element_text(color = "#000000", size = 12),
          axis.title.y = element_blank(),
          axis.ticks.y = element_blank(),
          axis.text.y = element_text(hjust = 0),
          legend.position = "none",
        ),
      width_svg = 8,
      height_svg = 5,
      options = list(
        opts_selection(type = "none"),
        opts_toolbar(saveaspng = F)
      ),
      title = "Not enough data to display chart."
    )
  } else if (test_missing == T) {
    # we check for all missing and ensure that only asterisk are assigned to each circumstance
    girafe(
      ggobj = p_data %>%
        ggplot(
          aes(
            pct,
            y = VictimRelationshipToSuspect,
            tooltip = paste(
              "Selected homicide deaths:",
              labels_fixed,
              "\n",
              "CalVDRS homicide deaths:",
              totals_fixed
            ),
            data_id = VictimRelationshipToSuspect
          )
        ) +
        geom_col_interactive(
          size = 11
        ) +
        geom_text_interactive(
          aes(x = 2, y = VictimRelationshipToSuspect, label = "*"),
          # size controls height of indicator bar
          size = 8,
          color = "#000000"
        ) +
        scale_x_discrete(na.translate = FALSE, labels = function(x) {
          paste0(x, "%")
        }) +
        theme_minimal() +
        theme(
          axis.title.x = element_blank(),
          panel.grid.major.y = element_blank(),
          panel.grid.minor.y = element_blank(),
          axis.text = element_text(color = "#000000", size = 12),
          axis.title.y = element_blank(),
          axis.ticks.y = element_blank(),
          axis.text.y = element_text(hjust = 0),
          legend.position = "none",
          aspect.ratio = 1
        ),
      width_svg = 8,
      height_svg = 5,
      options = list(
        opts_selection(type = "none"),
        opts_toolbar(saveaspng = F)
      ),
      title = table_data_to_screen_reader_title(p_data)
    )
  } else {
    # if(length(test) > 0) {
    # this is for when all data make sense and regular plot is generated
    girafe(
      ggobj = x_data %>%
        # reorder function separated values of suspect, in this step, we take non-asterik data
        ggplot(
          aes(
            pct,
            y = reorder(VictimRelationshipToSuspect, pct, function(x) {
              -is.na(x)
            }),
            tooltip = paste(
              "Selected homicide deaths:",
              labels_fixed,
              "\n",
              "CalVDRS homicide deaths:",
              totals_fixed
            ),
            data_id = VictimRelationshipToSuspect
          )
        ) +
        # generate bar chart with grouping
        geom_col_interactive(
          aes(fill = groups),
          width = 0.8,
          position = position_dodge2(width = 0.8, preserve = "single")
        ) +
        scale_size_identity(guide = "none") +
        # assign proper color to each group
        scale_fill_manual_interactive(
          values = color_group3,
          name = "Suspect Groupings"
        ) +
        # this controls labeling of bars
        geom_text_interactive(
          aes(label = labels_fixed),
          hjust = -0.75,
          color = "#000000"
        ) +
        # this controls labeling of asterisks
        geom_text_interactive(
          data = subset(p_data, is.na(pct)),
          aes(x = 2, y = VictimRelationshipToSuspect, label = " * "),
          color = "#000000"
        ) +
        # this controls how wide the plot should be. It looks at the pct column and adds a 15 point buffer
        scale_x_continuous(
          limits = c(0, (max(p_data$pct, na.rm = T) + 20)),
          expand = c(0, 0),
          labels = function(x) paste0(x, "%")
        ) +
        theme_minimal() +
        theme(
          # legend.position = "none",
          axis.title.x = element_blank(),
          panel.grid.major.y = element_blank(),
          panel.grid.minor.y = element_blank(),
          axis.text = element_text(color = "#000000", size = 12),
          axis.title.y = element_blank(),
          axis.ticks.y = element_blank(),
          axis.text.y = element_text(hjust = 0),
          legend.position = "none"
        ),
      width_svg = 8,
      height_svg = 5,
      options = list(
        opts_selection(type = "none"),
        opts_toolbar(saveaspng = F)
      ),
      title = chart_data_to_screen_reader_title(p_data)
    )
  }
}

suspect_ui <- function(id) {
  ns <- NS(id)

  tabsetPanel(
    id = ns("suspect_tabset"),
    tabPanel(
      "Suspect Relationship to Victim",
      div(
        class = "firearm_infobox",
        #  style = 'overflow-y: scroll',

        h3("Suspect Relationship to Victim"),
        girafeOutput(ns("plot_suspect2"), height = "100%", width = "auto")
      )
    ),
    tabPanel(
      "Suspect Circumstances",
      div(
        class = "firearm_infobox",
        # style = 'overflow-y: scroll',
        h3("Suspect Circumstances"),
        girafeOutput(ns("plot_suspect"), height = "100%", width = "auto")
      )
    )
  )
}

suspect_server <- function(id, inputs, county_long, data_in, suspect) {
  moduleServer(id, function(input, output, session) {
    # this creates the data for toxicology tab
    suspect_tot_data <- reactive({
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
            DeathDate_year %in% inputs$year()
          ) %>%
          pull(DeathDate_year)
      )

      t_data <- suspect %>%
        mutate(
          suspect = case_when(
            suspect == "savs" ~ "Suspect was also a victim in incident",
            suspect == "sasa" ~
              "Suspect attempted suicide after death of victim",
            suspect == "scle" ~
              "Suspect had contact with law enforcement in past year",
            suspect == "scfv" ~ "Suspect was a caregiver for victim",
            suspect == "shmi" ~ "Suspect had mental illness",
            suspect == "sahs" ~ "History of abuse of victim by suspect",
            suspect == "ssus" ~ "Suspect used substances prior to incident",
            suspect == "srrs" ~
              "Suspect was released from institution in past month",
            suspect == "saus" ~ "Suspect had alcohol prior to incident"
          )
        ) %>%
        filter(
          DeathDate_year %in% inputs$year(),
          # deathCountyText_126 %in% counties_available
        ) %>%
        group_by(suspect) %>%
        summarise(count = sum(count, na.rm = T)) %>%
        mutate(
          suspect = as.factor(suspect),
          groups = case_when(
            T ~ "Suspect"
          )
        ) %>%
        # filter(!str_detect(suspect, "Unknown")) %>%
        group_by(groups) %>%
        mutate(
          pct = count / denominator_circ * 100,
          pct = case_when(
            pct < 1 ~ round(pct, 2),
            pct >= 1 ~ round(pct, 0)
          ),
          pct = ifelse(count < 11, NA, pct),
          count = ifelse(count < 11, NA, count),
          suspect = reorder(suspect, pct),
          totals_fixed = case_when(
            !is.na(pct) & pct >= 1 ~ paste(pct, "%"),
            !is.na(pct) & pct < 1 ~ "< 1%",
            is.na(pct) ~ "*"
          ),
          groups = "Circumstances"
        ) %>%
        arrange(suspect) %>%
        filter(
          !is.na(suspect)
        ) %>%
        rename(total = pct)
    })

    suspect_data <- reactive({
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
            # method_fatal_injury == "Firearm",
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
          pull(DeathDate_year)
      )

      t_data <- suspect_tot_data()

      p_data <- suspect %>%
        mutate(
          suspect = case_when(
            suspect == "savs" ~ "Suspect was also a victim in incident",
            suspect == "sasa" ~
              "Suspect attempted suicide after death of victim",
            suspect == "scle" ~
              "Suspect had contact with law enforcement in past year",
            suspect == "scfv" ~ "Suspect was a caregiver for victim",
            suspect == "shmi" ~ "Suspect had mental illness",
            suspect == "sahs" ~ "History of abuse of victim by suspect",
            suspect == "ssus" ~ "Suspect used substances prior to incident",
            suspect == "srrs" ~
              "Suspect was released from institution in past month",
            suspect == "saus" ~ "Suspect had alcohol prior to incident"
          )
        ) %>%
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
        group_by(suspect) %>%
        summarise(count = sum(count, na.rm = T)) %>%
        mutate(
          # firearmtype = case_when(
          #
          # ),
          suspect = as.factor(suspect),
          groups = case_when(
            T ~ "Suspect"
          ),
          groups = "Circumstances"
        ) %>%
        group_by(groups) %>%
        mutate(
          pct = count / denominator_circ * 100,
          pct = case_when(
            pct < 1 ~ round(pct, 2),
            pct >= 1 ~ round(pct, 0)
          ),
          pct = ifelse(count < 11, NA, pct),
          count = ifelse(count < 11, NA, count),
          suspect = reorder(suspect, pct),
          labels_fixed = case_when(
            !is.na(pct) & pct >= 1 ~ paste(pct, "%"),
            !is.na(pct) & pct < 1 ~ "< 1%",
            is.na(pct) ~ "*"
          )
        ) %>%
        ungroup %>%
        mutate(
          suspect = reorder(
            suspect,
            pct + (100 * as.integer(as.factor(groups)))
          ),
        ) %>%
        # ungroup %>%
        arrange(groups, suspect) %>%
        filter(
          !is.na(suspect)
        ) %>%
        left_join(
          t_data %>%
            select(suspect, total, totals_fixed)
        )

      return(p_data)
    })
    suspect_tot_data2 <- reactive({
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
          ) %>%
          pull(DeathDate_year)
      )

      plot_data <- data_in %>%
        filter(
          DeathDate_year %in% inputs$year(),
        ) %>%
        mutate(
          VictimRelationshipToSuspect = if_else(
            is.na(VictimRelationshipToSuspect),
            "Suspect unknown or Relationship unknown",
            VictimRelationshipToSuspect
          )
        ) %>%
        count(VictimRelationshipToSuspect, name = "count") %>%
        mutate(
          pct = count / denominator_circ * 100,
          pct = case_when(
            pct < 1 ~ round(pct, 2),
            pct >= 1 ~ round(pct, 0)
          ),
          pct = ifelse(count < 11, NA, pct),
          count = ifelse(count < 11, NA, count),
          # suspect = reorder(suspect, pct),
          labels_fixed = case_when(
            !is.na(pct) & pct >= 1 ~ paste(pct, "%"),
            !is.na(pct) & pct < 1 ~ "< 1%",
            is.na(pct) ~ "*"
          ),
          totals_fixed = case_when(
            !is.na(pct) & pct >= 1 ~ paste(pct, "%"),
            !is.na(pct) & pct < 1 ~ "< 1%",
            is.na(pct) ~ "*"
          ),
          VictimRelationshipToSuspect = reorder(
            VictimRelationshipToSuspect,
            pct
          ),
          groups = "Relationship"
        ) %>%
        rename(total = pct)
    })
    suspect_data2 <- reactive({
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
            # method_fatal_injury == "Firearm",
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
            AgeYears_c >= inputs$age()[1] & AgeYears_c <= inputs$age()[2],
            # !is.na(VictimRelationshipToSuspect)
          ) %>%
          pull(DeathDate_year)
      )
      t_data <- suspect_tot_data2()

      plot_data <- data_in %>%
        filter(
          DeathDate_year %in% inputs$year(),
          # method_fatal_injury == "Firearm",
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
          AgeYears_c >= inputs$age()[1] & AgeYears_c <= inputs$age()[2],
          # !is.na(VictimRelationshipToSuspect)
        ) %>%
        mutate(
          VictimRelationshipToSuspect = if_else(
            is.na(VictimRelationshipToSuspect),
            "Suspect unknown or Relationship unknown",
            VictimRelationshipToSuspect
          )
        ) %>%
        count(VictimRelationshipToSuspect, name = "count") %>%
        mutate(
          pct = count / denominator_circ * 100,
          pct = case_when(
            pct < 1 ~ round(pct, 2),
            pct >= 1 ~ round(pct, 0)
          ),
          pct = ifelse(count < 11, NA, pct),
          count = ifelse(count < 11, NA, count),
          # suspect = reorder(suspect, pct),
          labels_fixed = case_when(
            !is.na(pct) & pct >= 1 ~ paste(pct, "%"),
            !is.na(pct) & pct < 1 ~ "< 1%",
            is.na(pct) ~ "*"
          ),
          # totals_fixed = case_when(
          #   !is.na(pct) & pct >= 1 ~ paste(pct, "%"),
          #   !is.na(pct) & pct < 1 ~ "< 1%",
          #   is.na(pct) ~ "*"
          # ),
          VictimRelationshipToSuspect = reorder(
            VictimRelationshipToSuspect,
            pct
          ),
          groups = "Relationship"
        ) %>%
        left_join(
          t_data %>%
            select(VictimRelationshipToSuspect, total, totals_fixed)
        )
    })

    output$plot_suspect <- renderGirafe({
      suspect_plot(
        suspect_data(),
        suspect_tot_data(),
        suspect
      )
    })
    output$plot_suspect2 <- renderGirafe({
      suspect_plot2(suspect_data2())
    })
    return(list(reactive(suspect_data()), reactive(suspect_data2())))
  })
}
