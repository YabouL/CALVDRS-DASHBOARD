# function to plot circumstances
circ_plot <- function(
  p_data,
  t_data,
  grps,
  suicide = TRUE,
  legend_height = .5,
  legend_width = .8
) {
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

  # handle multiline legend
  p_data <- p_data %>%
    mutate(
      groups = case_when(
        groups == "Mental Health and Substance Use" ~
          "Mental Health and\nSubstance Use",
        T ~ groups
      )
    )
  # since changes can be done to p_data, x_data is a placeholder
  x_data <- p_data

  group_levels <- factor(
    if (!suicide) {
      c(
        "Mental Health and\nSubstance Use",
        "Life Stressors",
        "Homicide-Related"
      )
    } else {
      c("Mental Health and\nSubstance Use", "Life Stressors", "Suicide-Related")
    },
    if (!suicide) {
      c(
        "Mental Health and\nSubstance Use",
        "Life Stressors",
        "Homicide-Related"
      )
    } else {
      c("Mental Health and\nSubstance Use", "Life Stressors", "Suicide-Related")
    }
  )
  color_group <- color_group[levels(group_levels)]
  scale_pattern <- c(
    `Life Stressors` = 'stripe',
    `Mental Health and\nSubstance Use` = 'stripe',
    `Homicide-Related` = "none",
    `Suicide-Related` = "none"
  )[levels(group_levels)]
  scale_angle <- c(
    `Life Stressors` = 45,
    `Mental Health and\nSubstance Use` = -45,
    `Homicide-Related` = 0,
    `Suicide-Related` = 0
  )[levels(group_levels)]
  scale_density <- c(
    `Life Stressors` = .1,
    `Mental Health and\nSubstance Use` = .1,
    `Homicide-Related` = 1,
    `Suicide-Related` = 1
  )[levels(group_levels)]
  # this if checks if there are no rows, which means very low count of data (Colusa county has 2 people)
  # thus it puts "Not enough data" and a blank ggplot instead of real plot
  if (dim(p_data)[1] == 0) {
    girafe(
      ggobj = t_data %>%
        ggplot(aes(total, y = circumstances)) +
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
          legend.position = c(legend_width, legend_height),
          legend.text.align = 0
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
        mutate(groups = factor(groups, levels = group_levels)) %>%
        ggplot(
          aes(
            pct,
            y = reorder(
              reorder(circumstances, 4 - as.integer(groups)),
              pct,
              function(x) -is.na(x)
            ),
            tooltip = paste(
              "Selected ",
              ifelse(suicide, "suicide", "homicide"),
              " deaths:",
              labels_fixed,
              "\n",
              "CalVDRS ",
              ifelse(suicide, "suicide", "homicide"),
              " deaths:",
              totals_fixed
            ),
            data_id = circumstances,
            pattern = groups,
            fill = groups,
            pattern_angle = groups,
            pattern_density = groups
          )
        ) +
        geom_col_interactive(
          size = 11
        ) +
        geom_col_pattern(
          pattern_key_scale_factor = .45,
          pattern_fill = "black",
          pattern_size = .001
        ) +
        scale_pattern_manual(values = scale_pattern) +
        scale_pattern_angle_manual(values = scale_angle) +
        scale_pattern_density_manual(values = scale_density) +
        # scale_pattern_spacing_discrete(
        #   range = c(0, .1)
        # ) +
        geom_text_interactive(
          aes(x = 2, y = circumstances, label = "*"),
          # size controls height of indicator bar
          size = 8,
          color = "#000000"
        ) +
        scale_x_discrete(na.translate = FALSE, labels = function(x) {
          paste0(x, "%")
        }) +
        # scale_pattern_spacing_manual(values = c(.1, .05, .1, .1)) +
        theme_minimal() +
        theme(
          axis.title.x = element_blank(),
          panel.grid.major.y = element_blank(),
          panel.grid.minor.y = element_blank(),
          axis.text = element_text(color = "#000000", size = 12),
          axis.title.y = element_blank(),
          axis.ticks.y = element_blank(),
          axis.text.y = element_text(hjust = 0),
          legend.position = c(legend_width, legend_height),
          legend.text.align = 0,
          aspect.ratio = 1
        ) +
        labs(
          fill = "Circumstance Groupings",
          pattern = "Circumstance Groupings",
          pattern_angle = "Circumstance Groupings",
          pattern_density = "Circumstance Groupings"
        ),
      width_svg = 8,
      height_svg = 5,
      options = list(
        opts_selection(type = "none"),
        opts_toolbar(saveaspng = F)
      ),
      title = table_data_to_screen_reader_title(p_data)
    )
  } else if (length(test) > 0) {
    # this is for when all data make sense and regular plot is generated
    girafe(
      ggobj = x_data %>%
        mutate(groups = factor(groups, levels = group_levels)) %>%
        # reorder function separated values of circumstances, in this step, we take non-asterik data
        ggplot(
          aes(
            pct,
            y = reorder(
              reorder(circumstances, 4 - as.integer(groups)),
              pct,
              function(x) -is.na(x)
            ),
            tooltip = paste(
              "Selected ",
              ifelse(suicide, "suicide", "homicide"),
              " deaths:",
              labels_fixed,
              "\n",
              "CalVDRS ",
              ifelse(suicide, "suicide", "homicide"),
              " deaths:",
              totals_fixed
            ),
            data_id = circumstances,
            fill = groups,
            pattern = groups,
            pattern_angle = groups,
            pattern_density = groups
          )
        ) +
        # scale_pattern_type_discrete(choices = gridpattern::names_polygon_tiling) +
        # generate bar chart with grouping
        geom_col_interactive(
          # aes(fill = groups),
          width = 0.8,
          position = position_dodge2(width = 0.8, preserve = "single")
        ) +
        geom_col_pattern(
          pattern_key_scale_factor = .45,
          pattern_fill = "black",
          pattern_size = .001
        ) +
        scale_pattern_manual(values = scale_pattern) +
        scale_pattern_angle_manual(values = scale_angle) +
        scale_pattern_density_manual(values = scale_density) +
        # scale_pattern_spacing_manual(values = c(.05, .1, .05, .05)) +
        # scale_pattern_spacing_discrete(
        #   range = c(0, .1)
        # ) +
        scale_size_identity(guide = "none") +
        # assign proper color to each group
        scale_fill_manual_interactive(
          values = color_group,
          limits = group_levels,
          name = "Circumstance Groupings"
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
          aes(x = 2, y = circumstances, label = " * "),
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
          legend.text.align = 0,
          legend.position = c(legend_width, legend_height)
        ) +
        labs(
          fill = "Circumstance Groupings",
          pattern_angle = "Circumstance Groupings",
          pattern = "Circumstance Groupings",
          pattern_density = "Circumstance Groupings"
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
    # this is for when there are missing data, meaning only asterisk values
    girafe(
      ggobj = p_data %>%
        mutate(groups = factor(groups, levels = group_levels)) %>%
        ggplot(
          aes(
            x = pct,
            y = reorder(
              reorder(circumstances, 4 - as.integer(groups)),
              pct,
              function(x) -is.na(x)
            ),
            tooltip = paste(
              "Selected ",
              ifelse(suicide, "suicide", "homicide"),
              " deaths:",
              labels_fixed,
              "\n",
              "CalVDRS ",
              ifelse(suicide, "suicide", "homicide"),
              " deaths:",
              totals_fixed
            ),
            data_id = circumstances,
            fill = groups,
            pattern = groups,
            pattern_angle = groups,
            pattern_density = groups
          )
        ) +
        geom_col_interactive(
          width = 0.8,
          position = position_dodge2(width = 0.8, preserve = "single")
        ) +
        geom_col_pattern(
          pattern_fill = "black",
          pattern_size = .001,
          pattern_key_scale_factor = .45
        ) +
        scale_pattern_manual(values = scale_pattern) +
        scale_pattern_angle_manual(values = scale_angle) +
        scale_pattern_density_manual(values = scale_density) +
        scale_fill_manual_interactive(
          values = color_group,
          limits = group_levels,
          name = "Circumstance Groupings"
        ) +
        scale_size_identity(guide = "none") +
        # scale_pattern_spacing_manual(values = c(.1, .05, .1, .1)) +
        # scale_pattern_spacing_discrete(
        #   range = c(0, .1)
        # ) +
        geom_text_interactive(
          data = p_data,
          aes(label = ifelse(is.na(pct), "*", labels_fixed)),
          hjust = -1,
          size = 4,
          color = "#000000"
        ) +
        scale_x_continuous(
          limits = c(0, (max(p_data$pct, na.rm = T) + 20)),
          expand = c(0, 0),
          labels = function(x) paste0(x, "%")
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
          legend.position = c(legend_width, legend_height),
          legend.text.align = 0,
          aspect.ratio = 1
        ) +
        labs(
          fill = "Circumstance Groupings",
          pattern_angle = "Circumstance Groupings",
          pattern = "Circumstance Groupings",
          pattern_density = "Circumstance Groupings"
        ),
      width_svg = 8,
      height_svg = 4,
      options = list(
        opts_selection(type = "none"),
        opts_toolbar(saveaspng = F)
      ),
      title = table_data_to_screen_reader_title(p_data)
    )
  }
}
#' @import purrr
table_data_to_screen_reader_title <- function(df) {
  df <- df %>%
    arrange(groups) %>%
    mutate(
      labels_fixed = if_else(labels_fixed == "*", "censorsed", labels_fixed)
    )
  paste0(
    map_chr(seq_len(nrow(df)), function(i) {
      paste0(
        as.character(df[[1]])[i],
        " are in  ",
        df$labels_fixed[i],
        " of cases and is in group ",
        df$groups[i]
      )
    }),
    collapse = " "
  )
}

circumstances_ui <- function(id) {
  ns <- NS(id)

  fillCol(
    flex = c(2, 4),
    height = 600,
    wellPanel(
      style = "background: #edeae5",
      gt_output(ns(
        "circum"
      ))
    ),
    try(
      div(
        style = 'height:100%; overflow-y: scroll',
        girafeOutput(ns("plot_circ"), height = "100%")
      ),
      silent = T
    )
  )
}

circumstances_server <- function(
  id,
  inputs,
  county_long,
  data_in,
  circ,
  is_suicide
) {
  moduleServer(id, function(input, output, session) {
    # this generates the table for Total Abstracted Suicides in 2020 and Selected Population
    output$circum <- render_gt({
      # counties_available <- county_long %>%
      #   filter(year %in% inputs$year()) %>%
      #   count(county, name = "n") %>%
      #   filter(n == length(inputs$year())) %>%
      #   pull(county) %>% toupper
      table_circ <- data_in %>%
        filter(DeathDate_year %in% inputs$year()) %>%
        mutate(
          circ_known = case_when(
            CircumstancesKnown_c == "Yes" ~ "At least one circumstance known",
            CircumstancesKnown_c == "No" ~ "Circumstances unknown"
          )
        ) %>%
        group_by(circ_known) %>%
        summarise(count = n()) %>%
        hp_table()
      req(inputs$year())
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
            length(inputs$county()) == 31 &
              length(inputs$year()) == 1 &&
              inputs$year() == 2021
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
            CircumstancesKnown_c == "Yes" ~ "At least one circumstance known",
            CircumstancesKnown_c == "No" ~ "Circumstances unknown"
          )
        ) %>%
        group_by(circ_known) %>%
        summarise(count = n()) %>%
        hp_table()

      comb_gt <-
        data.frame(state_wide = table_circ, select_wide = temp)

      comb_gt %>%
        gt() %>%
        fmt_markdown(columns = everything()) %>% #render cell contents as html
        cols_label(
          state_wide = paste(
            "CalVDRS",
            if_else(is_suicide, "Suicides", "Homicides"),
            "Deaths,",
            paste0(inputs$year(), collapse = ", ")
          ),
          select_wide = paste(
            "Selected",
            if_else(is_suicide, "Suicides", "Homicides"),
            "Deaths,",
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

    tot_data <- reactive({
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
            CircumstancesKnown_c == "Yes"
          ) %>%
          pull(DeathDate_year)
      )

      t_data <- circ %>%
        filter(
          DeathDate_year %in% inputs$year(),
          if (any(inputs$year() %in% c(2018:2019))) {
            circumstances != "vkta"
          } else {
            T
          }
        ) %>%
        group_by(circumstances) %>%
        summarise(count = sum(count)) %>%
        mutate(
          circumstances = if (is_suicide) {
            case_when(
              circumstances == "dep" ~ "Current depressed mood",
              circumstances == "mhp" ~
                "Current diagnosed mental health problem",
              circumstances == "mit" ~ "Current mental health treatment",
              circumstances == "anyc" ~ "Recent or imminent crisis of any kind",
              circumstances == "hmt" ~ "Ever treated for mental health problem",
              circumstances == "sn" ~ "Left a suicide note",
              circumstances == "ipp" ~ "Contributing intimate partner problem",
              circumstances == "php" ~ "Contributing physical health problem",
              circumstances == "sid" ~ "Recently disclosed suicidal intent",
              circumstances == "ap" ~ "Problem with alcohol",
              circumstances == "sah" ~ "Previous suicide attempt",
              circumstances == "sth" ~ "History of suicidal thoughts",
              circumstances == "jp" ~ "Contributing job problem",
              circumstances == "arg" ~ "Argument preceded death",
              circumstances == "sao" ~
                "Problem with a substance other than alcohol",
              circumstances == "fp" ~ "Contributing financial problem",
              circumstances == "rpo" ~
                "Friend or acquaintance relationship problem",
              circumstances == "rclp" ~ "Contributing legal problem",
              circumstances == "lpo" ~ "Contributing civil problem",
              circumstances == "dff" ~
                "Non-suicidal death of friend or family member",
              circumstances == "fr" ~ "Family relationship problem",
              circumstances == "schp" ~ "School problem",
              circumstances == "elh" ~ "Eviction or loss of home",
              circumstances == "rsff" ~
                "Recent suicide death of family or friend",
              circumstances == "de" ~
                "Exposure to disaster (i.e. natural disaster, COVID)"
            )
          } else {
            case_when(
              # circumstances == "dep" ~ "Current depressed mood",
              circumstances == "mhp" ~
                "Current diagnosed mental health problem",
              circumstances == "mit" ~
                "Current mental health or substance use treatment",
              circumstances == "anyc" ~ "Recent or imminent crisis of any kind",
              circumstances == "hmt" ~
                "Ever treated for mental health or substance use",
              # circumstances == "sn" ~ "Left a suicide note",
              # circumstances == "ipp" ~ "Contributing intimate partner problem",
              # circumstances == "php" ~ "Contributing physical health problem",
              # circumstances == "sid" ~ "Recently disclosed suicidal intent",
              circumstances == "ap" ~ "Problem with alcohol",
              # circumstances == "sah" ~ "Previous suicide attempt",
              # circumstances == "sth" ~ "History of suicidal thoughts",
              # circumstances == "jp" ~ "Contributing job problem",
              circumstances == "arg" ~ "Argument preceded death",
              circumstances == "sao" ~
                "Problem with a substance other than alcohol",
              # circumstances == "fp" ~ "Contributing financial problem",
              circumstances == "rpo" ~ "Other relationship problem",
              # circumstances == "rclp" ~ "Contributing legal problem",
              # circumstances == "lpo" ~ "Contributing civil problem",
              # circumstances == "dff" ~ "Non-suicidal death of friend or family member",
              circumstances == "fr" ~ "Family relationship problem",
              # circumstances == "schp" ~ "School problem",
              # circumstances == "elh" ~ "Eviction or loss of home",
              # circumstances == "rsff" ~ "Recent suicide death of family or friend",
              # circumstances == "de" ~ "Exposure to disaster (i.e. natural disaster, COVID)",
              circumstances == "ipv" ~ "Intimate partner violence",
              circumstances == "sao" ~
                "Problem with a substance other than alcohol",
              circumstances == "fbtp" ~ "Physical fight (2 people)",
              circumstances == "rpo" ~ "Other relationship problem",
              circumstances == "ac" ~ "Crisis two weeks prior to death",
              circumstances == "da" ~ "Death related to neglect or abuse",
              circumstances == "ivp" ~
                "Perpetrator of violence w/in 30 days of death",
              circumstances == "ivv" ~
                "Victim of violence w/in 30 days of death",
              circumstances == "aac" ~ "History of abuse as a child",
              circumstances == "gang" ~ "Gang-related",
              circumstances == "vuw" ~
                "Victim used a weapon during the incident",
              circumstances == "drug" ~ "Drug involvement",
              circumstances == "rv" ~ "Random act of violence",
              circumstances == "jsd" ~ "Justifiable self-defense",
              circumstances == "iav" ~ "Victim was intervener assisting victim",
              circumstances == "poc" ~ "Precipitated by another serious crime",
              circumstances == "ocip" ~ "Other crime in progress",
              circumstances == "li" ~
                "Law enforcement-involved fatal encounter",
              circumstances == "dbs" ~ "Drive-by shooting",
              circumstances == "wba" ~ "Walk-up assault",
              circumstances == "brawl" ~ "Brawl (physical fight ≥3 people)",
              circumstances == "vkta" ~
                "Victim was known to authorities in the last year"
            )
          }
        ) %>%
        mutate(
          circumstances = as.factor(circumstances),
          pct = count / denominator_circ * 100,
          pct = case_when(pct < 1 ~ round(pct, 2), pct >= 1 ~ round(pct, 0)),
          pct = ifelse(count < 11, NA, pct),
          count = ifelse(count < 11, NA, count),
          circumstances = reorder(circumstances, pct),
          totals_fixed = case_when(
            !is.na(pct) & pct >= 1 ~ paste(pct, "%"),
            !is.na(pct) &
              pct < 1 ~
              "< 1%",
            is.na(pct) ~ "*"
          )
        ) %>%
        arrange(circumstances) %>%
        filter(!is.na(circumstances)) %>%
        rename(total = pct)
    })

    circ_data <- reactive({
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
            CircumstancesKnown_c == "Yes",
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

      t_data <- tot_data()
      p_data <- circ %>%
        dplyr::filter(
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
          AgeYears_c >= inputs$age()[1] & AgeYears_c <= inputs$age()[2],
          if (any(inputs$year() %in% c(2018:2019))) {
            circumstances != "vkta"
          } else {
            T
          }
        ) %>%
        group_by(circumstances) %>%
        summarise(count = sum(count)) %>%
        mutate(
          circumstances = if (is_suicide) {
            case_when(
              circumstances == "dep" ~ "Current depressed mood",
              circumstances == "mhp" ~
                "Current diagnosed mental health problem",
              circumstances == "mit" ~ "Current mental health treatment",
              circumstances == "anyc" ~ "Recent or imminent crisis of any kind",
              circumstances == "hmt" ~ "Ever treated for mental health problem",
              circumstances == "sn" ~ "Left a suicide note",
              circumstances == "ipp" ~ "Contributing intimate partner problem",
              circumstances == "php" ~ "Contributing physical health problem",
              circumstances == "sid" ~ "Recently disclosed suicidal intent",
              circumstances == "ap" ~ "Problem with alcohol",
              circumstances == "sah" ~ "Previous suicide attempt",
              circumstances == "sth" ~ "History of suicidal thoughts",
              circumstances == "jp" ~ "Contributing job problem",
              circumstances == "arg" ~ "Argument preceded death",
              circumstances == "sao" ~
                "Problem with a substance other than alcohol",
              circumstances == "fp" ~ "Contributing financial problem",
              circumstances == "rpo" ~
                "Friend or acquaintance relationship problem",
              circumstances == "rclp" ~ "Contributing legal problem",
              circumstances == "lpo" ~ "Contributing civil problem",
              circumstances == "dff" ~
                "Non-suicidal death of friend or family member",
              circumstances == "fr" ~ "Family relationship problem",
              circumstances == "schp" ~ "School problem",
              circumstances == "elh" ~ "Eviction or loss of home",
              circumstances == "rsff" ~
                "Recent suicide death of family or friend",
              circumstances == "de" ~
                "Exposure to disaster (i.e. natural disaster, COVID)"
            )
          } else {
            case_when(
              # circumstances == "dep" ~ "Current depressed mood",
              circumstances == "mhp" ~
                "Current diagnosed mental health problem",
              circumstances == "mit" ~
                "Current mental health or substance use treatment",
              circumstances == "anyc" ~ "Recent or imminent crisis of any kind",
              circumstances == "hmt" ~
                "Ever treated for mental health or substance use",
              # circumstances == "sn" ~ "Left a suicide note",
              # circumstances == "ipp" ~ "Contributing intimate partner problem",
              # circumstances == "php" ~ "Contributing physical health problem",
              # circumstances == "sid" ~ "Recently disclosed suicidal intent",
              circumstances == "ap" ~ "Problem with alcohol",
              # circumstances == "sah" ~ "Previous suicide attempt",
              # circumstances == "sth" ~ "History of suicidal thoughts",
              # circumstances == "jp" ~ "Contributing job problem",
              circumstances == "arg" ~ "Argument preceded death",
              circumstances == "sao" ~
                "Problem with a substance other than alcohol",
              # circumstances == "fp" ~ "Contributing financial problem",
              circumstances == "rpo" ~ "Other relationship problem",
              # circumstances == "rclp" ~ "Contributing legal problem",
              # circumstances == "lpo" ~ "Contributing civil problem",
              # circumstances == "dff" ~ "Non-suicidal death of friend or family member",
              circumstances == "fr" ~ "Family relationship problem",
              # circumstances == "schp" ~ "School problem",
              # circumstances == "elh" ~ "Eviction or loss of home",
              # circumstances == "rsff" ~ "Recent suicide death of family or friend",
              # circumstances == "de" ~ "Exposure to disaster (i.e. natural disaster, COVID)",
              circumstances == "ipv" ~ "Intimate partner violence",
              circumstances == "sao" ~
                "Problem with a substance other than alcohol",
              circumstances == "fbtp" ~ "Physical fight (2 people)",
              circumstances == "rpo" ~ "Other relationship problem",
              circumstances == "ac" ~ "Crisis two weeks prior to death",
              circumstances == "da" ~ "Death related to neglect or abuse",
              circumstances == "ivp" ~
                "Perpetrator of violence w/in 30 days of death",
              circumstances == "ivv" ~
                "Victim of violence w/in 30 days of death",
              circumstances == "aac" ~ "History of abuse as a child",
              circumstances == "gang" ~ "Gang-related",
              circumstances == "vuw" ~
                "Victim used a weapon during the incident",
              circumstances == "drug" ~ "Drug involvement",
              circumstances == "rv" ~ "Random act of violence",
              circumstances == "jsd" ~ "Justifiable self-defense",
              circumstances == "iav" ~ "Victim was intervener assisting victim",
              circumstances == "poc" ~ "Precipitated by another serious crime",
              circumstances == "ocip" ~ "Other crime in progress",
              circumstances == "li" ~
                "Law enforcement-involved fatal encounter",
              circumstances == "dbs" ~ "Drive-by shooting",
              circumstances == "wba" ~ "Walk-up assault",
              circumstances == "brawl" ~ "Brawl (physical fight ≥3 people)",
              circumstances == "vkta" ~
                "Victim was known to authorities in the last year"
            )
          }
        ) %>%
        mutate(
          pct = count / denominator_circ * 100,
          pct = case_when(pct < 1 ~ round(pct, 2), pct >= 1 ~ round(pct, 0)),
          groups = case_when(
            circumstances %in%
              c(
                "Argument preceded death",
                "Contributing intimate partner problem",
                "Death of family or friend",
                "Contributing financial problem",
                "Contributing legal problem",
                "Contributing job problem",
                "Contributing physical health problem",
                "Recent or imminent crisis of any kind",
                "Contributing school problem",
                "Contributing civil problem",
                "Non-suicidal death of friend or family member",
                "Family relationship problem",
                "Eviction or loss of home",
                "School problem",
                "Exposure to disaster (i.e. natural disaster, COVID)",
                "Recent suicide death of family or friend",
                "Friend or acquaintance relationship problem",
                "Death related to neglect or abuse",
                "Intimate partner violence",
                "Other relationship problem"
              ) ~
              "Life Stressors",
            circumstances %in%
              c(
                "Left a suicide note",
                "History of suicidal thoughts",
                "Previous suicide attempt",
                "Recently disclosed suicidal intent"
              ) ~
              "Suicide-Related",
            circumstances %in%
              c(
                "Current diagnosed mental health problem",
                "Current mental health treatment",
                "Current depressed mood",
                "Ever treated for mental health problem",
                "Problem with alcohol",
                "Problem with a substance other than alcohol"
              ) ~
              "Mental Health and\nSubstance Use",
            T ~ "Homicide-Related"
          ),
          color_group = color_group[groups],
          circumstances = factor(
            circumstances,
            circumstances[order(ave(count, groups, FUN = min), count)]
          ),
          pct = ifelse(count < 11, NA, pct),
          count = ifelse(count < 11, NA, count),
          labels_fixed = case_when(
            !is.na(pct) & pct >= 1 ~ paste(pct, "%"),
            !is.na(pct) &
              pct < 1 ~
              "< 1%",
            is.na(pct) ~ "*"
          )
        ) %>%
        dplyr::filter(!is.na(circumstances)) %>%
        left_join(
          t_data %>%
            select(circumstances, total, totals_fixed)
        )
    })

    # this renders the plot based on the custom function plot and the data prepared above
    output$plot_circ <- renderGirafe({
      circ_plot(circ_data(), tot_data(), circumstances, is_suicide)
    })

    return(reactive(circ_data()))
  })
}
