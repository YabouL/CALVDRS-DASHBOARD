# function to plot firearmtype
firearm_plot <- function(p_data, t_data, grps) {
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
        ggplot(aes(total, y = firearmtype)) +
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
            y = firearmtype,
            tooltip = paste(
              "Selected homicide deaths:",
              labels_fixed,
              "\n"
            ),
            data_id = firearmtype
          )
        ) +
        geom_col_interactive(
          size = 11
        ) +
        geom_text_interactive(
          aes(x = 2, y = firearmtype, label = "*"),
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
        # reorder function separated values of firearmtype, in this step, we take non-asterik data
        ggplot(
          aes(
            pct,
            y = firearmtype, #reorder(firearmtype, pct, function(x)-is.na(x)),
            tooltip = paste(
              "Selected homicide deaths:",
              labels_fixed,
              "\n"
            ),
            data_id = firearmtype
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
          values = color_group2,
          name = "Firearm Type Groupings"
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
          aes(x = 2, y = firearmtype, label = " * "),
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

firearms_ui <- function(id) {
  ns <- NS(id)
  uiOutput(ns("firearms_ui"))
}

firearms_server <- function(id, inputs, county_long, data_in, firearms) {
  moduleServer(id, function(input, output, session) {
    output$firearms_ui <- renderUI({
      if (
        length(inputs$method_fatal_injury()) == 1 &&
          inputs$method_fatal_injury() == "Firearm"
      ) {
        tabsetPanel(
          id = session$ns("firearm_tabset"),
          tabPanel(
            "Firearm Type",
            div(
              class = "firearm_infobox",
              h3("Firearm Type"),
              girafeOutput(
                session$ns("plot_firearm"),
                height = "100%",
                width = "auto"
              )
            )
          ),
          tabPanel(
            "Firearm Loaded",
            div(
              class = "firearm_infobox",
              div(
                h3("Firearm Loaded"),
                wellPanel(
                  style = "background: #edeae5",
                  gt_output(session$ns("firearmgt2"))
                ),
                girafeOutput(
                  session$ns("plot_firearm2"),
                  height = "100%",
                  width = "auto"
                )
              )
            )
          ),
          tabPanel(
            'Firearm Locked',
            div(
              class = "firearm_infobox",
              div(
                h3("Firearm Locked"),
                wellPanel(
                  style = "background: #edeae5",
                  gt_output(session$ns("firearmgt3"))
                ),
                girafeOutput(
                  session$ns("plot_firearm3"),
                  height = "100%",
                  width = "auto"
                )
              )
            )
          ),
          tabPanel(
            "Firearm Owner",
            div(
              class = "firearm_infobox",
              div(
                h3("Firearm Owner"),
                wellPanel(
                  style = "background: #edeae5",
                  gt_output(session$ns("firearmgt4"))
                ),
                girafeOutput(
                  session$ns("plot_firearm4"),
                  height = "100%",
                  width = "auto"
                )
              )
            )
          ),
          tabPanel(
            "Firearm Stolen",
            div(
              class = "firearm_infobox",
              div(
                h3("Firearm Stolen"),
                wellPanel(
                  style = "background: #edeae5",
                  gt_output(session$ns("firearmgt5"))
                ),
                girafeOutput(
                  session$ns("plot_firearm5"),
                  height = "100%",
                  width = "auto"
                )
              )
            )
          )
        )
      } else {
        div(
          class = "firearms_warning",
          h3("Method of fatal injury must be firearm to view firearm tab."),
          actionButton(
            # no namespacing because this action is global
            "only_firearms",
            "Filter to firearms only",
            class = "calvdrs_btn"
          )
        )
      }
    })
    # this creates the data for toxicology tab
    firearm_tot_data <- reactive({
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
            method_fatal_injury == "Firearm"
          ) %>%
          pull(DeathDate_year)
      )

      t_data <- firearms %>%
        filter(
          DeathDate_year %in% inputs$year(),
          # deathCountyText_126 %in% counties_available
        ) %>%
        group_by(firearmtype) %>%
        summarise(count = sum(count, na.rm = T)) %>%
        mutate(
          firearmtype = as.factor(firearmtype),
          groups = case_when(
            firearmtype %in%
              c("Rifle", "Shotgun", "Handgun", "Other", "UnknownFirearm") ~
              "Firearm Type",
            firearmtype %in% c("UnknownLoaded", "Loaded", "Unloaded") ~
              "Firearm Loaded",
            firearmtype %in% c("UnknownLocked", "Locked", "Unlocked") ~
              "Firearm Locked and Stored",
            firearmtype %in%
              c(
                "UnknownOwner",
                "OtherOwner",
                "Parent",
                "Friend",
                "Spouse",
                "Stranger",
                "OtherFamily",
                "Shooter"
              ) ~
              "Firearm Owner",
            firearmtype %in% c("UnknownStolen", "Stolen", "NotStolen") ~
              "Firearm Stolen"
          )
        ) %>%
        filter(!str_detect(firearmtype, "Unknown")) %>%
        group_by(groups) %>%
        mutate(
          pct = count / sum(count) * 100,
          pct = case_when(
            pct < 1 ~ round(pct, 2),
            pct >= 1 ~ round(pct, 0)
          ),
          firearmtype = reorder(firearmtype, pct),
          totals_fixed = case_when(
            !is.na(pct & pct == 0) ~ "0%",
            !is.na(pct) & pct >= 1 ~ paste(pct, "%"),
            !is.na(pct) & pct < 1 ~ "< 1%",
            is.na(pct) ~ "*"
          )
        ) %>%
        arrange(firearmtype) %>%
        filter(
          !is.na(firearmtype)
        ) %>%
        rename(total = pct)
    })

    firearm_data <- reactive({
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
            method_fatal_injury == "Firearm",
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

      t_data <- firearm_tot_data()

      p_data <- firearms %>%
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
        group_by(firearmtype) %>%
        summarise(count = sum(count, na.rm = T)) %>%
        mutate(
          firearmtype = as.factor(firearmtype),
          groups = case_when(
            firearmtype %in%
              c("Rifle", "Shotgun", "Handgun", "UnknownFirearm") ~
              "Firearm Type",
            firearmtype %in% c("UnknownLoaded", "Loaded", "Unloaded") ~
              "Firearm Loaded",
            firearmtype %in% c("UnknownLocked", "Locked", "Unlocked") ~
              "Firearm Locked and Stored",
            firearmtype %in%
              c(
                "UnknownOwner",
                "OtherOwner",
                "Parent",
                "Friend",
                "Spouse",
                "Stranger",
                "OtherFamily",
                "Shooter"
              ) ~
              "Firearm Owner",
            firearmtype %in% c("UnknownStolen", "Stolen", "NotStolen") ~
              "Firearm Stolen"
          )
        ) %>%
        group_by(groups) %>%
        filter(
          !str_detect(
            firearmtype,
            "UnknownLoaded|UnknownLocked|UnknownOwner|UnknownStolen"
          )
        ) %>%
        mutate(
          pct = count / sum(count) * 100,
          pct = case_when(
            pct < 1 ~ round(pct, 2),
            pct >= 1 ~ round(pct, 0)
          ),
          labels_fixed = case_when(
            !is.na(pct) & pct == 0 ~ "0%",
            !is.na(pct) & pct >= 1 ~ paste(pct, "%"),
            !is.na(pct) & pct < 1 ~ "< 1%",
            is.na(pct) ~ "*"
          )
        ) %>%
        ungroup %>%
        mutate(
          firearmtype = reorder(
            firearmtype,
            pct + (100 * as.integer(as.factor(groups)))
          ),
        ) %>%
        # ungroup %>%
        arrange(groups, firearmtype) %>%
        filter(
          !is.na(firearmtype)
        ) %>%
        mutate(
          total = "0%",
          totals_fixed = "0%"
        )

      return(p_data)
    })

    output$firearmgt2 <- render_gt({
      counties_available <- county_long %>%
        filter(year %in% inputs$year()) %>%
        count(county, name = "n") %>%
        filter(n == length(inputs$year())) %>%
        pull(county) %>%
        toupper
      table_circ <- firearms %>%
        filter(
          DeathDate_year %in% inputs$year(),
          method_fatal_injury %in% inputs$method_fatal_injury(),
          # deathCountyText_126 %in% counties_available
        ) %>%
        mutate(
          circ_known = case_when(
            firearmtype %in% c("Loaded", "Unloaded") ~
              "Firearm Loaded/Unloaded Known",
            firearmtype == "UnknownLoaded" ~ "Firearm Loaded/Unloaded Unknown"
          )
        ) %>%
        filter(!is.na(circ_known)) %>%
        group_by(circ_known) %>%
        summarise(count = sum(count, na.rm = T)) %>%
        hp_table()
      req(inputs$year())
      temp <- firearms %>%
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
        mutate(
          circ_known = case_when(
            firearmtype %in% c("Loaded", "Unloaded") ~
              "Firearm Loaded/Unloaded Known",
            firearmtype == "UnknownLoaded" ~ "Firearm Loaded/Unloaded Unknown"
          )
        ) %>%
        filter(!is.na(circ_known)) %>%
        group_by(circ_known) %>%
        summarise(count = sum(count, na.rm = T)) %>%
        hp_table()

      comb_gt <-
        data.frame(
          # state_wide = table_circ,
          select_wide = temp
        )

      comb_gt %>%
        gt() %>%
        fmt_markdown(columns = everything()) %>% #render cell contents as html
        cols_label(
          # state_wide = paste("CalVDRS Homicide Deaths,", paste0(inputs$year(), collapse = ", ")),
          select_wide = paste(
            "Selected Homicide Deaths,",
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

    output$firearmgt3 <- render_gt({
      counties_available <- county_long %>%
        filter(year %in% inputs$year()) %>%
        count(county, name = "n") %>%
        filter(n == length(inputs$year())) %>%
        pull(county) %>%
        toupper
      table_circ <- firearms %>%
        filter(
          DeathDate_year %in% inputs$year(),
          method_fatal_injury %in% inputs$method_fatal_injury(),
          # deathCountyText_126 %in% counties_available
        ) %>%
        mutate(
          circ_known = case_when(
            firearmtype %in% c("Locked", "Unlocked") ~
              "Gun Locked/Unlocked Known",
            firearmtype == "UnknownLocked" ~ "Gun Locked/Unlocked Unknown"
          )
        ) %>%
        filter(!is.na(circ_known)) %>%
        group_by(circ_known) %>%
        summarise(count = sum(count, na.rm = T)) %>%
        hp_table()
      req(inputs$year())
      temp <- firearms %>%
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
            length(inputs$county()) == 32 &
              length(inputs$year()) == 1 &&
              inputs$year() == 2022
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
            firearmtype %in% c("Locked", "Unlocked") ~
              "Gun Locked/Unlocked Known",
            firearmtype == "UnknownLocked" ~ "Gun Locked/Unlocked Unknown"
          )
        ) %>%
        filter(!is.na(circ_known)) %>%
        group_by(circ_known) %>%
        summarise(count = sum(count, na.rm = T)) %>%
        hp_table()

      comb_gt <-
        data.frame(
          # state_wide = table_circ,
          select_wide = temp
        )

      comb_gt %>%
        gt() %>%
        fmt_markdown(columns = everything()) %>% #render cell contents as html
        cols_label(
          # state_wide = paste("CalVDRS Homicide Deaths,", paste0(inputs$year(), collapse = ", ")),
          select_wide = paste(
            "Selected Homicide Deaths,",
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

    output$firearmgt4 <- render_gt({
      counties_available <- county_long %>%
        filter(year %in% inputs$year()) %>%
        count(county, name = "n") %>%
        filter(n == length(inputs$year())) %>%
        pull(county) %>%
        toupper
      table_circ <- firearms %>%
        filter(
          DeathDate_year %in% inputs$year(),
          method_fatal_injury %in% inputs$method_fatal_injury(),
          # deathCountyText_126 %in% counties_available
        ) %>%
        mutate(
          circ_known = case_when(
            firearmtype %in%
              c(
                "Parent",
                "Shooter",
                "OtherOwner",
                "Friend",
                "Stranger",
                "Spouse",
                "OtherFamily"
              ) ~
              "Firearm Owner Known",
            firearmtype == "UnknownOwner" ~ "Firearm Owner Unknown"
          )
        ) %>%
        filter(!is.na(circ_known)) %>%
        group_by(circ_known) %>%
        summarise(count = sum(count, na.rm = T)) %>%
        hp_table()
      req(inputs$year())
      temp <- firearms %>%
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
            firearmtype %in%
              c(
                "Parent",
                "Shooter",
                "OtherOwner",
                "Friend",
                "Stranger",
                "Spouse",
                "OtherFamily"
              ) ~
              "Firearm Owner Known",
            firearmtype == "UnknownOwner" ~ "Firearm Owner Unknown"
          )
        ) %>%
        filter(!is.na(circ_known)) %>%
        group_by(circ_known) %>%
        summarise(count = sum(count, na.rm = T)) %>%
        hp_table()

      comb_gt <-
        data.frame(
          # state_wide = table_circ,
          select_wide = temp
        )

      comb_gt %>%
        gt() %>%
        fmt_markdown(columns = everything()) %>% #render cell contents as html
        cols_label(
          # state_wide = paste("CalVDRS Homicide Deaths,", paste0(inputs$year(), collapse = ", ")),
          select_wide = paste(
            "Selected Homicide Deaths,",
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

    output$firearmgt5 <- render_gt({
      counties_available <- county_long %>%
        filter(year %in% inputs$year()) %>%
        count(county, name = "n") %>%
        filter(n == length(inputs$year())) %>%
        pull(county) %>%
        toupper
      table_circ <- firearms %>%
        filter(
          DeathDate_year %in% inputs$year(),
          method_fatal_injury %in% inputs$method_fatal_injury(),
          # deathCountyText_126 %in% counties_available
        ) %>%
        mutate(
          circ_known = case_when(
            firearmtype %in% c("Stolen", "NotStolen") ~
              "Firearm Stolen Status Known",
            firearmtype == "UnknownStolen" ~ "Firearm Stolen Status Unknown"
          )
        ) %>%
        filter(!is.na(circ_known)) %>%
        group_by(circ_known) %>%
        summarise(count = sum(count, na.rm = T)) %>%
        hp_table()
      req(inputs$year())
      temp <- firearms %>%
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
            firearmtype %in% c("Stolen", "NotStolen") ~
              "Firearm Stolen Status Known",
            firearmtype == "UnknownStolen" ~ "Firearm Stolen Status Unknown"
          )
        ) %>%
        filter(!is.na(circ_known)) %>%
        group_by(circ_known) %>%
        summarise(count = sum(count, na.rm = T)) %>%
        hp_table()

      comb_gt <-
        data.frame(
          # state_wide = table_circ,
          select_wide = temp
        )

      comb_gt %>%
        gt() %>%
        fmt_markdown(columns = everything()) %>% #render cell contents as html
        cols_label(
          # state_wide = paste("CalVDRS Homicide Deaths,", paste0(inputs$year(), collapse = ", ")),
          select_wide = paste(
            "Selected Homicide Deaths,",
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

    output$plot_firearm <- renderGirafe({
      firearm_plot(
        firearm_data() %>%
          filter(groups == "Firearm Type") %>%
          mutate(
            firearmtype = if_else(
              firearmtype == "UnknownFirearm",
              "Unknown Type",
              firearmtype
            )
          ),
        firearm_tot_data() %>%
          filter(groups == "Firearm Type") %>%
          mutate(
            firearmtype = if_else(
              firearmtype == "UnknownFirearm",
              "Unknown Type",
              firearmtype
            )
          ),
        firearms
      ) #,
    })
    output$plot_firearm2 <- renderGirafe({
      firearm_plot(
        firearm_data() %>% filter(groups == "Firearm Loaded"),
        firearm_tot_data() %>% filter(groups == "Firearm Loaded"),
        firearms
      ) #,
    })
    output$plot_firearm3 <- renderGirafe({
      firearm_plot(
        firearm_data() %>% filter(groups == "Firearm Locked and Stored"),
        firearm_tot_data() %>% filter(groups == "Firearm Locked and Stored"),
        firearms
      )
    })
    output$plot_firearm4 <- renderGirafe({
      firearm_plot(
        firearm_data() %>%
          filter(groups == "Firearm Owner") %>%
          mutate(
            firearmtype = case_when(
              firearmtype == "OtherOwner" ~ "Other",
              firearmtype == "OtherFamily" ~ "Other family member",
              T ~ firearmtype
            )
          ),
        firearm_tot_data() %>%
          filter(groups == "Firearm Owner") %>%
          mutate(
            firearmtype = case_when(
              firearmtype == "OtherOwner" ~ "Other",
              firearmtype == "OtherFamily" ~ "Other family member",
              T ~ firearmtype
            )
          ),
        firearms
      )
    })
    output$plot_firearm5 <- renderGirafe({
      firearm_plot(
        firearm_data() %>%
          filter(groups == "Firearm Stolen") %>%
          mutate(
            firearmtype = case_when(
              firearmtype == "NotStolen" ~ "Not Stolen",
              T ~ firearmtype
            )
          ),
        firearm_tot_data() %>%
          filter(groups == "Firearm Stolen") %>%
          mutate(
            firearmtype = case_when(
              firearmtype == "NotStolen" ~ "Not Stolen",
              T ~ firearmtype
            )
          ),
        firearms
      )
    })
    ### TODO FIX
    observeEvent(inputs$only_firearms, {
      updatePickerInput(session, "method_fatal_injury2", selected = "Firearm")
    })
    return(reactive(firearm_data()))
  })
}
