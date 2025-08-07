#' @export
load_all_data <- function() {
  list(
    circ = read_csv(
      system.file(
        "extdata",
        "processed_data",
        "circumstances_counts.csv",
        package = "cdphcalvdrs"
      )
    ),
    toxicology = read_csv(
      system.file(
        "extdata",
        "processed_data",
        "toxicology_counts.csv",
        package = "cdphcalvdrs"
      )
    ),
    mental_health = read_csv(
      system.file(
        "extdata",
        "processed_data",
        "mentalhealth_counts.csv",
        package = "cdphcalvdrs"
      )
    ),
    circ2 = read_csv(
      system.file(
        "extdata",
        "processed_data",
        "circumstances_counts_homicide.csv",
        package = "cdphcalvdrs"
      )
    ),
    toxicology2 = read_csv(
      system.file(
        "extdata",
        "processed_data",
        "toxicology_counts_homicide.csv",
        package = "cdphcalvdrs"
      )
    ),
    firearms = read_csv(
      system.file(
        "extdata",
        "processed_data",
        "firearms_counts_homicide.csv",
        package = "cdphcalvdrs"
      )
    ),
    suspect = read_csv(
      system.file(
        "extdata",
        "processed_data",
        "suspect_counts_homicide.csv",
        package = "cdphcalvdrs"
      )
    ),
    # loading the map data which gets pre-generated in the ETL file
    ca_counties = read_csv(system.file(
      "extdata",
      "processed_data",
      "map_data.csv",
      package = "cdphcalvdrs"
    )),
    data_in = read_csv(
      system.file(
        "extdata",
        "processed_data",
        "data_extract.csv",
        package = "cdphcalvdrs"
      )
    ),
    data_in2 = read_csv(
      system.file(
        "extdata",
        "processed_data",
        "data_extract_homicide.csv",
        package = "cdphcalvdrs"
      )
    )
  )
}

# function to put GT tables side by side
hp_table <- function(x) {
  gt(x) %>%
    tab_style(
      style = cell_text(
        color = cdph_dark_blue,
        weight = "bold",
        size = "medium"
      ),
      locations = cells_body(columns = count)
    ) %>%
    tab_options(column_labels.hidden = TRUE) %>%
    as_raw_html() # return as html
}

# function to generate charts and put proper labels on them
test_text <- function(grp_data, t_data, grps, suicide = TRUE) {
  test <- grp_data %>%
    select_if(function(x) {
      any(is.na(grp_data))
    }) %>%
    summarise(across(everything(), function(x) sum(is.na(x))))
  if (dim(grp_data)[1] == 0) {
    girafe(
      ggobj = t_data %>%
        ggplot(
          aes(total, y = {{ grps }}),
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
          data_id = {{ grps }}
        ) +
        geom_blank() +
        geom_text_interactive(
          x = 30,
          y = 10,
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
          # axis.text.x=element_blank(),
          # axis.ticks.x=element_blank(),
          axis.text = element_text(
            color = "#000000",
            size = 12
          ),
          axis.title.y = element_blank(),
          axis.ticks.y = element_blank(),
          axis.text.y = element_text(hjust = 0),
          legend.position = c(.8, .3)
        ),
      # setting sizing options for interactive plots
      # width_svg = 8,
      # height_svg = 5,
      options = list(
        opts_selection(
          # this turns off option for selection (useless since we have only bar charts)
          type = "none"
        ),
        opts_toolbar(
          # this turns off download plot option
          saveaspng = F
        ),
        title = "Not enough data"
      )
    )
  } else if (all(is.na(grp_data$pct))) {
    girafe(
      ggobj = grp_data %>%
        ggplot(aes(
          pct,
          y = {{ grps }},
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
          data_id = {{ grps }}
        )) +
        geom_col_interactive(aes(fill = color)) +
        geom_text_interactive(
          aes(x = 2, y = {{ grps }}, label = " * "),
          color = "#000000"
        ) +
        scale_x_discrete(
          na.translate = FALSE,
          labels = function(x) {
            paste0(x, "%")
          }
        ) +
        theme_minimal() +
        theme(
          axis.title.x = element_blank(),
          panel.grid.major.y = element_blank(),
          panel.grid.minor.y = element_blank(),
          axis.text = element_text(
            color = "#000000",
            size = 10
          ),
          axis.title.y = element_blank(),
          axis.ticks.y = element_blank(),
          axis.text.y = element_text(hjust = 0),
          legend.position = c(.8, .3)
        ),
      # setting sizing options for interactive plots
      # width_svg = 8,
      # height_svg = 5,
      options = list(
        opts_selection(
          # this turns off option for selection (useless since we have only bar charts)
          type = "none"
        ),
        opts_toolbar(
          # this turns off download plot option
          saveaspng = F
        ),
        title = chart_data_to_screen_reader_title(grp_data)
      )
    )
  } else {
    return(
      girafe(
        ggobj = grp_data %>%
          ggplot(aes(
            pct,
            y = reorder({{ grps }}, pct, function(x) {
              -is.na(x)
            }),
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
            data_id = {{ grps }}
          )) +
          geom_col_interactive(fill = grp_data$color %>% unique) +
          scale_size_identity(guide = "none") +
          geom_text_interactive(
            aes(label = labels_fixed),
            hjust = -0.75,
            color = "#000000"
          ) +
          geom_text_interactive(
            data = subset(grp_data, is.na(pct)),
            aes(x = 2, y = {{ grps }}, label = " * "),
            color = "#000000"
          ) +
          scale_x_continuous(
            limits = c(
              0,
              (max(
                grp_data$pct,
                na.rm = T
              ) +
                20)
            ),
            expand = c(0, 0),
            labels = function(x) {
              paste0(x, "%")
            }
          ) +
          theme_minimal() +
          theme(
            axis.title.x = element_blank(),
            panel.grid.major.y = element_blank(),
            panel.grid.minor.y = element_blank(),
            axis.text = element_text(
              color = "#000000",
              size = 10
            ),
            axis.title.y = element_blank(),
            axis.ticks.y = element_blank(),
            axis.text.y = element_text(hjust = 0),
            legend.position = c(.8, .3)
          ),
        # setting sizing options for interactive plots
        # width_svg = 8,
        # height_svg = 5,
        options = list(
          opts_selection(
            # this turns off option for selection (useless since we have only bar charts)
            type = "none"
          ),
          opts_toolbar(
            # this turns off download plot option
            saveaspng = F
          )
        ),
        title = chart_data_to_screen_reader_title(grp_data)
      )
    )
  }
}

insert_dependencies <- function() {
  singleton(
    tags$head(
      # tags$script(src = "cdph/script.js"),
      tags$link(href = "cdph/style.css", type = "text/css", rel = "stylesheet"),
      tags$link(
        href = "flexdashboard/value-box.css",
        type = "text/css",
        rel = "stylesheet"
      ),
      tags$link(
        href = "flexdashboard/flexdashboard.min.css",
        type = "text/css",
        rel = "stylesheet"
      )
    )
  )
}

chart_data_to_screen_reader_title <- function(df) {
  df <- df %>%
    arrange(desc(pct)) %>%
    mutate(
      labels_fixed = if_else(labels_fixed == "*", "censorsed", labels_fixed)
    )
  paste0(
    map_chr(seq_len(nrow(df)), function(i) {
      paste0(
        as.character(df[[1]])[i],
        " are in  ",
        df$labels_fixed[i],
        " of cases"
      )
    }),
    collapse = " "
  )
}

# from: https://stackoverflow.com/a/12688836
round2 <- function(x, digits) {
  posneg = sign(x)
  z = abs(x) * 10^digits
  z = z + 0.5 + sqrt(.Machine$double.eps)
  z = trunc(z)
  z = z / 10^digits
  z * posneg
}
