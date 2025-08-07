#' @import DT
download_ui <- function(id, is_suicide) {
  ns <- NS(id)
  # this displays the download button long with the download view selection
  wellPanel(
    selectInput(
      ns("tabselection"),
      "Please choose view for download",
      if (is_suicide) {
        c(
          "Circumstances" = "circumstances",
          "Current Mental Health Diagnosis" = "mental_health",
          "Fatal Injury Location" = "inj_location",
          "Toxicology" = "toxicology"
        )
      } else {
        c(
          "Circumstances" = "circumstances",
          "Fatal Injury Location" = "inj_location",
          "Suspect - Suspect Relationship to Victim" = "suspect1",
          "Suspect - Suspect Circumstances" = "suspect2",
          "Toxicology" = "toxicology",
          "Firearm Information - Firearm Type" = "firearm1",
          "Firearm Information - Firearm Loaded" = "firearm2",
          "Firearm Information - Firearm Locked" = "firearm3",
          "Firearm Information - Firearm Owner" = "firearm4",
          "Firearm Information - Firearm Stolen" = "firearm5"
        )
      }
    ),
    downloadButton(ns("downloadData")),
    dataTableOutput(ns("downloadTable"))
  )
}

download_server <- function(
  id,
  inputs,
  data_in,
  circ,
  toxicology,
  mental_health,
  fil,
  firearms = NULL,
  suspect = NULL,
  is_suicide
) {
  moduleServer(id, function(input, output, session) {
    # this generates the data view for the download button
    select_data <- reactive({
      if (input$tabselection == "circumstances") {
        out <- circ() %>%
          rename(label_names = circumstances)
      } else if (input$tabselection == "inj_location") {
        out <- fil() %>%
          rename(label_names = inj_location)
      } else if (input$tabselection == "mental_health") {
        out <- mental_health() %>%
          rename(label_names = mental_health)
      } else if (input$tabselection == "toxicology") {
        out <- toxicology() %>%
          rename(label_names = toxicology)
      } else if (input$tabselection == "suspect1") {
        out <- suspect[[2]]() %>%
          rename(label_names = VictimRelationshipToSuspect)
      } else if (input$tabselection == "suspect2") {
        out <- suspect[[1]]() %>%
          rename(label_names = suspect)
      } else if (input$tabselection == "firearm1") {
        out <- firearms() %>%
          filter(groups == "Firearm Type") %>%
          mutate(
            firearmtype = if_else(
              firearmtype == "UnknownFirearm",
              "Unknown Type",
              firearmtype
            )
          ) %>%
          rename(label_names = firearmtype)
      } else if (input$tabselection == "firearm2") {
        out <- firearms() %>%
          filter(groups == "Firearm Loaded") %>%
          mutate(
            firearmtype = if_else(
              firearmtype == "UnknownFirearm",
              "Unknown Type",
              firearmtype
            )
          ) %>%
          rename(label_names = firearmtype)
      } else if (input$tabselection == "firearm3") {
        out <- firearms() %>%
          filter(groups == "Firearm Locked and Stored") %>%
          mutate(
            firearmtype = if_else(
              firearmtype == "UnknownFirearm",
              "Unknown Type",
              firearmtype
            )
          ) %>%
          rename(label_names = firearmtype)
      } else if (input$tabselection == "firearm4") {
        out <- firearms() %>%
          filter(groups == "Firearm Owner") %>%
          mutate(
            firearmtype = if_else(
              firearmtype == "UnknownFirearm",
              "Unknown Type",
              firearmtype
            )
          ) %>%
          mutate(
            firearmtype = case_when(
              firearmtype == "OtherOwner" ~ "Other",
              firearmtype == "OtherFamily" ~ "Other family member",
              T ~ firearmtype
            )
          ) %>%
          rename(label_names = firearmtype)
      } else if (input$tabselection == "firearm5") {
        {
          out <- firearms() %>%
            filter(groups == "Firearm Stolen") %>%
            mutate(
              firearmtype = if_else(
                firearmtype == "UnknownFirearm",
                "Unknown Type",
                firearmtype
              )
            ) %>%
            mutate(
              firearmtype = case_when(
                firearmtype == "NotStolen" ~ "Not Stolen",
                T ~ firearmtype
              )
            ) %>%
            rename(label_names = firearmtype)
        } %>%
          mutate(
            labels_fixed = case_when(
              !is.na(pct) & pct >= 1 ~ paste(pct, "%"),
              !is.na(pct) & pct < 1 ~ "< 1%",
              is.na(pct) ~ "*"
            ),
            totals_fixed = case_when(
              !is.na(pct) & pct >= 1 ~ paste(pct, "%"),
              !is.na(pct) & pct < 1 ~ "< 1%",
              is.na(pct) ~ "*"
            )
          )
      }
      return(out)
    })

    # this creates the view
    output$downloadTable <- DT::renderDataTable({
      year_of_death <- inputs$year()
      county_of_death <- inputs$county()
      age_range <- inputs$age()
      method_fatal_injury <- inputs$method_fatal_injury()
      sex <- inputs$sex()
      race_ethnicity <- inputs$race_ethn()
      education <- inputs$education()
      marital_status <- inputs$marital_status()
      veteran_status <- inputs$veteran_status()

      # controls length of download file
      n <- 30

      length(year_of_death) <- n
      length(county_of_death) <- n
      length(age_range) <- n
      length(method_fatal_injury) <- n
      length(sex) <- n
      length(race_ethnicity) <- n
      length(education) <- n
      length(marital_status) <- n
      length(veteran_status) <- n

      temp_1 <-
        bind_cols(
          year_of_death = year_of_death,
          county_of_death = county_of_death,
          age_range = age_range,
          method_fatal_injury = method_fatal_injury,
          sex = sex,
          race_ethnicity = race_ethnicity,
          education = education,
          marital_status = marital_status,
          veteran_status = veteran_status
        ) %>%
        data.frame() %>%
        mutate(ID = row_number())

      temp_2 <- select_data() %>%
        as.data.frame() %>%
        mutate(ID = row_number())

      temp <- merge(
        data.frame(temp_2, row.names = NULL),
        data.frame(temp_1, row.names = NULL),
        by = 0,
        all = TRUE
      )[-1]

      temp %>%
        dplyr::select(
          label_names,
          labels_fixed,
          totals_fixed,
          year_of_death,
          county_of_death,
          age_range,
          method_fatal_injury,
          sex,
          race_ethnicity,
          education,
          marital_status,
          veteran_status
        ) %>%
        arrange(desc(label_names)) %>%
        filter_all(any_vars(!is.na(.))) %>%
        DT::datatable(
          colnames = c(
            toupper(input$tabselection),
            "Selected Population",
            "Total Population",
            "Filtered Year of Death",
            "Filtered County of Death",
            "Filtered Selected Age Range",
            "Filtered Method Fatal Injury",
            "Filtered Sex",
            "Filtered Race/Ethnicity",
            "Filtered Educational Attainment",
            "Filtered Marital Status",
            "Filtered Veteran Status"
          ),
          rownames = FALSE,
          options = list(
            dom = 'Bfrtip',
            ordering = FALSE,
            pageLength = -1,
            info = FALSE,
            scrollY = "425px",
            columnDefs = list(
              list(className = 'dt-center', targets = "_all"),
              list(visible = FALSE, targets = c(3:11))
            )
          )
        )
    })

    # the download data is generated here as is the setup for the excel workbook with seperate sheets
    filters <- reactive({
      year_of_death <- inputs$year()
      county_of_death <- inputs$county()
      age_range <- inputs$age()
      method_fatal_injury <- inputs$method_fatal_injury()
      sex <- inputs$sex()
      race_ethnicity <- inputs$race_ethn()
      education <- inputs$education()
      marital_status <- inputs$marital_status()
      veteran_status <- inputs$veteran_status()

      n <- 30

      length(year_of_death) <- n
      length(county_of_death) <- n
      length(age_range) <- n
      length(method_fatal_injury) <- n
      length(sex) <- n
      length(race_ethnicity) <- n
      length(education) <- n
      length(marital_status) <- n
      length(veteran_status) <- n

      temp_1 <-
        bind_rows(
          year_of_death = year_of_death,
          county_of_death = county_of_death,
          age_range = age_range,
          method_fatal_injury = method_fatal_injury,
          sex = sex,
          race_ethnicity = race_ethnicity,
          education = education,
          marital_status = marital_status,
          veteran_status = veteran_status
        ) %>%
        as.data.frame
    })

    # this put everything together for the download and sends it to the download button
    output$downloadData <- downloadHandler(
      filename = function() {
        paste("CalVDRS Dashboard-", inputs$year(), ".xlsx", sep = "")
      },
      content = function(file) {
        # Filter the data based on the selected year
        filtered_data <-
          select_data() %>%
          as.data.frame() %>%
          dplyr::select(label_names, labels_fixed, totals_fixed) %>%
          arrange(desc(label_names)) %>%
          dplyr::rename(
            "CalVDRS Attributes" = label_names,
            "Selected Population" = labels_fixed,
            "Total Population" = totals_fixed
          )
        home <- data.frame(
          id = c(
            paste0("CalVDRS Dashboard - ", toupper(input$tabselection)),
            paste0(""),
            paste0(""),
            paste0(""),
            paste0(""),
            paste0("* counts <11 are suppressed"),
            paste0(
              "Note: When the chart summarizes less than 30 deaths, percentages are likely to be unstable due to the small sample size. These percentages should be interpreted with caution."
            ),
            paste0(
              "Data presented here are not representative of all violent deaths. Data represent deaths that occurred in California and include both California residents and non-residents."
            ),
            paste0(
              "The data presented here summarize violent deaths for which CalVDRS received an investigative narrative, autopsy, or toxicology report."
            ),
            paste0(
              "Please use the EpiCenter (https://skylab4.cdph.ca.gov/epicenter/) to determine the total number of homicide deaths in a given group."
            ),
            paste0(""),
            paste0(""),
            paste0(""),
            paste0("Download Date: ", Sys.Date())
          )
        ) %>%
          rename(` ` = id)

        # Create a data frame with the selected year
        filter_selection <- filters() %>% as.data.frame()

        # Create a list with the filtered data and the filter selection
        list_to_save <- list(
          "Home" = home,
          "Data" = filtered_data,
          "Filter Selection" = filter_selection
        )

        # Write the list to an Excel file
        writexl::write_xlsx(list_to_save, path = file)
      }
    )
  })
}
