sidebar_ui <- function(id, is_suicide = TRUE) {
  ns <- NS(id)
  sidebarPanel(
    # this generates drop down for year
    uiOutput(ns("year_input")),
    # this generates drop down for count
    uiOutput(ns("county_input")),
    actionButton(ns("SelectAll"), "Select All", class = "calvdrs_btn"),
    actionButton(ns("DeselectAll"), "Deselect All", class = "calvdrs_btn"),
    tags$br(),
    # this generates the age input
    numericRangeInput(
      inputId = ns("age"),
      label = "Age Range \n (999 = missing)",
      value = c(0, 999),
      min = 0,
      max = 999,
      step = 5,
      width = "100%"
    ),
    pickerInput(
      inputId = ns("method_fatal_injury"),
      label = "Method used to inflict the fatal injury",
      choices = method_fatal_injury,
      selected = method_fatal_injury,
      multiple = TRUE,
      options = c(
        list("style-base" = "form-control", style = ""),
        list(
          `selected-text-format` = "count",
          `count-selected-text` = "All/Multiple Selections"
        )
      ),
      choicesOpt = list(style = "color: black;")
    ),
    pickerInput(
      inputId = ns("sex"),
      label = "Sex",
      choices = sex,
      selected = sex,
      multiple = TRUE,
      options = c(
        list("style-base" = "form-control", style = ""),
        list(
          `selected-text-format` = "count",
          `count-selected-text` = "All/Multiple Selections"
        )
      ),
      choicesOpt = list(style = "color: black;")
    ),

    pickerInput(
      inputId = ns("race_ethn"),
      label = "Race and ethnicity (combined)",
      choices = race_ethnicity,
      selected = race_ethnicity,
      multiple = TRUE,
      options = c(
        list("style-base" = "form-control", style = ""),
        list(
          `selected-text-format` = "count",
          `count-selected-text` = "All/Multiple Selections"
        )
      ),
      choicesOpt = list(style = rep(("font-size: 12px;"), 8)) # choices style
    ),

    pickerInput(
      inputId = ns("education"),
      label = "Education",
      choices = education,
      selected = education,
      multiple = TRUE,
      options = c(
        list("style-base" = "form-control", style = ""),
        list(
          `selected-text-format` = "count",
          `count-selected-text` = "All/Multiple Selections"
        )
      ),
      choicesOpt = list(style = "color: black;")
    ),

    pickerInput(
      inputId = ns("marital_status"),
      label = "Marital Status",
      choices = marital_status,
      selected = marital_status,
      multiple = TRUE,
      options = c(
        list("style-base" = "form-control", style = ""),
        list(
          `selected-text-format` = "count",
          `count-selected-text` = "All/Multiple Selections"
        )
      ),
      choicesOpt = list(style = "color: black;")
    ),

    pickerInput(
      inputId = ns("veteran_status"),
      label = "Veteran Status (ever in U.S. Armed Forces)",
      choices = veteran_status,
      selected = veteran_status,
      multiple = TRUE,
      options = c(
        list("style-base" = "form-control", style = ""),
        list(
          `selected-text-format` = "count",
          `count-selected-text` = "All/Multiple Selections"
        )
      ),
      choicesOpt = list(style = "color: black;")
    ),
    # this is the reset button that clears all filters
    actionBttn(
      inputId = ns("bttn"),
      label = "Reset",
      color = "primary",
      style = "material-flat",
      block = TRUE,
      size = "md",
      class = "calvdrs_btn"
    ),
    width = 3
  )
}

sidebar_server <- function(id, county_long, max_year, firearm_trigger) {
  moduleServer(id, function(input, output, session) {
    output$year_input <- renderUI(pickerInput(
      inputId = session$ns("year"),
      label = "Year of Death",
      choices = seq(from = 2018, to = max_year, by = 1),
      selected = max_year,
      multiple = T,
      options = list("style-base" = "form-control", style = ""),
      choicesOpt = list(style = "color: black;")
    ))
    # render County select input dynamically
    # we want county multiselect to depend on year multiselect
    counties_available <- reactive({
      counties_available <- county_long %>%
        filter(year %in% input$year) %>%
        pull(county) %>%
        unique %>%
        toupper
    })
    output$county_input <- renderUI({
      if (length(input$year) > 1) {
        pickerInput(
          inputId = session$ns("county"),
          label = "County of Death",
          choices = counties_available(),
          # NULL makes more sense here
          selected = NULL,
          multiple = F,
          options = c(
            list("style-base" = "form-control", style = ""),
            list(
              #
              `live-search` = TRUE,
              `selected-text-format` = "count",
              `count-selected-text` = "{0} County(s) Chosen (out of {1})"
            )
          ),
          choicesOpt = list(style = "color: black;")
        )
      } else {
        pickerInput(
          inputId = session$ns("county"),
          label = "County of Death",
          choices = counties_available(),
          selected = counties_available(),
          multiple = T,
          options = c(
            list("style-base" = "form-control", style = ""),
            list(
              #
              `live-search` = TRUE,
              `selected-text-format` = "count",
              `count-selected-text` = "{0} County(s) Chosen (out of {1})"
            )
          ),
          choicesOpt = list(style = "color: black;")
        )
      }
    })

    observeEvent(input$bttn, {
      # updatePickerInput(session, "year", selected = seq(from = 2018, to = max_year, by = 1))
      # updatePickerInput(session, "county", selected = counties_available())
      updateNumericRangeInput(session, "age", value = c(0, 999))
      updatePickerInput(session, "sex", selected = sex)
      updatePickerInput(
        session,
        "method_fatal_injury",
        selected = method_fatal_injury
      )
      updatePickerInput(session, "race_ethn", selected = race_ethnicity)
      updatePickerInput(session, "education", selected = education)
      updatePickerInput(session, "marital_status", selected = marital_status)
      updatePickerInput(session, "veteran_status", selected = veteran_status)
    })
    observeEvent(input$SelectAll, {
      updatePickerInput(session, "county", selected = counties_available())
    })
    observeEvent(input$DeselectAll, {
      updatePickerInput(session, "county", selected = character(0))
    })
    if (!is.null(firearm_trigger)) {
      observeEvent(
        firearm_trigger(),
        {
          updatePickerInput(
            session,
            "method_fatal_injury",
            selected = "Firearm"
          )
        },
        ignoreNULL = TRUE,
        ignoreInit = TRUE
      )
    }
    return(
      list(
        year = reactive(input$year),
        county = reactive(input$county),
        sex = reactive(input$sex),
        method_fatal_injury = reactive(input$method_fatal_injury),
        age = reactive(input$age),
        race_ethn = reactive(input$race_ethn),
        education = reactive(input$education),
        marital_status = reactive(input$marital_status),
        veteran_status = reactive(input$veteran_status)
      )
    )
  })
}
