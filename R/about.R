about_module_ui <- function(id) {
  ns <- NS(id)
  tabPanel(
    "About",
    div(
      navlistPanel(
        id = ns("About"),
        tabPanel(
          "Methods",
          div(
            h1("Definitions"),
            class = "chart-wrapper about-text",
            tagList(
              tags$b("Participating county:"),
              " County that provided coroner/medical examiner (C/ME) and/or law enforcement (LE) reports (i.e., autopsy, investigative narrative, or toxicology reports) for CalVDRS violent death surveillance.",
              tags$br(),
              tags$br(),
              tags$b("Violent death:"),
              " NVDRS defines a violent death as a death that results from the intentional use of physical force or power, threatened or actual, against oneself, another person, or a group or community.",
              tags$br(),
              tags$br(),
              tags$b("Case abstraction or data abstraction:"),
              " The process of gathering, summarizing, coding, and entering information obtained from C/ME and LE reports into the de-identified surveillance database.",
              tags$br(),
              tags$br(),
              tags$b(
                '"Suicides in Participating Counties" or "Homicides in Participating Counties" (A):'
              ),
              tags$ul(
                tags$li(
                  "These are the total suicide or homicide deaths for which CalVDRS data is available for the year(s) selected."
                ),
                tags$li(
                  "This does not represent the total number of suicide or homicide deaths that occurred statewide, but rather those deaths in CalVDRS participating counties for which C/ME and/or LE data was received and abstracted."
                )
              ),
              tags$b(
                '"Selected Suicides in Participating Counties" or "Selected Homicides in Participating Counties" (B):'
              ),
              tags$ul(
                tags$li(
                  "These are the selected suicide or homicide deaths for which CalVDRS data is available and dashboard filters have been chosen for the year(s) selected."
                ),
                tags$li(
                  'If no data filters have been selected, this will match the number in A. "Suicides in Participating Counties" or "Homicides in Participating Counties".'
                )
              ),
              tags$b('"At least one circumstance known" (C):'),
              tags$ul(
                tags$li(
                  "Data on the circumstances tab are limited to those for which circumstances are known from the C/ME and/or LE reports provided. Not all C/ME/LE reports will have an identified or documented CalVDRS circumstance available to report."
                ),
                tags$li(
                  'Percentages on the circumstances tab are presented as a proportion of those with at least one circumstance known.'
                )
              ),
              tags$img(
                src = "cdph/MethodsImg.png",
                alt = "Screenshot of CalVDRS dashboard with Sections labled A, B, and C",
                class = "home-img"
              ),
              h1("Notes and Limitations"),
              tags$b(
                "Data presented here are not representative of all California violent deaths."
              ),
              " The data presented here summarize violent deaths in CalVDRS participating counties for which coroner/medical examiner (C/ME) and/or law enforcement (LE) reports (i.e., investigative narrative, autopsy, and/or toxicology reports) were received. Please visit the ",
              tags$a(
                "EpiCenter",
                href = "https://skylab4.cdph.ca.gov/epicenter/",
                target = "_blank"
              ),
              " for data on all California injury deaths, including suicide and homicide deaths.",
              tags$br(),
              tags$br(),
              tags$b("CalVDRS participation varies year to year."),
              " Not all California counties participate in CalVDRS and, for some counties, participation is not in consecutive years. Additionally, participating counties may not provide reports for all violent deaths in their county due to active criminal investigations or other barriers. Please see map on the homepage to see participating counties by year or use County of Death filter to see the list of participating counties.",
              tags$br(),
              tags$br(),
              tags$b("Circumstance data:"),
              " Among deaths for which reports are received, not all will have a contributing circumstance in their C/ME and or LE reports. A specific circumstance may have either not been identified, questioned, or documented in the available reports. Percentages are presented as a proportion of those where at least one circumstance is known. The number of suicide (or homicide) deaths with at least one circumstance known, as well as the number with no known circumstances, are presented for both the CalVDRS suicide (or homicide) deaths and the Selected CalVDRS suicide (or homicide) deaths.",
              tags$br(),
              tags$br(),
              tags$b("Sex:"),
              " CalVDRS data on victims’ sex primarily reflects the sex provided on the death certificate, which is often, but not always, a victim’s biological sex or sex assigned at birth. When available and possible, CalVDRS will update this information to represent a victim’s preferred gender if it contradicts the death certificate sex. This occurs in less than 1% of CalVDRS cases as California law requires death certificates to reflect a decedent’s gender identity (“Respect After Death Act” AB 1577, 2014). In 2021, the law was expanded to provide a nonbinary option for gender identity on California death certificates (AB 439, 2021).",
              tags$br(),
              tags$br(),
              tags$b("Sexual Orientation and Gender Identity (SOGI):"),
              " Detailed sexual orientation and gender identity data is collected by CalVDRS. This data, however, is not systematically collected by all death investigators in all California counties and thus is frequently not documented in available reports. Due to frequent missing data and very low counts, sexual orientation and transgender status are not currently presented in the CalVDRS dashboard data.",
              tags$br(),
              tags$br(),
              tags$b("Asian and Pacific Islander race/ethnicity:"),
              " Per Assembly Bill (AB) 1726, The Accounting of Health and Education in Asian and Pacific Islander (API) Demographics Act, CDPH is mandated to expand the number of API groups for which information is collected and reported. The NVDRS system has been updated to include expanded groupings and more specific API race categories. The added categories will be included in CalVDRS data products as appropriate when 2024 deaths are reported."
            )
          ),
          widths = c(2, 10)
        ),
        tabPanel(
          "User Guide",
          tagList(
            div(
              class = "chart-wrapper about-text",
              tagList(
                h1("User  Guide"),
                tagList(
                  h2("Getting Started"),
                  span(
                    "The CalVDRS Dashboard currently has a few tabs where information and data are stored. The Home page provides an overview of CalVDRS and has an interactive map of participating counties. The About page has a user guide and methods section. The Deaths by Suicide page summarizes the CalVDRS suicide data. These pages can be accessed by selecting an option from the top blue panel (1-A)."
                  ),
                  tags$br(),
                  tags$figure(
                    tags$img(
                      src = "cdph/figure1.png",
                      alt = "Figure 1: Select a dashboard option.",
                      style = "max-width:500px"
                    )
                  ),
                  tags$br(),
                  tagList(
                    h2("How to choose different filters"),
                    span(
                      'Dashboard data can be filtered using the options shown in the image (Figure 2-A). Filters are organized under the categories of Year of Death, County of Death, Age Range, Method used to inflict the fatal injury, Biological sex, Race and ethnicity, Education, Marital Status, and Veteran Status. Most filters have a select all/deselect all option for ease of use. Filters will be immediately applied and tables and charts will automatically update based on filter selection. MULTIPLE YEARS: Multiple years can be selected for a single county to aggregate data. MULTIPLE COUNTIES: Multiple counties can be selected for a single year to view data regionally. To clear all filters, click on the “RESET” button at the bottom of the filter panel on the left of the page (Figure 2-B).”'
                    ),
                    tags$br(),
                    tags$figure(
                      tags$img(
                        src = "cdph/figure2.png",
                        alt = "Figure 2: Filter dashboard data",
                        style = "max-width:500px;max-height:600px"
                      )
                    )
                  ),
                  tags$br(),
                  tagList(
                    h2("Navigating the dashboard"),
                    span(
                      "Each of the data dashboards has nested tabs to summarize data. The Deaths by Suicide dashboard summarizes Circumstances, Current Mental Health Diagnoses, Fatal Injury Location, and Toxicology (Figure 3). Each tab can be clicked and data can be viewed based on the filter options selected."
                    ),
                    tags$br(),
                    tags$figure(
                      tags$img(
                        src = "cdph/figure3.png",
                        alt = "Figure 3: Nested tabs within the data dashboard",
                        style = "max-width:600px"
                      )
                    )
                  ),
                  tags$br(),
                  tagList(
                    h2("Download tab"),
                    span(
                      "Dashboard data can be downloaded by navigating to the download tab (Figure 4-A). Select the data you would like to download via the dropdown menu (Figure 4-B). The data you choose to download will be displayed in a table below the download button. Select the download button (Figure 4-C) to execute the download function. "
                    ),
                    tags$br(),
                    tags$figure(
                      tags$img(
                        src = "cdph/figure4.png",
                        alt = "Figure 4: Download dashboard data",
                        style = "max-width:600px"
                      )
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
  )
}
