# constants
# building filters based on data and data dictionary ----------------------

age_group <-
  c(
    "under 10 years old",
    "10-14",
    "15-17",
    "18-24",
    "25-34",
    "35-44",
    "45-54",
    "55-64",
    "65-74",
    "75 years and older"
  )

sex <- c("Female", "Male", "Non-Binary")

sexual_orientation <- c(
  "Gay",
  "Straight/Heterosexual",
  "Unspecified sexual minority",
  "Unknown"
)


race_ethnicity <- c(
  "American Indian/Alaska Native, non-Hispanic",
  "Asian/Pacific Islander, non-Hispanic",
  "Black or African American, non-Hispanic",
  "Hispanic",
  "Two or more races, non-Hispanic",
  "White, non-Hispanic",
  "Other/Unspecified, non-Hispanic",
  "Unknown race, non-Hispanic"
)


education <-
  c(
    "Less than high school degree",
    "High school degree or GED",
    "Associate's degree or some college",
    "Bachelor's degree and beyond",
    "Unknown"
  )

marital_status <-
  c(
    "Married",
    "Never Married",
    "Widowed",
    "Divorced or separated",
    "Unknown"
  )

veteran_status <-
  c(
    "Veteran of the Armed Forces",
    "Not a veteran",
    "Unknown"
  )

method_fatal_injury <-
  c(
    "Fall",
    "Firearm",
    "Hanging, strangulation, suffocation",
    "Poisoning",
    "Sharp Instrument",
    "Other"
  )

cdph_dark_blue <- "#002595"
cdph_purple <- "#902A92"
cdph_teal <- "#007888"
cdph_orange <- "#AE5018"
cdph_light_blue <- "#0077CF"
cdph_orange2 <- "#E2742F"
cdph_teal2 <- "#A9D3CA"
cdph_light_blue2 <- "#71BEE3"
cdph_purple2 <- "#421263"
cdph_pink <- "#DF76B8"
cdph_yellow <- "#EAAB33"
cdph_brown <- "#B56F2C"

color_group = c(
  "Mental Health and\nSubstance Use" = cdph_teal2,
  "Life Stressors" = cdph_orange2,
  "Suicide-Related" = cdph_light_blue2,
  "Homicide-Related" = cdph_purple2
)

color_group2 = c(
  "Firearm Type" = cdph_orange2,
  "Firearm Loaded" = cdph_orange2,
  "Firearm Locked and Stored" = cdph_orange2,
  "Firearm Owner" = cdph_orange2,
  "Firearm Stolen" = cdph_orange2
)

color_group3 = c(
  "Circumstances" = cdph_light_blue2,
  "Relationship" = cdph_light_blue2
)
