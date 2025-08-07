library(readxl)
library(data.table)
library(dplyr)
library(purrr)
library(readr)
library(stringr)
library(tidyr)
library(ggplot2)
if (!requireNamespace("urbnmapr")) {
  remotes::install_github("UrbanInstitute/urbnmapr")
  library(urbnmapr)
}
# Circumstances, Mental Health, Injury Location, and Toxicology extract ---
# this code generates the underlying data for the calVDRS dashboard, including
# the map on the home page
# read in the yearly files
### need to update counties file each year
counties <- read_xlsx(system.file(
  "extdata",
  "raw_data",
  "NVDRS Map Dash.xlsx",
  package = "cdphcalvdrs"
))
calvdrs18 <- read_csv(system.file(
  "extdata",
  "raw_data",
  "CalVDRS18.csv",
  package = "cdphcalvdrs"
)) %>%
  ### filter out invalid homicide incident
  filter(Sex != "Unknown")
calvdrs19 <- read_csv(system.file(
  "extdata",
  "raw_data",
  "CalVDRS19.csv",
  package = "cdphcalvdrs"
))
calvdrs20 <- read_csv(system.file(
  "extdata",
  "raw_data",
  "CalVDRS20.csv",
  package = "cdphcalvdrs"
))
calvdrs21 <- read_csv(system.file(
  "extdata",
  "raw_data",
  "CalVDRS21.csv",
  package = "cdphcalvdrs"
)) %>%
  mutate(Sex = replace_na(Sex, "Non-Binary"))
calvdrs22 <- read_csv(system.file(
  "extdata",
  "raw_data",
  "CalVDRS22.csv",
  package = "cdphcalvdrs"
)) %>%
  mutate(
    DeathDate_year = replace_na(DeathDate_year, 2022),
    Sex = replace_na(Sex, "Non-Binary"),
    RaceEthnicity_c = if_else(
      RaceEthnicity_c %in%
        c(
          "Native Hawaiian/Pacific Islander, non-Hispanic",
          "Asian, non-Hispanic"
        ),
      "Asian/Pacific Islander, non-Hispanic",
      RaceEthnicity_c
    )
  )
### add more years here

# find which variable occur in datasets 18 and 19
nm = c(
  intersect(names(calvdrs18), names(calvdrs19)),
  # and manually add any additional columns
  # from later years we want to add
  "VictimKnownToAuthorities_c"
)

# selecting only variables that are available across all data frames
# update this list with additional data when adding new years
# you shouldn't have to update anything below this
calvdrs <- list(calvdrs18, calvdrs19, calvdrs20, calvdrs21, calvdrs22) %>%
  map(function(calvdrsX) {
    calvdrsX %>%
      dplyr::select(any_of(nm))
  }) %>%
  data.table::rbindlist(fill = TRUE)

data_in <- calvdrs %>%
  mutate(AgeYears_c = ifelse(is.na(AgeYears_c), 999, AgeYears_c)) %>%
  #filtering to use only California population and those with suicide category
  filter(AbstractorDeathmanner_c == "Suicide or intentional self-harm", ) %>%
  mutate(
    WeaponType2 = ifelse(WeaponType2 == WeaponType1, NA, WeaponType2),
    WeaponType3 = ifelse(WeaponType3 == WeaponType2, NA, WeaponType3),
    WeaponType3 = ifelse(WeaponType3 == WeaponType1, NA, WeaponType3),
    # changing NA's to unknown
    SexualOrientation = ifelse(
      is.na(SexualOrientation),
      "Unknown",
      SexualOrientation
    ),
    # aligning with given grouping
    method_fatal_injury = case_when(
      WeaponType1 == "Fall" ~ "Fall",
      WeaponType1 == "Hanging, strangulation, suffocation" ~
        "Hanging, strangulation, suffocation",
      WeaponType1 == "Firearm" ~ "Firearm",
      WeaponType1 == "Poisoning" ~ "Poisoning",
      WeaponType1 == "Sharp instrument" ~ "Sharp Instrument",
      T ~ "Other"
    ),
    EducationLevel = case_when(
      EducationLevel %in%
        c("8th grade or less", "9th to 12th grade, no diploma") ~
        "Less than high school degree",
      EducationLevel == "High school graduate or GED completed" ~
        "High school degree or GED",
      EducationLevel %in%
        c("Some college credit, but no degree", "Associate's degree") ~
        "Associate's degree or some college",
      EducationLevel %in%
        c(
          "Bachelor's degree",
          "Master's degree",
          "Doctorate or Professional degree"
        ) ~
        "Bachelor's degree and beyond",
      T ~ "Unknown"
    ),
    # need to clarify
    MaritalStatus = case_when(
      MaritalStatus == "Married/Civil Union/Domestic Partnership" ~ "Married",
      MaritalStatus == "Never Married" ~ "Never Married",
      MaritalStatus == "Widowed" ~ "Widowed",
      MaritalStatus == "Single, not otherwise specified" ~ "Never Married",
      MaritalStatus == "Divorced" ~ "Divorced or separated",
      MaritalStatus ==
        "Married/Civil Union/Domestic Partnership, but separated" ~
        "Divorced or separated",
      T ~ "Unknown"
    ),
    Military = case_when(
      Military == "Yes" ~ "Veteran of the Armed Forces",
      Military == "No" ~ "Not a veteran",
      T ~ "Unknown"
    ),
    SexualOrientation = case_when(
      SexualOrientation == "Unkown" ~ "Unknown",
      SexualOrientation == "Unknown" ~ "Unknown",
      SexualOrientation == "Unspecified sexual minority" ~
        "Unspecified sexual minority",
      SexualOrientation == "Gay" ~ "Gay",
      SexualOrientation == "Straight/Heterosexual" ~ "Straight/Heterosexual"
    )
  ) %>%
  mutate(
    # building toxicology
    toxicology = case_when(
      AlcoholResult == "Present" ~ "Alcohol Present",
      OpiateResult == "Present" ~ "Opiate Present",
      MarijuanaResult == "Present" ~ "Marijuana Present",
      AntipsychoticResult == "Present" ~ "Antipsychotic",
      AnticonvulsantsResult == "Present" ~ "Anticonvulsants Present",
      CocaineResult == "Present" ~ "Cocaine Present",
      AmphetamineResult == "Present" ~ "Amphetamine Present",
      CarbonMonoxideResult == "Present" ~ "Carbon Monoxide Present",
      MuscleRelaxantResult == "Present" ~ "Muscle Relaxant Present",
      BarbituratesResult == "Present" ~ "Barbiturates Present"
    ),
    # building circumstances
    circumstances = case_when(
      DepressedMood_c == "Yes" ~ "Current depressed mood",
      MentalHealthProblem_c == "Yes" ~
        "Current diagnosed mental health problem",
      MentalIllnessTreatmentCurrnt_c == "Yes" ~
        "Current mental health treatment",
      AnyCrisis_c == "Yes" ~ "Recent or imminent crisis of any kind",
      HistoryMentalIllnessTreatmnt_c == "Yes" ~
        "Ever treated for mental health problem",
      SuicideNote_c == "Yes" ~ "Left a suicide note",
      IntimatePartnerProblem_c == "Yes" ~
        "Contributing intimate partner problem",
      PhysicalHealthProblem_c == "Yes" ~ "Contributing physical health problem",
      SuicideIntentDisclosed_c == "Yes" ~ "Recently disclosed suicidal intent",
      AlcoholProblem_c == "Yes" ~ "Problems with alcohol",
      SuicideAttemptHistory_c == "Yes" ~ "Previous suicide attempt",
      SuicideThoughtHistory_c == "Yes" ~ "History of suicidal thoughts",
      JobProblem_c == "Yes" ~ "Contributing job problem",
      Argument_c == "Yes" ~ "Argument preceded death",
      SubstanceAbuseOther_c == "Yes" ~
        "Problem with a substance other than alcohol",
      FinancialProblem_c == "Yes" ~ "Contributing financial problem",
      RelationshipProblemOther_c == "Yes" ~ "Family relationship problem",
      RecentCriminalLegalProblem_c == "Yes" ~ "Contributing legal problem",
      LegalProblemOther_c == "Yes" ~ "Contributing civil problem",
      DeathFriendOrFamilyOther_c == "Yes" ~
        "Non-suicidal death of friend or family member"
    ),
    #building Mental Health
    mental_health = case_when(
      MentalHealthDiagnosis1_c == "Anxiety disorder" |
        MentalHealthDiagnosis2_c == "Anxiety disorder" |
        MentalHealthDiagnosis3_c == "Anxiety disorder" |
        MentalHealthDiagnosis4_c == "Anxiety disorder" ~
        "Anxiety disorder",
      MentalHealthDiagnosis1_c ==
        "Attention Deficit/Hyperactivity Disorder (ADHD)" |
        MentalHealthDiagnosis2_c ==
          "Attention Deficit/Hyperactivity Disorder (ADHD)" |
        MentalHealthDiagnosis3_c ==
          "Attention Deficit/Hyperactivity Disorder (ADHD)" |
        MentalHealthDiagnosis4_c ==
          "Attention Deficit/Hyperactivity Disorder (ADHD)" ~
        "ADD or hyperactivity disorder",
      MentalHealthDiagnosis1_c ==
        "Autism Spectrum (including Asperger's Syndrome)" |
        MentalHealthDiagnosis2_c ==
          "Autism Spectrum (including Asperger's Syndrome)" |
        MentalHealthDiagnosis3_c ==
          "Autism Spectrum (including Asperger's Syndrome)" |
        MentalHealthDiagnosis4_c ==
          "Autism Spectrum (including Asperger's Syndrome)" ~
        "Autism Spectrum",
      MentalHealthDiagnosis1_c == "Bipolar disorder" |
        MentalHealthDiagnosis2_c == "Bipolar disorder" |
        MentalHealthDiagnosis3_c == "Bipolar disorder" |
        MentalHealthDiagnosis4_c == "Bipolar disorder" ~
        "Bipolar disorder",
      MentalHealthDiagnosis1_c == "Depression/dysthymia" |
        MentalHealthDiagnosis2_c == "Depression/dysthymia" |
        MentalHealthDiagnosis3_c == "Depression/dysthymia" |
        MentalHealthDiagnosis4_c == "Depression/dysthymia" ~
        "Depression",
      MentalHealthDiagnosis1_c ==
        "Dementia (e.g., Alzheimer's disease, Lewy Body Dementia)" |
        MentalHealthDiagnosis2_c ==
          "Dementia (e.g., Alzheimer's disease, Lewy Body Dementia)" |
        MentalHealthDiagnosis3_c ==
          "Dementia (e.g., Alzheimer's disease, Lewy Body Dementia)" |
        MentalHealthDiagnosis4_c ==
          "Dementia (e.g., Alzheimer's disease, Lewy Body Dementia)" ~
        "Dementia (e.g. Alzheimer’s disease, Lewy Body Dementia)",
      MentalHealthDiagnosis1_c == "Fetal Alcohol Syndrome" |
        MentalHealthDiagnosis2_c == "Fetal Alcohol Syndrome" |
        MentalHealthDiagnosis3_c == "Fetal Alcohol Syndrome" |
        MentalHealthDiagnosis4_c == "Fetal Alcohol Syndrome" ~
        "Fetal Alcohol Syndrome",
      MentalHealthDiagnosis1_c == "Obsessive-compulsive disorder" |
        MentalHealthDiagnosis2_c == "Obsessive-compulsive disorder" |
        MentalHealthDiagnosis3_c == "Obsessive-compulsive disorder" |
        MentalHealthDiagnosis4_c == "Obsessive-compulsive disorder" ~
        "Obsessive-compulsive disorder",
      MentalHealthDiagnosis1_c == "Post-traumatic stress disorder" |
        MentalHealthDiagnosis2_c == "Post-traumatic stress disorder" |
        MentalHealthDiagnosis3_c == "Post-traumatic stress disorder" |
        MentalHealthDiagnosis4_c == "Post-traumatic stress disorder" ~
        "Post-traumatic stress disorder",
      MentalHealthDiagnosis1_c == "Schizophrenia" |
        MentalHealthDiagnosis2_c == "Schizophrenia" |
        MentalHealthDiagnosis3_c == "Schizophrenia" |
        MentalHealthDiagnosis4_c == "Schizophrenia" ~
        "Schizophrenia",
      MentalHealthDiagnosis1_c == "Eating disorder" |
        MentalHealthDiagnosis2_c == "Eating disorder" |
        MentalHealthDiagnosis3_c == "Eating disorder" |
        MentalHealthDiagnosis4_c == "Eating disorder" ~
        "Eating disorder",
      MentalHealthDiagnosis1_c ==
        "Other (specify in diagnosis text), including personality disorders, etc." |
        MentalHealthDiagnosis2_c ==
          "Other (specify in diagnosis text), including personality disorders, etc." |
        MentalHealthDiagnosis3_c ==
          "Other (specify in diagnosis text), including personality disorders, etc." |
        MentalHealthDiagnosis4_c ==
          "Other (specify in diagnosis text), including personality disorders, etc." ~
        "Other diagnosis",
      MentalHealthDiagnosis1_c == "Unknown" |
        MentalHealthDiagnosis2_c == "Unknown" |
        MentalHealthDiagnosis3_c == "Unknown" |
        MentalHealthDiagnosis4_c == "Unknown" ~
        "Unknown diagnosis",
      MentalHealthDiagnosis1_c == "Down Syndrome" |
        MentalHealthDiagnosis2_c == "Down Syndrome" |
        MentalHealthDiagnosis3_c == "Down Syndrome" |
        MentalHealthDiagnosis4_c == "Down Syndrome" ~
        "Down Syndrome",
      str_detect(CME_MentalHealthDiagnosisOther, "bipolar") ~ "bipolar",
      str_detect(CME_MentalHealthDiagnosisOther, "anxiety") ~ "anxiety",
      str_detect(CME_MentalHealthDiagnosisOther, "add") |
        str_detect(CME_MentalHealthDiagnosisOther, "adhd") |
        str_detect(CME_MentalHealthDiagnosisOther, "attention deficit") |
        str_detect(CME_MentalHealthDiagnosisOther, "hyperactivity") ~
        "add",
      str_detect(CME_MentalHealthDiagnosisOther, "depression") ~ "depression",
      str_detect(CME_MentalHealthDiagnosisOther, "autism") |
        str_detect(CME_MentalHealthDiagnosisOther, "autistic") |
        str_detect(CME_MentalHealthDiagnosisOther, "asperger") ~
        "autism",
      str_detect(CME_MentalHealthDiagnosisOther, "obsessive") |
        str_detect(CME_MentalHealthDiagnosisOther, "ocd") ~
        "obsessive",
      str_detect(CME_MentalHealthDiagnosisOther, "dementia") |
        str_detect(CME_MentalHealthDiagnosisOther, "dimentia") |
        str_detect(CME_MentalHealthDiagnosisOther, "alz") ~
        "dementia",
      str_detect(CME_MentalHealthDiagnosisOther, "post traumatic") |
        str_detect(CME_MentalHealthDiagnosisOther, "ptsd") ~
        "post_traumatic",
      str_detect(CME_MentalHealthDiagnosisOther, "schizophrenia") ~
        "schizophrenia",
      str_detect(CME_MentalHealthDiagnosisOther, "unknown") |
        str_detect(CME_MentalHealthDiagnosisOther, "unkown") ~
        "unknown",
      str_detect(CME_MentalHealthDiagnosisOther, "disorder") &
        !str_detect(CME_MentalHealthDiagnosisOther, "bipolar") |
        str_detect(CME_MentalHealthDiagnosisOther, "other") ~
        "other",
      !is.na(CME_MentalHealthDiagnosisOther) ~ "other",
      str_detect(LE_MentalHealthDiagnosisOther, "bipolar") ~ "bipolar",
      str_detect(LE_MentalHealthDiagnosisOther, "anxiety") ~ "anxiety",
      str_detect(LE_MentalHealthDiagnosisOther, "add") |
        str_detect(LE_MentalHealthDiagnosisOther, "adhd") |
        str_detect(LE_MentalHealthDiagnosisOther, "attention deficit") |
        str_detect(LE_MentalHealthDiagnosisOther, "hyperactivity") ~
        "add",
      str_detect(LE_MentalHealthDiagnosisOther, "depression") ~ "depression",
      str_detect(LE_MentalHealthDiagnosisOther, "autism") |
        str_detect(LE_MentalHealthDiagnosisOther, "autistic") |
        str_detect(LE_MentalHealthDiagnosisOther, "asperger") ~
        "autism",
      str_detect(LE_MentalHealthDiagnosisOther, "obsessive") |
        str_detect(LE_MentalHealthDiagnosisOther, "ocd") ~
        "obsessive",
      str_detect(LE_MentalHealthDiagnosisOther, "dementia") |
        str_detect(LE_MentalHealthDiagnosisOther, "dimentia") |
        str_detect(LE_MentalHealthDiagnosisOther, "alz") ~
        "dementia",
      str_detect(LE_MentalHealthDiagnosisOther, "post traumatic") |
        str_detect(LE_MentalHealthDiagnosisOther, "ptsd") ~
        "post_traumatic",
      str_detect(LE_MentalHealthDiagnosisOther, "schizophrenia") ~
        "schizophrenia",
      str_detect(LE_MentalHealthDiagnosisOther, "unknown") |
        str_detect(LE_MentalHealthDiagnosisOther, "unkown") ~
        "unknown",
      str_detect(LE_MentalHealthDiagnosisOther, "disorder") &
        !str_detect(LE_MentalHealthDiagnosisOther, "bipolar") |
        str_detect(LE_MentalHealthDiagnosisOther, "other") ~
        "other",
      !is.na(LE_MentalHealthDiagnosisOther) ~ "other"
    ),
    # injury location
    inj_location = case_when(
      InjuryLocationType %in%
        c(
          "House, apartment",
          "Supervised residential facility (e.g., shelter, halfway house, group home)"
        ) ~
        "House/Apartment",
      InjuryLocationType %in%
        c("Street/road, sidewalk, alley", "Highway, freeway") ~
        "Roadway",
      InjuryLocationType %in%
        c(
          "Motor vehicle (excluding school bus, 15, and public transportation, 21)"
        ) ~
        "Motor Vehicle",
      InjuryLocationType %in%
        c(
          "Bar, nightclub",
          "Service station",
          "Liquor store",
          "Bank, credit union, ATM location",
          "Other commercial establishment (e.g., grocery store, retail outlet, laundromat)"
        ) ~
        "Retail or Commercial businesses",
      InjuryLocationType == "Office building" ~ "Office building",
      InjuryLocationType == "Parking lot/public parking garage" ~
        "Parking area",
      InjuryLocationType %in%
        c(
          "Sports or athletic area (e.g., stadium, baseball field, gymnasium, recreation center)",
          "Park, playground, public use area"
        ) ~
        "Park",
      InjuryLocationType %in%
        c(
          "Elementary school, middle school (i.e., K-8), including school dormitory, residential school",
          "High school, including school dormitory, residential school",
          "Unspecified school",
          "School bus"
        ) ~
        "School",
      InjuryLocationType ==
        "College/University, including dormitory, fraternity/sorority" ~
        "College",
      InjuryLocationType %in%
        c("Natural area (e.g., field, river, beaches, woods)") ~
        "Natural area",
      InjuryLocationType == "Farm" ~ "Farm",
      InjuryLocationType %in% c("Jail, prison, detention facility") ~
        "Jail/Prison",
      InjuryLocationType %in% c("Hotel/motel") ~ "Hotel/motel",
      InjuryLocationType == "Hospital or medical facility" ~
        "Hospital/Medical facility",
      InjuryLocationType %in%
        c(
          "Synagogue, church, temple, mosque, shrine, tabernacle, cathedral",
          "Synagogue, church, temple"
        ) ~
        "Religious Institution",
      InjuryLocationType %in% c("Bridge") ~ "Bridge",
      InjuryLocationType %in%
        c(
          "Railroad tracks (i.e., other than [21] Public transportation or station)"
        ) ~
        "Railroad tracks",
      InjuryLocationType %in%
        c(
          "Industrial or construction areas (e.g., factory, warehouse)",
          "Abandoned house, building, or warehouse",
          "Child care center, daycare, pre-school",
          "Public transportation or station (e.g., bus, train, plane, airport, depot, taxi)",
          "Cemetery, graveyard, or other burial ground",
          "Other",
          NA
        ) ~
        "Other",
      InjuryLocationType == "Unknown" ~ "Unknown"
    ),
  ) %>%
  select(
    AgeYears_c,
    SexualOrientation,
    deathCountyText_126,
    MaritalStatus,
    Sex,
    RaceEthnicity_c,
    EducationLevel,
    Military,
    WeaponType1,
    CircumstancesKnown_c,
    DeathDate_year,
    method_fatal_injury,
    circumstances,
    toxicology,
    mental_health,
    NoToxicologyAvailable,
    inj_location,
    MentalHealthProblem_c
  )

data_in2 <- calvdrs %>%
  mutate(AgeYears_c = ifelse(is.na(AgeYears_c), 999, AgeYears_c)) %>%
  #filtering to use only California population and those with homicide category
  filter(
    AbstractorDeathmanner_c %in%
      c("Homicide", "Legal intervention (by police or other authority)"),
  ) %>%
  mutate(
    WeaponType2 = ifelse(WeaponType2 == WeaponType1, NA, WeaponType2),
    WeaponType3 = ifelse(WeaponType3 == WeaponType2, NA, WeaponType3),
    WeaponType3 = ifelse(WeaponType3 == WeaponType1, NA, WeaponType3),
    # changing NA's to unknown
    SexualOrientation = ifelse(
      is.na(SexualOrientation),
      "Unknown",
      SexualOrientation
    ),
    # aligning with given grouping
    method_fatal_injury = case_when(
      WeaponType1 == "Fall" ~ "Fall",
      WeaponType1 == "Hanging, strangulation, suffocation" ~
        "Hanging, strangulation, suffocation",
      WeaponType1 == "Firearm" ~ "Firearm",
      WeaponType1 == "Poisoning" ~ "Poisoning",
      WeaponType1 == "Sharp instrument" ~ "Sharp Instrument",
      T ~ "Other"
    ),
    EducationLevel = case_when(
      EducationLevel %in%
        c("8th grade or less", "9th to 12th grade, no diploma") ~
        "Less than high school degree",
      EducationLevel == "High school graduate or GED completed" ~
        "High school degree or GED",
      EducationLevel %in%
        c("Some college credit, but no degree", "Associate's degree") ~
        "Associate's degree or some college",
      EducationLevel %in%
        c(
          "Bachelor's degree",
          "Master's degree",
          "Doctorate or Professional degree"
        ) ~
        "Bachelor's degree and beyond",
      T ~ "Unknown"
    ),
    # need to clarify
    MaritalStatus = case_when(
      MaritalStatus == "Married/Civil Union/Domestic Partnership" ~ "Married",
      MaritalStatus == "Never Married" ~ "Never Married",
      MaritalStatus == "Widowed" ~ "Widowed",
      MaritalStatus == "Single, not otherwise specified" ~ "Never Married",
      MaritalStatus == "Divorced" ~ "Divorced or separated",
      MaritalStatus ==
        "Married/Civil Union/Domestic Partnership, but separated" ~
        "Divorced or separated",
      T ~ "Unknown"
    ),
    Military = case_when(
      Military == "Yes" ~ "Veteran of the Armed Forces",
      Military == "No" ~ "Not a veteran",
      T ~ "Unknown"
    ),
    SexualOrientation = case_when(
      SexualOrientation == "Unkown" ~ "Unknown",
      SexualOrientation == "Unknown" ~ "Unknown",
      SexualOrientation == "Unspecified sexual minority" ~
        "Unspecified sexual minority",
      SexualOrientation == "Gay" ~ "Gay",
      SexualOrientation == "Straight/Heterosexual" ~ "Straight/Heterosexual"
    )
  ) %>%
  mutate(
    # building toxicology
    toxicology = case_when(
      AlcoholResult == "Present" ~ "Alcohol Present",
      OpiateResult == "Present" ~ "Opiate Present",
      MarijuanaResult == "Present" ~ "Marijuana Present",
      AntipsychoticResult == "Present" ~ "Antipsychotic",
      AnticonvulsantsResult == "Present" ~ "Anticonvulsants Present",
      CocaineResult == "Present" ~ "Cocaine Present",
      AmphetamineResult == "Present" ~ "Amphetamine Present",
      CarbonMonoxideResult == "Present" ~ "Carbon Monoxide Present",
      MuscleRelaxantResult == "Present" ~ "Muscle Relaxant Present",
      BarbituratesResult == "Present" ~ "Barbiturates Present"
    ),
    # building circumstances
    circumstances = case_when(
      DepressedMood_c == "Yes" ~ "Current depressed mood",
      MentalHealthProblem_c == "Yes" ~
        "Current diagnosed mental health problem",
      MentalIllnessTreatmentCurrnt_c == "Yes" ~
        "Current mental health treatment",
      AnyCrisis_c == "Yes" ~ "Recent or imminent crisis of any kind",
      HistoryMentalIllnessTreatmnt_c == "Yes" ~
        "Ever treated for mental health problem",
      SuicideNote_c == "Yes" ~ "Left a suicide note",
      IntimatePartnerProblem_c == "Yes" ~
        "Contributing intimate partner problem",
      PhysicalHealthProblem_c == "Yes" ~ "Contributing physical health problem",
      SuicideIntentDisclosed_c == "Yes" ~ "Recently disclosed suicidal intent",
      AlcoholProblem_c == "Yes" ~ "Problems with alcohol",
      SuicideAttemptHistory_c == "Yes" ~ "Previous suicide attempt",
      SuicideThoughtHistory_c == "Yes" ~ "History of suicidal thoughts",
      JobProblem_c == "Yes" ~ "Contributing job problem",
      Argument_c == "Yes" ~ "Argument preceded death",
      SubstanceAbuseOther_c == "Yes" ~
        "Problem with a substance other than alcohol",
      FinancialProblem_c == "Yes" ~ "Contributing financial problem",
      RelationshipProblemOther_c == "Yes" ~ "Family relationship problem",
      RecentCriminalLegalProblem_c == "Yes" ~ "Contributing legal problem",
      LegalProblemOther_c == "Yes" ~ "Contributing civil problem",
      DeathFriendOrFamilyOther_c == "Yes" ~
        "Non-suicidal death of friend or family member",
      IntimatePartnerViolence_c == "Yes" ~ "Intimate Partner Violence",
      SubstanceAbuseOther_c == "Yes" ~
        "Problem with a substance other than alcohol",
      FightBetweenTwoPeople_c == "Yes" ~ "Fight preceded death",
      RelationshipProblemOther_c == "Yes" ~ "Family relationship problem",
      AnyCrisis_c == "Yes" ~ "Crisis two weeks prior to death",
      AlcoholProblem_c == "Yes" ~ "Problem with Alcohol",
      MentalHealthProblem_c == "Yes" ~
        "Currrent diagnoses mental health problem",
      HistoryMentalIllnessTreatmnt_c == "Yes" ~
        "Ever treated for mental health problem",
      DeathAbuse_c == "Yes" ~ "Death related to abuse",
      MentalIllnessTreatmentCurrnt_c == "Yes" ~
        "Current mental health treatment",
      InterpersonalViolencePerp_c == "Yes" ~
        "Perpetrator of violence 30 days before death",
      InterpersonalViolenceVictim_c == "Yes" ~
        "Victim of violence 30 days before death",
      DepressedMood_c == "Yes" ~ "Current depressed mood",
      AbusedAsChild_c == "Yes" ~ "History of abuse as a child",
      RelationshipProblemOther_c == "Yes" ~ "Other relationship problems",
      Argument_c == "Yes" ~ "An argument or connflict led to the death",
      GangRelated_c == "Yes" ~ "Gang-related",
      VictimUsedWeapon_c == "Yes" ~ "Victim used a weapon during the incident",
      DrugInvolvement_c == "Yes" ~ "Drug involvement",
      RandomViolence_c == "Yes" ~ "Random act of violence",
      JustifiableSelfDefense_c == "Yes" ~ "Justifiable self-defense",
      IntervenerAssistingVictim_c == "Yes" ~
        "Victim was intervener assisting victim",
      PrecipitatedbyOtherCrime_c == "Yes" ~ "Precipitated by a crime",
      OtherCrimeInProgress_c == "Yes" ~ "Crime in progress during death"
    ),
    #building Mental Health
    mental_health = case_when(
      MentalHealthDiagnosis1_c == "Anxiety disorder" |
        MentalHealthDiagnosis2_c == "Anxiety disorder" |
        MentalHealthDiagnosis3_c == "Anxiety disorder" |
        MentalHealthDiagnosis4_c == "Anxiety disorder" ~
        "Anxiety disorder",
      MentalHealthDiagnosis1_c ==
        "Attention Deficit/Hyperactivity Disorder (ADHD)" |
        MentalHealthDiagnosis2_c ==
          "Attention Deficit/Hyperactivity Disorder (ADHD)" |
        MentalHealthDiagnosis3_c ==
          "Attention Deficit/Hyperactivity Disorder (ADHD)" |
        MentalHealthDiagnosis4_c ==
          "Attention Deficit/Hyperactivity Disorder (ADHD)" ~
        "ADD or hyperactivity disorder",
      MentalHealthDiagnosis1_c ==
        "Autism Spectrum (including Asperger's Syndrome)" |
        MentalHealthDiagnosis2_c ==
          "Autism Spectrum (including Asperger's Syndrome)" |
        MentalHealthDiagnosis3_c ==
          "Autism Spectrum (including Asperger's Syndrome)" |
        MentalHealthDiagnosis4_c ==
          "Autism Spectrum (including Asperger's Syndrome)" ~
        "Autism Spectrum",
      MentalHealthDiagnosis1_c == "Bipolar disorder" |
        MentalHealthDiagnosis2_c == "Bipolar disorder" |
        MentalHealthDiagnosis3_c == "Bipolar disorder" |
        MentalHealthDiagnosis4_c == "Bipolar disorder" ~
        "Bipolar disorder",
      MentalHealthDiagnosis1_c == "Depression/dysthymia" |
        MentalHealthDiagnosis2_c == "Depression/dysthymia" |
        MentalHealthDiagnosis3_c == "Depression/dysthymia" |
        MentalHealthDiagnosis4_c == "Depression/dysthymia" ~
        "Depression",
      MentalHealthDiagnosis1_c ==
        "Dementia (e.g., Alzheimer's disease,\nLewy Body Dementia)" |
        MentalHealthDiagnosis2_c ==
          "Dementia (e.g., Alzheimer's disease,\nLewy Body Dementia)" |
        MentalHealthDiagnosis3_c ==
          "Dementia (e.g., Alzheimer's disease,\nLewy Body Dementia)" |
        MentalHealthDiagnosis4_c ==
          "Dementia (e.g., Alzheimer's disease,\nLewy Body Dementia)" ~
        "Dementia (e.g. Alzheimer’s disease,\nLewy Body Dementia)",
      MentalHealthDiagnosis1_c == "Fetal Alcohol Syndrome" |
        MentalHealthDiagnosis2_c == "Fetal Alcohol Syndrome" |
        MentalHealthDiagnosis3_c == "Fetal Alcohol Syndrome" |
        MentalHealthDiagnosis4_c == "Fetal Alcohol Syndrome" ~
        "Fetal Alcohol Syndrome",
      MentalHealthDiagnosis1_c == "Obsessive-compulsive disorder" |
        MentalHealthDiagnosis2_c == "Obsessive-compulsive disorder" |
        MentalHealthDiagnosis3_c == "Obsessive-compulsive disorder" |
        MentalHealthDiagnosis4_c == "Obsessive-compulsive disorder" ~
        "Obsessive-compulsive disorder",
      MentalHealthDiagnosis1_c == "Post-traumatic stress disorder" |
        MentalHealthDiagnosis2_c == "Post-traumatic stress disorder" |
        MentalHealthDiagnosis3_c == "Post-traumatic stress disorder" |
        MentalHealthDiagnosis4_c == "Post-traumatic stress disorder" ~
        "Post-traumatic stress disorder",
      MentalHealthDiagnosis1_c == "Schizophrenia" |
        MentalHealthDiagnosis2_c == "Schizophrenia" |
        MentalHealthDiagnosis3_c == "Schizophrenia" |
        MentalHealthDiagnosis4_c == "Schizophrenia" ~
        "Schizophrenia",
      MentalHealthDiagnosis1_c == "Eating disorder" |
        MentalHealthDiagnosis2_c == "Eating disorder" |
        MentalHealthDiagnosis3_c == "Eating disorder" |
        MentalHealthDiagnosis4_c == "Eating disorder" ~
        "Eating disorder",
      MentalHealthDiagnosis1_c ==
        "Other (specify in diagnosis text), including personality disorders, etc." |
        MentalHealthDiagnosis2_c ==
          "Other (specify in diagnosis text), including personality disorders, etc." |
        MentalHealthDiagnosis3_c ==
          "Other (specify in diagnosis text), including personality disorders, etc." |
        MentalHealthDiagnosis4_c ==
          "Other (specify in diagnosis text), including personality disorders, etc." ~
        "Other diagnosis",
      MentalHealthDiagnosis1_c == "Unknown" |
        MentalHealthDiagnosis2_c == "Unknown" |
        MentalHealthDiagnosis3_c == "Unknown" |
        MentalHealthDiagnosis4_c == "Unknown" ~
        "Unknown diagnosis",
      MentalHealthDiagnosis1_c == "Down Syndrome" |
        MentalHealthDiagnosis2_c == "Down Syndrome" |
        MentalHealthDiagnosis3_c == "Down Syndrome" |
        MentalHealthDiagnosis4_c == "Down Syndrome" ~
        "Down Syndrome",
      str_detect(CME_MentalHealthDiagnosisOther, "bipolar") ~ "bipolar",
      str_detect(CME_MentalHealthDiagnosisOther, "anxiety") ~ "anxiety",
      str_detect(CME_MentalHealthDiagnosisOther, "add") |
        str_detect(CME_MentalHealthDiagnosisOther, "adhd") |
        str_detect(CME_MentalHealthDiagnosisOther, "attention deficit") |
        str_detect(CME_MentalHealthDiagnosisOther, "hyperactivity") ~
        "add",
      str_detect(CME_MentalHealthDiagnosisOther, "depression") ~ "depression",
      str_detect(CME_MentalHealthDiagnosisOther, "autism") |
        str_detect(CME_MentalHealthDiagnosisOther, "autistic") |
        str_detect(CME_MentalHealthDiagnosisOther, "asperger") ~
        "autism",
      str_detect(CME_MentalHealthDiagnosisOther, "obsessive") |
        str_detect(CME_MentalHealthDiagnosisOther, "ocd") ~
        "obsessive",
      str_detect(CME_MentalHealthDiagnosisOther, "dementia") |
        str_detect(CME_MentalHealthDiagnosisOther, "dimentia") |
        str_detect(CME_MentalHealthDiagnosisOther, "alz") ~
        "dementia",
      str_detect(CME_MentalHealthDiagnosisOther, "post traumatic") |
        str_detect(CME_MentalHealthDiagnosisOther, "ptsd") ~
        "post_traumatic",
      str_detect(CME_MentalHealthDiagnosisOther, "schizophrenia") ~
        "schizophrenia",
      str_detect(CME_MentalHealthDiagnosisOther, "unknown") |
        str_detect(CME_MentalHealthDiagnosisOther, "unkown") ~
        "unknown",
      str_detect(CME_MentalHealthDiagnosisOther, "disorder") &
        !str_detect(CME_MentalHealthDiagnosisOther, "bipolar") |
        str_detect(CME_MentalHealthDiagnosisOther, "other") ~
        "other",
      !is.na(CME_MentalHealthDiagnosisOther) ~ "other",
      str_detect(LE_MentalHealthDiagnosisOther, "bipolar") ~ "bipolar",
      str_detect(LE_MentalHealthDiagnosisOther, "anxiety") ~ "anxiety",
      str_detect(LE_MentalHealthDiagnosisOther, "add") |
        str_detect(LE_MentalHealthDiagnosisOther, "adhd") |
        str_detect(LE_MentalHealthDiagnosisOther, "attention deficit") |
        str_detect(LE_MentalHealthDiagnosisOther, "hyperactivity") ~
        "add",
      str_detect(LE_MentalHealthDiagnosisOther, "depression") ~ "depression",
      str_detect(LE_MentalHealthDiagnosisOther, "autism") |
        str_detect(LE_MentalHealthDiagnosisOther, "autistic") |
        str_detect(LE_MentalHealthDiagnosisOther, "asperger") ~
        "autism",
      str_detect(LE_MentalHealthDiagnosisOther, "obsessive") |
        str_detect(LE_MentalHealthDiagnosisOther, "ocd") ~
        "obsessive",
      str_detect(LE_MentalHealthDiagnosisOther, "dementia") |
        str_detect(LE_MentalHealthDiagnosisOther, "dimentia") |
        str_detect(LE_MentalHealthDiagnosisOther, "alz") ~
        "dementia",
      str_detect(LE_MentalHealthDiagnosisOther, "post traumatic") |
        str_detect(LE_MentalHealthDiagnosisOther, "ptsd") ~
        "post_traumatic",
      str_detect(LE_MentalHealthDiagnosisOther, "schizophrenia") ~
        "schizophrenia",
      str_detect(LE_MentalHealthDiagnosisOther, "unknown") |
        str_detect(LE_MentalHealthDiagnosisOther, "unkown") ~
        "unknown",
      str_detect(LE_MentalHealthDiagnosisOther, "disorder") &
        !str_detect(LE_MentalHealthDiagnosisOther, "bipolar") |
        str_detect(LE_MentalHealthDiagnosisOther, "other") ~
        "other",
      !is.na(LE_MentalHealthDiagnosisOther) ~ "other"
    ),
    # injury location
    inj_location = case_when(
      InjuryLocationType %in%
        c(
          "House, apartment",
          "Supervised residential facility (e.g., shelter, halfway house, group home)"
        ) ~
        "House/Apartment",
      InjuryLocationType %in%
        c("Street/road, sidewalk, alley", "Highway, freeway") ~
        "Roadway",
      InjuryLocationType %in%
        c(
          "Motor vehicle (excluding school bus, 15, and public transportation, 21)"
        ) ~
        "Motor Vehicle",
      InjuryLocationType %in%
        c(
          "Bar, nightclub",
          "Service station",
          "Liquor store",
          "Bank, credit union, ATM location",
          "Other commercial establishment (e.g., grocery store, retail outlet, laundromat)"
        ) ~
        "Retail or Commercial businesses",
      InjuryLocationType == "Office building" ~ "Office building",
      InjuryLocationType == "Parking lot/public parking garage" ~
        "Parking area",
      InjuryLocationType %in%
        c(
          "Sports or athletic area (e.g., stadium, baseball field, gymnasium, recreation center)",
          "Park, playground, public use area"
        ) ~
        "Park",
      InjuryLocationType %in%
        c(
          "Elementary school, middle school (i.e., K-8), including school dormitory, residential school",
          "High school, including school dormitory, residential school",
          "Unspecified school",
          "School bus"
        ) ~
        "School",
      InjuryLocationType ==
        "College/University, including dormitory, fraternity/sorority" ~
        "College",
      InjuryLocationType %in%
        c("Natural area (e.g., field, river, beaches, woods)") ~
        "Natural area",
      InjuryLocationType == "Farm" ~ "Farm",
      InjuryLocationType %in% c("Jail, prison, detention facility") ~
        "Jail/Prison",
      InjuryLocationType %in% c("Hotel/motel") ~ "Hotel/motel",
      InjuryLocationType == "Hospital or medical facility" ~
        "Hospital/Medical facility",
      InjuryLocationType %in%
        c(
          "Synagogue, church, temple, mosque, shrine, tabernacle, cathedral",
          "Synagogue, church, temple"
        ) ~
        "Religious Institution",
      InjuryLocationType %in% c("Bridge") ~ "Bridge",
      InjuryLocationType %in%
        c(
          "Railroad tracks (i.e., other than [21] Public transportation or station)"
        ) ~
        "Railroad tracks",
      InjuryLocationType %in%
        c(
          "Industrial or construction areas (e.g., factory, warehouse)",
          "Abandoned house, building, or warehouse",
          "Child care center, daycare, pre-school",
          "Public transportation or station (e.g., bus, train, plane, airport, depot, taxi)",
          "Cemetery, graveyard, or other burial ground",
          "Other",
          NA
        ) ~
        "Other",
      InjuryLocationType == "Unknown" ~ "Unknown"
    ),
    VictimRelationshipToSuspect = case_when(
      PrimaryVicSuspRltnshipSuspect1 %in%
        c(
          "Spouse",
          "Ex-spouse",
          "Ex-girlfriend or ex-boyfriend",
          "Girlfriend or boyfriend",
          "Girlfriend or boyfriend, unspecified whether current or ex",
          "Victim was ex-partner of suspect's current partner (e.g., woman's new boyfriend kil",
          "Victim was new partner of suspect's ex-partner (e.g., woman's ex-boyfriend killed h",
          "Victim was new partner of suspect's ex-partner (e.g., woman's ex-boyfriend killed her new boyfriend)",
          "Victim was ex-partner of suspect's current partner (e.g., woman's new boyfriend killed her ex-boyfriend)"
        ) ~
        "Victim was previous or current spouse or intimate partner of suspect",

      PrimaryVicSuspRltnshipSuspect1 %in%
        c("Acquaintance", "Friend", "Roommate (not intimate partner)") ~
        "Victim was friend or acquaintance",

      PrimaryVicSuspRltnshipSuspect1 %in%
        c(
          "Intimate partner of suspect`s parent (e.g., teenager kills his mother`s boyfriend)",
          "Babysitter (e.g., child killed by babysitter)",
          "Current/former work relationship (e.g., co-worker, employee, employer)",
          "Other person, known to victim",
          "Victim was law enforcement officer injured in the line of duty"
        ) ~
        "Victim was another type of relationship",

      PrimaryVicSuspRltnshipSuspect1 %in% c("Stranger") ~
        "Victim was a stranger",

      PrimaryVicSuspRltnshipSuspect1 %in% c("Parent", "Stepparent") ~
        "Victim was the parent of the suspect",

      PrimaryVicSuspRltnshipSuspect1 %in%
        c(
          "In-law",
          "Sibling",
          "Grandparent",
          "Other family member (e.g., cousin, uncle, etc.)"
        ) ~
        "Victim was another family member of the suspect",

      PrimaryVicSuspRltnshipSuspect1 %in% c("Stepchild", "Child") ~
        "Victim was a child of, or in custody of, the suspect",

      PrimaryVicSuspRltnshipSuspect1 %in% c("Rival gang member") ~
        "Victim was a rival gang member",

      PrimaryVicSuspRltnshipSuspect1 %in%
        c(
          "Child of suspect`s boyfriend/girlfriend (e.g., child killed by mom`s boyfriend)"
        ) ~
        "Victim was child of suspect’s intimate partner",

      PrimaryVicSuspRltnshipSuspect1 %in%
        c("Victim was injured by law enforcement officer") ~
        "Victim was injured by law enforcement",

      PrimaryVicSuspRltnshipSuspect1 %in% c("Relationship unknown") ~
        "Suspect unknown or Relationship unknown",

      T ~ NA_character_
    ),
    SexSuspect = coalesce(SexSuspect1, SexSuspect2, SexSuspect3),
    AgeSuspect = coalesce(AgeYearsSuspect1, AgeYearsSuspect2, AgeYearsSuspect3)
  ) %>%
  select(
    AgeYears_c,
    SexualOrientation,
    deathCountyText_126,
    MaritalStatus,
    Sex,
    RaceEthnicity_c,
    EducationLevel,
    Military,
    WeaponType1,
    CircumstancesKnown_c,
    DeathDate_year,
    method_fatal_injury,
    circumstances,
    toxicology,
    mental_health,
    NoToxicologyAvailable,
    inj_location,
    MentalHealthProblem_c,
    VictimRelationshipToSuspect,
    SexSuspect,
    AgeSuspect
  )


# creating dataset for Circumstances tab ----------------------------------
circ <- calvdrs %>%
  mutate(AgeYears_c = ifelse(is.na(AgeYears_c), 999, AgeYears_c)) %>%
  #filtering to use only California population and those with suicide category
  filter(
    CircumstancesKnown_c == "Yes",
    AbstractorDeathmanner_c == "Suicide or intentional self-harm"
  ) %>%
  mutate(
    WeaponType2 = ifelse(WeaponType2 == WeaponType1, NA, WeaponType2),
    WeaponType3 = ifelse(WeaponType3 == WeaponType2, NA, WeaponType3),
    WeaponType3 = ifelse(WeaponType3 == WeaponType1, NA, WeaponType3),
    # changing NA's to unknown
    SexualOrientation = ifelse(
      is.na(SexualOrientation),
      "Unknown",
      SexualOrientation
    ),
    # aligning with given grouping
    method_fatal_injury = case_when(
      WeaponType1 == "Fall" ~ "Fall",
      WeaponType1 == "Hanging, strangulation, suffocation" ~
        "Hanging, strangulation, suffocation",
      WeaponType1 == "Firearm" ~ "Firearm",
      WeaponType1 == "Poisoning" ~ "Poisoning",
      WeaponType1 == "Sharp instrument" ~ "Sharp Instrument",
      T ~ "Other"
    ),
    EducationLevel = case_when(
      EducationLevel == "8th grade or less" ~ "Less than high school degree",
      EducationLevel == "9th to 12th grade, no diploma" ~
        "Less than high school degree",
      EducationLevel == "High school graduate or GED completed" ~
        "High school degree or GED",
      EducationLevel == "Some college credit, but no degree" ~
        "Associate's degree or some college",
      EducationLevel == "Associate's degree" ~
        "Associate's degree or some college",
      EducationLevel == "Bachelor's degree" ~ "Bachelor's degree and beyond",
      EducationLevel == "Master's degree" ~ "Bachelor's degree and beyond",
      EducationLevel == "Doctorate or Professional degree" ~
        "Bachelor's degree and beyond",
      T ~ "Unknown"
    ),
    # need to clarify
    MaritalStatus = case_when(
      MaritalStatus == "Married/Civil Union/Domestic Partnership" ~ "Married",
      MaritalStatus == "Never Married" ~ "Never Married",
      MaritalStatus == "Widowed" ~ "Widowed",
      MaritalStatus == "Single, not otherwise specified" ~ "Never Married",
      MaritalStatus == "Divorced" ~ "Divorced or separated",
      MaritalStatus ==
        "Married/Civil Union/Domestic Partnership, but separated" ~
        "Divorced or separated",
      T ~ "Unknown"
    ),
    Military = case_when(
      Military == "Yes" ~ "Veteran of the Armed Forces",
      Military == "No" ~ "Not a veteran",
      T ~ "Unknown"
    ),
    SexualOrientation = case_when(
      SexualOrientation == "Unkown" ~ "Unknown",
      SexualOrientation == "Unknown" ~ "Unknown",
      SexualOrientation == "Unspecified sexual minority" ~
        "Unspecified sexual minority",
      SexualOrientation == "Gay" ~ "Gay",
      SexualOrientation == "Straight/Heterosexual" ~ "Straight/Heterosexual",
      T ~ "Unkown"
    )
  ) %>%
  mutate(
    # building circumstances
    dep = if_else(DepressedMood_c == "Yes", 1, 0),
    mhp = if_else(MentalHealthProblem_c == "Yes", 1, 0),
    mit = if_else(MentalIllnessTreatmentCurrnt_c == "Yes", 1, 0),
    anyc = if_else(AnyCrisis_c == "Yes", 1, 0),
    hmt = if_else(HistoryMentalIllnessTreatmnt_c == "Yes", 1, 0),
    sn = if_else(SuicideNote_c == "Yes", 1, 0),
    ipp = if_else(IntimatePartnerProblem_c == "Yes", 1, 0),
    php = if_else(PhysicalHealthProblem_c == "Yes", 1, 0),
    sid = if_else(SuicideIntentDisclosed_c == "Yes", 1, 0),
    ap = if_else(AlcoholProblem_c == "Yes", 1, 0),
    sah = if_else(SuicideAttemptHistory_c == "Yes", 1, 0),
    sth = if_else(SuicideThoughtHistory_c == "Yes", 1, 0),
    jp = if_else(JobProblem_c == "Yes", 1, 0),
    arg = if_else(Argument_c == "Yes", 1, 0),
    sao = if_else(SubstanceAbuseOther_c == "Yes", 1, 0),
    fp = if_else(FinancialProblem_c == "Yes", 1, 0),
    rpo = if_else(RelationshipProblemOther_c == "Yes", 1, 0),
    rclp = if_else(RecentCriminalLegalProblem_c == "Yes", 1, 0),
    lpo = if_else(LegalProblemOther_c == "Yes", 1, 0),
    dff = if_else(DeathFriendOrFamilyOther_c == "Yes", 1, 0),
    fr = if_else(FamilyRelationship_c == "Yes", 1, 0),
    schp = if_else(SchoolProblem_c == "Yes", 1, 0),
    elh = if_else(EvictionOrLossOfHome_c == "Yes", 1, 0),
    rsff = if_else(RecentSuicideFriendFamily_c == "Yes", 1, 0),
    de = if_else(DisasterExposure_c == "Yes", 1, 0)
  ) %>%
  select(
    AgeYears_c,
    SexualOrientation,
    deathCountyText_126,
    MaritalStatus,
    Sex,
    RaceEthnicity_c,
    EducationLevel,
    Military,
    WeaponType1,
    CircumstancesKnown_c,
    DeathDate_year,
    method_fatal_injury,
    MentalHealthProblem_c,
    dep:de
  ) %>%
  pivot_longer(cols = dep:de, names_to = "circumstances", values_to = "count")

circ2 <- calvdrs %>%
  mutate(AgeYears_c = ifelse(is.na(AgeYears_c), 999, AgeYears_c)) %>%
  #filtering to use only California population and those with suicide category
  filter(
    CircumstancesKnown_c == "Yes",
    AbstractorDeathmanner_c %in%
      c("Homicide", "Legal intervention (by police or other authority)")
  ) %>%
  mutate(
    WeaponType2 = ifelse(WeaponType2 == WeaponType1, NA, WeaponType2),
    WeaponType3 = ifelse(WeaponType3 == WeaponType2, NA, WeaponType3),
    WeaponType3 = ifelse(WeaponType3 == WeaponType1, NA, WeaponType3),
    # changing NA's to unknown
    SexualOrientation = ifelse(
      is.na(SexualOrientation),
      "Unknown",
      SexualOrientation
    ),
    # aligning with given grouping
    method_fatal_injury = case_when(
      WeaponType1 == "Fall" ~ "Fall",
      WeaponType1 == "Hanging, strangulation, suffocation" ~
        "Hanging, strangulation, suffocation",
      WeaponType1 == "Firearm" ~ "Firearm",
      WeaponType1 == "Poisoning" ~ "Poisoning",
      WeaponType1 == "Sharp instrument" ~ "Sharp Instrument",
      T ~ "Other"
    ),
    EducationLevel = case_when(
      EducationLevel == "8th grade or less" ~ "Less than high school degree",
      EducationLevel == "9th to 12th grade, no diploma" ~
        "Less than high school degree",
      EducationLevel == "High school graduate or GED completed" ~
        "High school degree or GED",
      EducationLevel == "Some college credit, but no degree" ~
        "Associate's degree or some college",
      EducationLevel == "Associate's degree" ~
        "Associate's degree or some college",
      EducationLevel == "Bachelor's degree" ~ "Bachelor's degree and beyond",
      EducationLevel == "Master's degree" ~ "Bachelor's degree and beyond",
      EducationLevel == "Doctorate or Professional degree" ~
        "Bachelor's degree and beyond",
      T ~ "Unknown"
    ),
    # need to clarify
    MaritalStatus = case_when(
      MaritalStatus == "Married/Civil Union/Domestic Partnership" ~ "Married",
      MaritalStatus == "Never Married" ~ "Never Married",
      MaritalStatus == "Widowed" ~ "Widowed",
      MaritalStatus == "Single, not otherwise specified" ~ "Never Married",
      MaritalStatus == "Divorced" ~ "Divorced or separated",
      MaritalStatus ==
        "Married/Civil Union/Domestic Partnership, but separated" ~
        "Divorced or separated",
      T ~ "Unknown"
    ),
    Military = case_when(
      Military == "Yes" ~ "Veteran of the Armed Forces",
      Military == "No" ~ "Not a veteran",
      T ~ "Unknown"
    ),
    SexualOrientation = case_when(
      SexualOrientation == "Unkown" ~ "Unknown",
      SexualOrientation == "Unknown" ~ "Unknown",
      SexualOrientation == "Unspecified sexual minority" ~
        "Unspecified sexual minority",
      SexualOrientation == "Gay" ~ "Gay",
      SexualOrientation == "Straight/Heterosexual" ~ "Straight/Heterosexual",
      T ~ "Unkown"
    )
  ) %>%
  mutate(
    # building circumstances
    # dep = if_else(DepressedMood_c == "Yes", 1, 0),
    mhp = if_else(MentalHealthProblem_c == "Yes", 1, 0),
    # mit = if_else(MentalIllnessTreatmentCurrnt_c == "Yes", 1, 0),
    anyc = if_else(AnyCrisis_c == "Yes", 1, 0),
    # hmt = if_else(HistoryMentalIllnessTreatmnt_c == "Yes", 1, 0),
    # sn = if_else(SuicideNote_c == "Yes", 1, 0),
    ipp = if_else(IntimatePartnerProblem_c == "Yes", 1, 0),
    php = if_else(PhysicalHealthProblem_c == "Yes", 1, 0),
    # sid = if_else(SuicideIntentDisclosed_c == "Yes", 1, 0),
    ap = if_else(AlcoholProblem_c == "Yes", 1, 0),
    # sah = if_else(SuicideAttemptHistory_c == "Yes", 1, 0),
    # sth = if_else(SuicideThoughtHistory_c == "Yes", 1, 0),
    # jp = if_else(JobProblem_c == "Yes", 1, 0),
    arg = if_else(Argument_c == "Yes", 1, 0),
    sao = if_else(SubstanceAbuseOther_c == "Yes", 1, 0),
    # fp = if_else(FinancialProblem_c == "Yes", 1, 0),
    rpo = if_else(RelationshipProblemOther_c == "Yes", 1, 0),
    rclp = if_else(RecentCriminalLegalProblem_c == "Yes", 1, 0),
    lpo = if_else(LegalProblemOther_c == "Yes", 1, 0),
    # dff = if_else(DeathFriendOrFamilyOther_c == "Yes", 1, 0),
    fr = if_else(FamilyRelationship_c == "Yes", 1, 0),
    # schp = if_else(SchoolProblem_c == "Yes", 1, 0),
    # elh = if_else(EvictionOrLossOfHome_c == "Yes", 1, 0),
    # rsff = if_else(RecentSuicideFriendFamily_c == "Yes", 1, 0),
    # de = if_else(DisasterExposure_c == "Yes", 1, 0),
    ipv = if_else(IntimatePartnerViolence_c == "Yes", 1, 0),
    sao = if_else(SubstanceAbuseOther_c == "Yes", 1, 0),
    fbtp = if_else(FightBetweenTwoPeople_c == "Yes", 1, 0),
    rpo = if_else(RelationshipProblemOther_c == "Yes", 1, 0),
    # ac = if_else(AnyCrisis_c == "Yes", 1, 0),
    da = if_else(DeathAbuse_c == "Yes", 1, 0),
    # mitc = if_else(MentalIllnessTreatmentCurrnt_c == "Yes", 1, 0),
    ivp = if_else(InterpersonalViolencePerp_c == "Yes", 1, 0),
    ivv = if_else(InterpersonalViolenceVictim_c == "Yes", 1, 0),
    # aac = if_else(AbusedAsChild_c == "Yes", 1, 0),
    gang = if_else(str_detect(GangRelated_c, "Yes"), 1, 0),
    vuw = if_else(VictimUsedWeapon_c == "Yes", 1, 0),
    drug = if_else(DrugInvolvement_c == "Yes", 1, 0),
    rv = if_else(RandomViolence_c == "Yes", 1, 0),
    jsd = if_else(JustifiableSelfDefense_c == "Yes", 1, 0),
    # iav = if_else(IntervenerAssistingVictim_c == "Yes", 1, 0),
    poc = if_else(PrecipitatedbyOtherCrime_c == "Yes", 1, 0),
    ocip = if_else(OtherCrimeInProgress_c == "Yes", 1, 0),
    li = if_else(
      AbstractorDeathmanner_c ==
        "Legal intervention (by police or other authority)",
      1,
      0
    ),
    dbs = if_else(DriveByShooting_c == "Yes", 1, 0),
    wba = if_else(WalkByAssault_c == "Yes", 1, 0),
    brawl = if_else(Brawl_c == "Yes", 1, 0),
    vkta = if_else(VictimKnownToAuthorities_c == "Yes", 1, 0)
  ) %>%
  select(
    AgeYears_c,
    SexualOrientation,
    deathCountyText_126,
    MaritalStatus,
    Sex,
    RaceEthnicity_c,
    EducationLevel,
    Military,
    WeaponType1,
    CircumstancesKnown_c,
    DeathDate_year,
    method_fatal_injury,
    MentalHealthProblem_c,
    mhp:vkta
  ) %>%
  pivot_longer(cols = mhp:vkta, names_to = "circumstances", values_to = "count")

# Mental_Health_ETL -------------------------------------------------------

mental_health <- calvdrs %>%
  mutate(AgeYears_c = ifelse(is.na(AgeYears_c), 999, AgeYears_c)) %>%
  #filtering to use only California population and those with suicide category
  filter(
    MentalHealthProblem_c == "Yes",
    AbstractorDeathmanner_c == "Suicide or intentional self-harm"
  ) %>%
  mutate(
    WeaponType2 = ifelse(WeaponType2 == WeaponType1, NA, WeaponType2),
    WeaponType3 = ifelse(WeaponType3 == WeaponType2, NA, WeaponType3),
    WeaponType3 = ifelse(WeaponType3 == WeaponType1, NA, WeaponType3),
    # changing NA's to unknown
    SexualOrientation = ifelse(
      is.na(SexualOrientation),
      "Unknown",
      SexualOrientation
    ),
    # aligning with given grouping
    method_fatal_injury = case_when(
      WeaponType1 == "Fall" ~ "Fall",
      WeaponType1 == "Hanging, strangulation, suffocation" ~
        "Hanging, strangulation, suffocation",
      WeaponType1 == "Firearm" ~ "Firearm",
      WeaponType1 == "Poisoning" ~ "Poisoning",
      WeaponType1 == "Sharp instrument" ~ "Sharp Instrument",
      T ~ "Other"
    ),
    EducationLevel = case_when(
      EducationLevel == "8th grade or less" ~ "Less than high school degree",
      EducationLevel == "9th to 12th grade, no diploma" ~
        "Less than high school degree",
      EducationLevel == "High school graduate or GED completed" ~
        "High school degree or GED",
      EducationLevel == "Some college credit, but no degree" ~
        "Associate's degree or some college",
      EducationLevel == "Associate's degree" ~
        "Associate's degree or some college",
      EducationLevel == "Bachelor's degree" ~ "Bachelor's degree and beyond",
      EducationLevel == "Master's degree" ~ "Bachelor's degree and beyond",
      EducationLevel == "Doctorate or Professional degree" ~
        "Bachelor's degree and beyond",
      T ~ "Unknown"
    ),
    # need to clarify
    MaritalStatus = case_when(
      MaritalStatus == "Married/Civil Union/Domestic Partnership" ~ "Married",
      MaritalStatus == "Never Married" ~ "Never Married",
      MaritalStatus == "Widowed" ~ "Widowed",
      MaritalStatus == "Single, not otherwise specified" ~ "Never Married",
      MaritalStatus == "Divorced" ~ "Divorced or separated",
      MaritalStatus ==
        "Married/Civil Union/Domestic Partnership, but separated" ~
        "Divorced or separated",
      T ~ "Unknown"
    ),
    Military = case_when(
      Military == "Yes" ~ "Veteran of the Armed Forces",
      Military == "No" ~ "Not a veteran",
      T ~ "Unknown"
    ),
    SexualOrientation = case_when(
      SexualOrientation == "Unkown" ~ "Unknown",
      SexualOrientation == "Unknown" ~ "Unknown",
      SexualOrientation == "Unspecified sexual minority" ~
        "Unspecified sexual minority",
      SexualOrientation == "Gay" ~ "Gay",
      SexualOrientation == "Straight/Heterosexual" ~ "Straight/Heterosexual",
      T ~ "Unkown"
    )
  ) %>%
  mutate(
    # mental health cases
    mental_health1 = case_when(
      MentalHealthDiagnosis1_c == "Anxiety disorder" |
        MentalHealthDiagnosis2_c == "Anxiety disorder" |
        MentalHealthDiagnosis3_c == "Anxiety disorder" |
        MentalHealthDiagnosis4_c == "Anxiety disorder" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "anxiety") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "anxiety") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "anx") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "anx") ~
        1,
      T ~ 0
    ),
    mental_health2 = case_when(
      MentalHealthDiagnosis1_c ==
        "Attention Deficit/Hyperactivity Disorder (ADHD)" |
        MentalHealthDiagnosis2_c ==
          "Attention Deficit/Hyperactivity Disorder (ADHD)" |
        MentalHealthDiagnosis3_c ==
          "Attention Deficit/Hyperactivity Disorder (ADHD)" |
        MentalHealthDiagnosis4_c ==
          "Attention Deficit/Hyperactivity Disorder (ADHD)" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "add") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "adhd") |
        str_detect(
          tolower(CME_MentalHealthDiagnosisOther),
          "attention deficit"
        ) |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "hyperactivity") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "add") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "adhd") |
        str_detect(
          tolower(LE_MentalHealthDiagnosisOther),
          "attention deficit"
        ) |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "hyperactivity") ~
        1,
      T ~ 0
    ),
    mental_health3 = case_when(
      MentalHealthDiagnosis1_c ==
        "Autism Spectrum (including Asperger's Syndrome)" |
        MentalHealthDiagnosis2_c ==
          "Autism Spectrum (including Asperger's Syndrome)" |
        MentalHealthDiagnosis3_c ==
          "Autism Spectrum (including Asperger's Syndrome)" |
        MentalHealthDiagnosis4_c ==
          "Autism Spectrum (including Asperger's Syndrome)" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "autism") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "autistic") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "asperger") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "autism") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "autistic") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "asperger") ~
        1,
      T ~ 0
    ),
    mental_health4 = case_when(
      MentalHealthDiagnosis1_c == "Bipolar disorder" |
        MentalHealthDiagnosis2_c == "Bipolar disorder" |
        MentalHealthDiagnosis3_c == "Bipolar disorder" |
        MentalHealthDiagnosis4_c == "Bipolar disorder" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "bipolar") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "bipolar") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "manic") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "manic") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "bi-polar") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "bi-polar") ~
        1,
      T ~ 0
    ),
    mental_health5 = case_when(
      MentalHealthDiagnosis1_c == "Depression/dysthymia" |
        MentalHealthDiagnosis2_c == "Depression/dysthymia" |
        MentalHealthDiagnosis3_c == "Depression/dysthymia" |
        MentalHealthDiagnosis4_c == "Depression/dysthymia" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "depression") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "depression") ~
        1,
      T ~ 0
    ),
    mental_health6 = case_when(
      MentalHealthDiagnosis1_c ==
        "Dementia (e.g., Alzheimer's disease, Lewy Body Dementia)" |
        MentalHealthDiagnosis2_c ==
          "Dementia (e.g., Alzheimer's disease, Lewy Body Dementia)" |
        MentalHealthDiagnosis3_c ==
          "Dementia (e.g., Alzheimer's disease, Lewy Body Dementia)" |
        MentalHealthDiagnosis4_c ==
          "Dementia (e.g., Alzheimer's disease, Lewy Body Dementia)" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "dementia") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "dimentia") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "alz") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "dementia") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "dimentia") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "alz") ~
        1,
      T ~ 0
    ),
    mental_health7 = case_when(
      MentalHealthDiagnosis1_c == "Fetal Alcohol Syndrome" |
        MentalHealthDiagnosis2_c == "Fetal Alcohol Syndrome" |
        MentalHealthDiagnosis3_c == "Fetal Alcohol Syndrome" |
        MentalHealthDiagnosis4_c == "Fetal Alcohol Syndrome" ~
        1,
      T ~ 0
    ),
    mental_health8 = case_when(
      MentalHealthDiagnosis1_c == "Obsessive-compulsive disorder" |
        MentalHealthDiagnosis2_c == "Obsessive-compulsive disorder" |
        MentalHealthDiagnosis3_c == "Obsessive-compulsive disorder" |
        MentalHealthDiagnosis4_c == "Obsessive-compulsive disorder" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "obsessive") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "ocd") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "obsessive") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "ocd") ~
        1,
      T ~ 0
    ),
    mental_health9 = case_when(
      MentalHealthDiagnosis1_c == "Post-traumatic stress disorder" |
        MentalHealthDiagnosis2_c == "Post-traumatic stress disorder" |
        MentalHealthDiagnosis3_c == "Post-traumatic stress disorder" |
        MentalHealthDiagnosis4_c == "Post-traumatic stress disorder" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "post traumatic") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "ptsd") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "post traumatic") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "ptsd") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "post-traumatic") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "post-traumatic") ~
        1,
      T ~ 0
    ),
    mental_health10 = case_when(
      MentalHealthDiagnosis1_c == "Schizophrenia" |
        MentalHealthDiagnosis2_c == "Schizophrenia" |
        MentalHealthDiagnosis3_c == "Schizophrenia" |
        MentalHealthDiagnosis4_c == "Schizophrenia" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "schizophrenia") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "schizophrenia") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "schizpophrenia") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "schizpophrenia") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "schizotypal") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "schizotypal") ~
        1,
      T ~ 0
    ),
    mental_health11 = case_when(
      MentalHealthDiagnosis1_c == "Eating disorder" |
        MentalHealthDiagnosis2_c == "Eating disorder" |
        MentalHealthDiagnosis3_c == "Eating disorder" |
        MentalHealthDiagnosis4_c == "Eating disorder" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "anorexia") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "anorexia") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "bulimia") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "bulimia") ~
        1,
      T ~ 0
    ),
    mental_health12 = case_when(
      MentalHealthDiagnosis1_c ==
        "Other (specify in diagnosis text), including personality disorders, etc." |
        MentalHealthDiagnosis2_c ==
          "Other (specify in diagnosis text), including personality disorders, etc." |
        MentalHealthDiagnosis3_c ==
          "Other (specify in diagnosis text), including personality disorders, etc." |
        MentalHealthDiagnosis4_c ==
          "Other (specify in diagnosis text), including personality disorders, etc." |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "disorder") |
        !str_detect(tolower(CME_MentalHealthDiagnosisOther), "bipolar") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "other") |
        !is.na(tolower(CME_MentalHealthDiagnosisOther)) |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "disorder") &
          !str_detect(tolower(LE_MentalHealthDiagnosisOther), "bipolar") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "other") |
        !is.na(tolower(LE_MentalHealthDiagnosisOther)) |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "unspecified") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "unspecified") ~
        1,
      T ~ 0
    ),
    mental_health13 = case_when(
      MentalHealthDiagnosis1_c == "Unknown" |
        MentalHealthDiagnosis2_c == "Unknown" |
        MentalHealthDiagnosis3_c == "Unknown" |
        MentalHealthDiagnosis4_c == "Unknown" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "unknown") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "unkown") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "unknown") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "unkown") ~
        1,
      T ~ 0
    ),
    mental_health14 = case_when(
      MentalHealthDiagnosis1_c == "Down Syndrome" |
        MentalHealthDiagnosis2_c == "Down Syndrome" |
        MentalHealthDiagnosis3_c == "Down Syndrome" |
        MentalHealthDiagnosis4_c == "Down Syndrome" ~
        1,
      T ~ 0
    )
  ) %>%
  select(
    AgeYears_c,
    SexualOrientation,
    deathCountyText_126,
    MaritalStatus,
    Sex,
    RaceEthnicity_c,
    EducationLevel,
    Military,
    WeaponType1,
    CircumstancesKnown_c,
    DeathDate_year,
    MentalHealthProblem_c,
    method_fatal_injury,
    starts_with("mental_health")
  ) %>%
  pivot_longer(
    cols = mental_health1:mental_health14,
    names_to = "mental_health",
    values_to = "count"
  )

mental_health2 <- calvdrs %>%
  mutate(AgeYears_c = ifelse(is.na(AgeYears_c), 999, AgeYears_c)) %>%
  #filtering to use only California population and those with suicide category
  filter(
    MentalHealthProblem_c == "Yes",
    AbstractorDeathmanner_c %in%
      c("Homicide", "Legal intervention (by police or other authority)")
  ) %>%
  mutate(
    WeaponType2 = ifelse(WeaponType2 == WeaponType1, NA, WeaponType2),
    WeaponType3 = ifelse(WeaponType3 == WeaponType2, NA, WeaponType3),
    WeaponType3 = ifelse(WeaponType3 == WeaponType1, NA, WeaponType3),
    # changing NA's to unknown
    SexualOrientation = ifelse(
      is.na(SexualOrientation),
      "Unknown",
      SexualOrientation
    ),
    # aligning with given grouping
    method_fatal_injury = case_when(
      WeaponType1 == "Fall" ~ "Fall",
      WeaponType1 == "Hanging, strangulation, suffocation" ~
        "Hanging, strangulation, suffocation",
      WeaponType1 == "Firearm" ~ "Firearm",
      WeaponType1 == "Poisoning" ~ "Poisoning",
      WeaponType1 == "Sharp instrument" ~ "Sharp Instrument",
      T ~ "Other"
    ),
    EducationLevel = case_when(
      EducationLevel == "8th grade or less" ~ "Less than high school degree",
      EducationLevel == "9th to 12th grade, no diploma" ~
        "Less than high school degree",
      EducationLevel == "High school graduate or GED completed" ~
        "High school degree or GED",
      EducationLevel == "Some college credit, but no degree" ~
        "Associate's degree or some college",
      EducationLevel == "Associate's degree" ~
        "Associate's degree or some college",
      EducationLevel == "Bachelor's degree" ~ "Bachelor's degree and beyond",
      EducationLevel == "Master's degree" ~ "Bachelor's degree and beyond",
      EducationLevel == "Doctorate or Professional degree" ~
        "Bachelor's degree and beyond",
      T ~ "Unknown"
    ),
    # need to clarify
    MaritalStatus = case_when(
      MaritalStatus == "Married/Civil Union/Domestic Partnership" ~ "Married",
      MaritalStatus == "Never Married" ~ "Never Married",
      MaritalStatus == "Widowed" ~ "Widowed",
      MaritalStatus == "Single, not otherwise specified" ~ "Never Married",
      MaritalStatus == "Divorced" ~ "Divorced or separated",
      MaritalStatus ==
        "Married/Civil Union/Domestic Partnership, but separated" ~
        "Divorced or separated",
      T ~ "Unknown"
    ),
    Military = case_when(
      Military == "Yes" ~ "Veteran of the Armed Forces",
      Military == "No" ~ "Not a veteran",
      T ~ "Unknown"
    ),
    SexualOrientation = case_when(
      SexualOrientation == "Unkown" ~ "Unknown",
      SexualOrientation == "Unknown" ~ "Unknown",
      SexualOrientation == "Unspecified sexual minority" ~
        "Unspecified sexual minority",
      SexualOrientation == "Gay" ~ "Gay",
      SexualOrientation == "Straight/Heterosexual" ~ "Straight/Heterosexual",
      T ~ "Unkown"
    )
  ) %>%
  mutate(
    # mental health cases
    mental_health1 = case_when(
      MentalHealthDiagnosis1_c == "Anxiety disorder" |
        MentalHealthDiagnosis2_c == "Anxiety disorder" |
        MentalHealthDiagnosis3_c == "Anxiety disorder" |
        MentalHealthDiagnosis4_c == "Anxiety disorder" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "anxiety") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "anxiety") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "anx") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "anx") ~
        1,
      T ~ 0
    ),
    mental_health2 = case_when(
      MentalHealthDiagnosis1_c ==
        "Attention Deficit/Hyperactivity Disorder (ADHD)" |
        MentalHealthDiagnosis2_c ==
          "Attention Deficit/Hyperactivity Disorder (ADHD)" |
        MentalHealthDiagnosis3_c ==
          "Attention Deficit/Hyperactivity Disorder (ADHD)" |
        MentalHealthDiagnosis4_c ==
          "Attention Deficit/Hyperactivity Disorder (ADHD)" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "add") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "adhd") |
        str_detect(
          tolower(CME_MentalHealthDiagnosisOther),
          "attention deficit"
        ) |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "hyperactivity") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "add") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "adhd") |
        str_detect(
          tolower(LE_MentalHealthDiagnosisOther),
          "attention deficit"
        ) |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "hyperactivity") ~
        1,
      T ~ 0
    ),
    mental_health3 = case_when(
      MentalHealthDiagnosis1_c ==
        "Autism Spectrum (including Asperger's Syndrome)" |
        MentalHealthDiagnosis2_c ==
          "Autism Spectrum (including Asperger's Syndrome)" |
        MentalHealthDiagnosis3_c ==
          "Autism Spectrum (including Asperger's Syndrome)" |
        MentalHealthDiagnosis4_c ==
          "Autism Spectrum (including Asperger's Syndrome)" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "autism") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "autistic") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "asperger") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "autism") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "autistic") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "asperger") ~
        1,
      T ~ 0
    ),
    mental_health4 = case_when(
      MentalHealthDiagnosis1_c == "Bipolar disorder" |
        MentalHealthDiagnosis2_c == "Bipolar disorder" |
        MentalHealthDiagnosis3_c == "Bipolar disorder" |
        MentalHealthDiagnosis4_c == "Bipolar disorder" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "bipolar") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "bipolar") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "manic") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "manic") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "bi-polar") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "bi-polar") ~
        1,
      T ~ 0
    ),
    mental_health5 = case_when(
      MentalHealthDiagnosis1_c == "Depression/dysthymia" |
        MentalHealthDiagnosis2_c == "Depression/dysthymia" |
        MentalHealthDiagnosis3_c == "Depression/dysthymia" |
        MentalHealthDiagnosis4_c == "Depression/dysthymia" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "depression") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "depression") ~
        1,
      T ~ 0
    ),
    mental_health6 = case_when(
      MentalHealthDiagnosis1_c ==
        "Dementia (e.g., Alzheimer's disease, Lewy Body Dementia)" |
        MentalHealthDiagnosis2_c ==
          "Dementia (e.g., Alzheimer's disease, Lewy Body Dementia)" |
        MentalHealthDiagnosis3_c ==
          "Dementia (e.g., Alzheimer's disease, Lewy Body Dementia)" |
        MentalHealthDiagnosis4_c ==
          "Dementia (e.g., Alzheimer's disease, Lewy Body Dementia)" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "dementia") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "dimentia") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "alz") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "dementia") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "dimentia") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "alz") ~
        1,
      T ~ 0
    ),
    mental_health7 = case_when(
      MentalHealthDiagnosis1_c == "Fetal Alcohol Syndrome" |
        MentalHealthDiagnosis2_c == "Fetal Alcohol Syndrome" |
        MentalHealthDiagnosis3_c == "Fetal Alcohol Syndrome" |
        MentalHealthDiagnosis4_c == "Fetal Alcohol Syndrome" ~
        1,
      T ~ 0
    ),
    mental_health8 = case_when(
      MentalHealthDiagnosis1_c == "Obsessive-compulsive disorder" |
        MentalHealthDiagnosis2_c == "Obsessive-compulsive disorder" |
        MentalHealthDiagnosis3_c == "Obsessive-compulsive disorder" |
        MentalHealthDiagnosis4_c == "Obsessive-compulsive disorder" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "obsessive") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "ocd") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "obsessive") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "ocd") ~
        1,
      T ~ 0
    ),
    mental_health9 = case_when(
      MentalHealthDiagnosis1_c == "Post-traumatic stress disorder" |
        MentalHealthDiagnosis2_c == "Post-traumatic stress disorder" |
        MentalHealthDiagnosis3_c == "Post-traumatic stress disorder" |
        MentalHealthDiagnosis4_c == "Post-traumatic stress disorder" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "post traumatic") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "ptsd") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "post traumatic") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "ptsd") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "post-traumatic") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "post-traumatic") ~
        1,
      T ~ 0
    ),
    mental_health10 = case_when(
      MentalHealthDiagnosis1_c == "Schizophrenia" |
        MentalHealthDiagnosis2_c == "Schizophrenia" |
        MentalHealthDiagnosis3_c == "Schizophrenia" |
        MentalHealthDiagnosis4_c == "Schizophrenia" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "schizophrenia") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "schizophrenia") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "schizpophrenia") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "schizpophrenia") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "schizotypal") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "schizotypal") ~
        1,
      T ~ 0
    ),
    mental_health11 = case_when(
      MentalHealthDiagnosis1_c == "Eating disorder" |
        MentalHealthDiagnosis2_c == "Eating disorder" |
        MentalHealthDiagnosis3_c == "Eating disorder" |
        MentalHealthDiagnosis4_c == "Eating disorder" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "anorexia") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "anorexia") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "bulimia") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "bulimia") ~
        1,
      T ~ 0
    ),
    mental_health12 = case_when(
      MentalHealthDiagnosis1_c ==
        "Other (specify in diagnosis text), including personality disorders, etc." |
        MentalHealthDiagnosis2_c ==
          "Other (specify in diagnosis text), including personality disorders, etc." |
        MentalHealthDiagnosis3_c ==
          "Other (specify in diagnosis text), including personality disorders, etc." |
        MentalHealthDiagnosis4_c ==
          "Other (specify in diagnosis text), including personality disorders, etc." |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "disorder") |
        !str_detect(tolower(CME_MentalHealthDiagnosisOther), "bipolar") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "other") |
        !is.na(tolower(CME_MentalHealthDiagnosisOther)) |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "disorder") &
          !str_detect(tolower(LE_MentalHealthDiagnosisOther), "bipolar") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "other") |
        !is.na(tolower(LE_MentalHealthDiagnosisOther)) |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "unspecified") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "unspecified") ~
        1,
      T ~ 0
    ),
    mental_health13 = case_when(
      MentalHealthDiagnosis1_c == "Unknown" |
        MentalHealthDiagnosis2_c == "Unknown" |
        MentalHealthDiagnosis3_c == "Unknown" |
        MentalHealthDiagnosis4_c == "Unknown" |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "unknown") |
        str_detect(tolower(CME_MentalHealthDiagnosisOther), "unkown") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "unknown") |
        str_detect(tolower(LE_MentalHealthDiagnosisOther), "unkown") ~
        1,
      T ~ 0
    ),
    mental_health14 = case_when(
      MentalHealthDiagnosis1_c == "Down Syndrome" |
        MentalHealthDiagnosis2_c == "Down Syndrome" |
        MentalHealthDiagnosis3_c == "Down Syndrome" |
        MentalHealthDiagnosis4_c == "Down Syndrome" ~
        1,
      T ~ 0
    )
  ) %>%
  select(
    AgeYears_c,
    SexualOrientation,
    deathCountyText_126,
    MaritalStatus,
    Sex,
    RaceEthnicity_c,
    EducationLevel,
    Military,
    WeaponType1,
    CircumstancesKnown_c,
    DeathDate_year,
    MentalHealthProblem_c,
    method_fatal_injury,
    starts_with("mental_health")
  ) %>%
  pivot_longer(
    cols = mental_health1:mental_health14,
    names_to = "mental_health",
    values_to = "count"
  )
# Toxicology ETL process --------------------------------------------------

toxicology <- calvdrs %>%
  mutate(AgeYears_c = ifelse(is.na(AgeYears_c), 999, AgeYears_c)) %>%
  #filtering to use only California population and those with suicide category
  filter(
    NoToxicologyAvailable == "No, Not Available, Unknown",
    AbstractorDeathmanner_c == "Suicide or intentional self-harm"
  ) %>%
  mutate(
    WeaponType2 = ifelse(WeaponType2 == WeaponType1, NA, WeaponType2),
    WeaponType3 = ifelse(WeaponType3 == WeaponType2, NA, WeaponType3),
    WeaponType3 = ifelse(WeaponType3 == WeaponType1, NA, WeaponType3),
    # changing NA's to unknown
    SexualOrientation = ifelse(
      is.na(SexualOrientation),
      "Unknown",
      SexualOrientation
    ),
    # aligning with given grouping
    method_fatal_injury = case_when(
      WeaponType1 == "Fall" ~ "Fall",
      WeaponType1 == "Hanging, strangulation, suffocation" ~
        "Hanging, strangulation, suffocation",
      WeaponType1 == "Firearm" ~ "Firearm",
      WeaponType1 == "Poisoning" ~ "Poisoning",
      WeaponType1 == "Sharp instrument" ~ "Sharp Instrument",
      T ~ "Other"
    ),
    EducationLevel = case_when(
      EducationLevel == "8th grade or less" ~ "Less than high school degree",
      EducationLevel == "9th to 12th grade, no diploma" ~
        "Less than high school degree",
      EducationLevel == "High school graduate or GED completed" ~
        "High school degree or GED",
      EducationLevel == "Some college credit, but no degree" ~
        "Associate's degree or some college",
      EducationLevel == "Associate's degree" ~
        "Associate's degree or some college",
      EducationLevel == "Bachelor's degree" ~ "Bachelor's degree and beyond",
      EducationLevel == "Master's degree" ~ "Bachelor's degree and beyond",
      EducationLevel == "Doctorate or Professional degree" ~
        "Bachelor's degree and beyond",
      T ~ "Unknown"
    ),
    # need to clarify
    MaritalStatus = case_when(
      MaritalStatus == "Married/Civil Union/Domestic Partnership" ~ "Married",
      MaritalStatus == "Never Married" ~ "Never Married",
      MaritalStatus == "Widowed" ~ "Widowed",
      MaritalStatus == "Single, not otherwise specified" ~ "Never Married",
      MaritalStatus == "Divorced" ~ "Divorced or separated",
      MaritalStatus ==
        "Married/Civil Union/Domestic Partnership, but separated" ~
        "Divorced or separated",
      T ~ "Unknown"
    ),
    Military = case_when(
      Military == "Yes" ~ "Veteran of the Armed Forces",
      Military == "No" ~ "Not a veteran",
      T ~ "Unknown"
    ),
    SexualOrientation = case_when(
      SexualOrientation == "Unkown" ~ "Unknown",
      SexualOrientation == "Unknown" ~ "Unknown",
      SexualOrientation == "Unspecified sexual minority" ~
        "Unspecified sexual minority",
      SexualOrientation == "Gay" ~ "Gay",
      SexualOrientation == "Straight/Heterosexual" ~ "Straight/Heterosexual",
      T ~ "Unkown"
    )
  ) %>%
  mutate(
    # tox
    ar = if_else(AlcoholResult == "Present", 1, 0),
    or = if_else(OpiateResult == "Present", 1, 0),
    mjr = if_else(MarijuanaResult == "Present", 1, 0),
    apr = if_else(AntipsychoticResult == "Present", 1, 0),
    acr = if_else(AnticonvulsantsResult == "Present", 1, 0),
    cr = if_else(CocaineResult == "Present", 1, 0),
    aph = if_else(AmphetamineResult == "Present", 1, 0),
    cmr = if_else(CarbonMonoxideResult == "Present", 1, 0),
    mr = if_else(MuscleRelaxantResult == "Present", 1, 0),
    br = if_else(BarbituratesResult == "Present", 1, 0),
    adr = if_else(AntiDepressantResult == "Present", 1, 0),
    bzr = if_else(BenzodiazepinesResult == "Present", 1, 0)
  ) %>%
  select(
    AgeYears_c,
    SexualOrientation,
    deathCountyText_126,
    MaritalStatus,
    Sex,
    RaceEthnicity_c,
    EducationLevel,
    Military,
    WeaponType1,
    CircumstancesKnown_c,
    DeathDate_year,
    method_fatal_injury,
    MentalHealthProblem_c,
    ar,
    or,
    mjr,
    apr,
    acr,
    cr,
    aph,
    cmr,
    mr,
    br,
    adr,
    bzr
  ) %>%
  pivot_longer(cols = ar:bzr, names_to = "toxicology", values_to = "count")

toxicology2 <- calvdrs %>%
  mutate(AgeYears_c = ifelse(is.na(AgeYears_c), 999, AgeYears_c)) %>%
  #filtering to use only California population and those with suicide category
  filter(
    NoToxicologyAvailable == "No, Not Available, Unknown",
    AbstractorDeathmanner_c %in%
      c("Homicide", "Legal intervention (by police or other authority)")
  ) %>%
  mutate(
    WeaponType2 = ifelse(WeaponType2 == WeaponType1, NA, WeaponType2),
    WeaponType3 = ifelse(WeaponType3 == WeaponType2, NA, WeaponType3),
    WeaponType3 = ifelse(WeaponType3 == WeaponType1, NA, WeaponType3),
    # changing NA's to unknown
    SexualOrientation = ifelse(
      is.na(SexualOrientation),
      "Unknown",
      SexualOrientation
    ),
    # aligning with given grouping
    method_fatal_injury = case_when(
      WeaponType1 == "Fall" ~ "Fall",
      WeaponType1 == "Hanging, strangulation, suffocation" ~
        "Hanging, strangulation, suffocation",
      WeaponType1 == "Firearm" ~ "Firearm",
      WeaponType1 == "Poisoning" ~ "Poisoning",
      WeaponType1 == "Sharp instrument" ~ "Sharp Instrument",
      T ~ "Other"
    ),
    EducationLevel = case_when(
      EducationLevel == "8th grade or less" ~ "Less than high school degree",
      EducationLevel == "9th to 12th grade, no diploma" ~
        "Less than high school degree",
      EducationLevel == "High school graduate or GED completed" ~
        "High school degree or GED",
      EducationLevel == "Some college credit, but no degree" ~
        "Associate's degree or some college",
      EducationLevel == "Associate's degree" ~
        "Associate's degree or some college",
      EducationLevel == "Bachelor's degree" ~ "Bachelor's degree and beyond",
      EducationLevel == "Master's degree" ~ "Bachelor's degree and beyond",
      EducationLevel == "Doctorate or Professional degree" ~
        "Bachelor's degree and beyond",
      T ~ "Unknown"
    ),
    # need to clarify
    MaritalStatus = case_when(
      MaritalStatus == "Married/Civil Union/Domestic Partnership" ~ "Married",
      MaritalStatus == "Never Married" ~ "Never Married",
      MaritalStatus == "Widowed" ~ "Widowed",
      MaritalStatus == "Single, not otherwise specified" ~ "Never Married",
      MaritalStatus == "Divorced" ~ "Divorced or separated",
      MaritalStatus ==
        "Married/Civil Union/Domestic Partnership, but separated" ~
        "Divorced or separated",
      T ~ "Unknown"
    ),
    Military = case_when(
      Military == "Yes" ~ "Veteran of the Armed Forces",
      Military == "No" ~ "Not a veteran",
      T ~ "Unknown"
    ),
    SexualOrientation = case_when(
      SexualOrientation == "Unkown" ~ "Unknown",
      SexualOrientation == "Unknown" ~ "Unknown",
      SexualOrientation == "Unspecified sexual minority" ~
        "Unspecified sexual minority",
      SexualOrientation == "Gay" ~ "Gay",
      SexualOrientation == "Straight/Heterosexual" ~ "Straight/Heterosexual",
      T ~ "Unkown"
    )
  ) %>%
  mutate(
    # tox
    ar = if_else(AlcoholResult == "Present", 1, 0),
    or = if_else(OpiateResult == "Present", 1, 0),
    mjr = if_else(MarijuanaResult == "Present", 1, 0),
    apr = if_else(AntipsychoticResult == "Present", 1, 0),
    acr = if_else(AnticonvulsantsResult == "Present", 1, 0),
    cr = if_else(CocaineResult == "Present", 1, 0),
    aph = if_else(AmphetamineResult == "Present", 1, 0),
    cmr = if_else(CarbonMonoxideResult == "Present", 1, 0),
    mr = if_else(MuscleRelaxantResult == "Present", 1, 0),
    br = if_else(BarbituratesResult == "Present", 1, 0),
    adr = if_else(AntiDepressantResult == "Present", 1, 0),
    bzr = if_else(BenzodiazepinesResult == "Present", 1, 0)
  ) %>%
  select(
    AgeYears_c,
    SexualOrientation,
    deathCountyText_126,
    MaritalStatus,
    Sex,
    RaceEthnicity_c,
    EducationLevel,
    Military,
    WeaponType1,
    CircumstancesKnown_c,
    DeathDate_year,
    method_fatal_injury,
    MentalHealthProblem_c,
    ar,
    or,
    mjr,
    apr,
    acr,
    cr,
    aph,
    cmr,
    mr,
    br,
    adr,
    bzr
  ) %>%
  pivot_longer(cols = ar:bzr, names_to = "toxicology", values_to = "count")

# creating dataset for Firearm tab ----------------------------------

firearms <- calvdrs %>%
  mutate(AgeYears_c = ifelse(is.na(AgeYears_c), 999, AgeYears_c)) %>%
  #filtering to use only California population and those with suicide category
  filter(
    # CircumstancesKnown_c == "Yes",
    AbstractorDeathmanner_c %in%
      c("Homicide", "Legal intervention (by police or other authority)")
  ) %>%
  mutate(
    FirearmType2 = ifelse(FirearmType2 == FirearmType1, NA, FirearmType2),
    FirearmType3 = ifelse(FirearmType3 == FirearmType2, NA, FirearmType3),
    FirearmType3 = ifelse(FirearmType3 == FirearmType1, NA, FirearmType3),
    # changing NA's to unknown
    SexualOrientation = ifelse(
      is.na(SexualOrientation),
      "Unknown",
      SexualOrientation
    ),
    # aligning with given grouping
    method_fatal_injury = case_when(
      WeaponType1 == "Fall" ~ "Fall",
      WeaponType1 == "Hanging, strangulation, suffocation" ~
        "Hanging, strangulation, suffocation",
      WeaponType1 == "Firearm" ~ "Firearm",
      WeaponType1 == "Poisoning" ~ "Poisoning",
      WeaponType1 == "Sharp instrument" ~ "Sharp Instrument",
      T ~ "Other"
    ),
    EducationLevel = case_when(
      EducationLevel == "8th grade or less" ~ "Less than high school degree",
      EducationLevel == "9th to 12th grade, no diploma" ~
        "Less than high school degree",
      EducationLevel == "High school graduate or GED completed" ~
        "High school degree or GED",
      EducationLevel == "Some college credit, but no degree" ~
        "Associate's degree or some college",
      EducationLevel == "Associate's degree" ~
        "Associate's degree or some college",
      EducationLevel == "Bachelor's degree" ~ "Bachelor's degree and beyond",
      EducationLevel == "Master's degree" ~ "Bachelor's degree and beyond",
      EducationLevel == "Doctorate or Professional degree" ~
        "Bachelor's degree and beyond",
      T ~ "Unknown"
    ),
    # need to clarify
    MaritalStatus = case_when(
      MaritalStatus == "Married/Civil Union/Domestic Partnership" ~ "Married",
      MaritalStatus == "Never Married" ~ "Never Married",
      MaritalStatus == "Widowed" ~ "Widowed",
      MaritalStatus == "Single, not otherwise specified" ~ "Never Married",
      MaritalStatus == "Divorced" ~ "Divorced or separated",
      MaritalStatus ==
        "Married/Civil Union/Domestic Partnership, but separated" ~
        "Divorced or separated",
      T ~ "Unknown"
    ),
    Military = case_when(
      Military == "Yes" ~ "Veteran of the Armed Forces",
      Military == "No" ~ "Not a veteran",
      T ~ "Unknown"
    ),
    SexualOrientation = case_when(
      SexualOrientation == "Unkown" ~ "Unknown",
      SexualOrientation == "Unknown" ~ "Unknown",
      SexualOrientation == "Unspecified sexual minority" ~
        "Unspecified sexual minority",
      SexualOrientation == "Gay" ~ "Gay",
      SexualOrientation == "Straight/Heterosexual" ~ "Straight/Heterosexual",
      T ~ "Unkown"
    ),
    GunLoaded = case_when(
      GunStoredLoaded1 == "Loaded" ~ "Loaded",
      GunStoredLoaded1 == "Unloaded" ~ "Unloaded",
      GunStoredLoaded1 %in%
        c("Unknown", "N/A") |
        (WeaponType1 == "Firearm" & is.na(GunStoredLoaded1)) ~
        "Unknown",
      # should we collapse other?
      T ~ NA_character_
    ),
    GunLocked = case_when(
      GunStoredLocked1 == "Locked" ~ "Locked",
      GunStoredLocked1 == "Not locked" ~ "Unlocked",
      GunStoredLocked1 %in%
        c("Unknown", "N/A") |
        (WeaponType1 == "Firearm" & is.na(GunStoredLocked1)) ~
        "Unknown",
      # should we collapse other?
      T ~ NA_character_
    )
  ) %>%
  # replace_na(list(
  #   FirearmType1 = "",FirearmType2 = "",FirearmType3 = ""
  # )) %>%
  mutate(
    # building firearmtype
    Rifle = as.integer(str_detect(FirearmType1, "Rifle")),
    Shotgun = as.integer(str_detect(FirearmType1, "Shotgun")),
    Handgun = as.integer(str_detect(FirearmType1, "Handgun")),
    UnknownFirearm = as.integer(
      FirearmType1 == "Unknown" |
        (WeaponType1 == "Firearm" & is.na(FirearmType1))
    ),
    Loaded = as.integer(GunLoaded == "Loaded"),
    Unloaded = as.integer(GunLoaded == "Unloaded"),
    UnknownLoaded = as.integer(GunLoaded == "Unknown"),
    Locked = as.integer(GunLocked == "Locked"),
    Unlocked = as.integer(GunLocked == "Unlocked"),
    UnknownLocked = as.integer(GunLocked == "Unknown"),
    Friend = as.integer(GunOwner1 == "Friend/acquaintance"),
    OtherOwner = as.integer(GunOwner1 == "Other (specify)"),
    OtherFamily = as.integer(GunOwner1 == "Other family member"),
    Parent = as.integer(GunOwner1 == "Parent"),
    Shooter = as.integer(GunOwner1 == "Shooter"),
    Spouse = as.integer(GunOwner1 == "Spouse/Intimate partner of sho"),
    Stranger = as.integer(GunOwner1 == "Stranger"),
    UnknownOwner = as.integer(
      GunOwner1 == "Unknown" |
        (WeaponType1 == "Firearm" & is.na(GunOwner1))
    ),
    Stolen = as.integer(FirearmStolen1 == "Yes"),
    NotStolen = as.integer(FirearmStolen1 == "No"),
    UnknownStolen = as.integer(
      FirearmStolen1 %in%
        c("Unknown", "N/A", "Not applicable") |
        (WeaponType1 == "Firearm" & is.na(FirearmStolen1))
    ),
  ) %>%
  select(
    AgeYears_c,
    SexualOrientation,
    deathCountyText_126,
    MaritalStatus,
    Sex,
    RaceEthnicity_c,
    EducationLevel,
    Military,
    WeaponType1,
    CircumstancesKnown_c,
    DeathDate_year,
    method_fatal_injury,
    MentalHealthProblem_c,
    Rifle:UnknownStolen
  ) %>%
  pivot_longer(
    cols = Rifle:UnknownStolen,
    names_to = "firearmtype",
    values_to = "count"
  )


# creating dataset for Suspect tab ----------------------------------

suspect <- calvdrs %>%
  mutate(AgeYears_c = ifelse(is.na(AgeYears_c), 999, AgeYears_c)) %>%
  #filtering to use only California population and those with suicide category
  filter(
    # CircumstancesKnown_c == "Yes",
    AbstractorDeathmanner_c %in%
      c("Homicide", "Legal intervention (by police or other authority)")
  ) %>%
  mutate(
    FirearmType2 = ifelse(FirearmType2 == FirearmType1, NA, FirearmType2),
    FirearmType3 = ifelse(FirearmType3 == FirearmType2, NA, FirearmType3),
    FirearmType3 = ifelse(FirearmType3 == FirearmType1, NA, FirearmType3),
    # changing NA's to unknown
    SexualOrientation = ifelse(
      is.na(SexualOrientation),
      "Unknown",
      SexualOrientation
    ),
    # aligning with given grouping
    method_fatal_injury = case_when(
      WeaponType1 == "Fall" ~ "Fall",
      WeaponType1 == "Hanging, strangulation, suffocation" ~
        "Hanging, strangulation, suffocation",
      WeaponType1 == "Firearm" ~ "Firearm",
      WeaponType1 == "Poisoning" ~ "Poisoning",
      WeaponType1 == "Sharp instrument" ~ "Sharp Instrument",
      T ~ "Other"
    ),
    EducationLevel = case_when(
      EducationLevel == "8th grade or less" ~ "Less than high school degree",
      EducationLevel == "9th to 12th grade, no diploma" ~
        "Less than high school degree",
      EducationLevel == "High school graduate or GED completed" ~
        "High school degree or GED",
      EducationLevel == "Some college credit, but no degree" ~
        "Associate's degree or some college",
      EducationLevel == "Associate's degree" ~
        "Associate's degree or some college",
      EducationLevel == "Bachelor's degree" ~ "Bachelor's degree and beyond",
      EducationLevel == "Master's degree" ~ "Bachelor's degree and beyond",
      EducationLevel == "Doctorate or Professional degree" ~
        "Bachelor's degree and beyond",
      T ~ "Unknown"
    ),
    # need to clarify
    MaritalStatus = case_when(
      MaritalStatus == "Married/Civil Union/Domestic Partnership" ~ "Married",
      MaritalStatus == "Never Married" ~ "Never Married",
      MaritalStatus == "Widowed" ~ "Widowed",
      MaritalStatus == "Single, not otherwise specified" ~ "Never Married",
      MaritalStatus == "Divorced" ~ "Divorced or separated",
      MaritalStatus ==
        "Married/Civil Union/Domestic Partnership, but separated" ~
        "Divorced or separated",
      T ~ "Unknown"
    ),
    Military = case_when(
      Military == "Yes" ~ "Veteran of the Armed Forces",
      Military == "No" ~ "Not a veteran",
      T ~ "Unknown"
    ),
    SexualOrientation = case_when(
      SexualOrientation == "Unkown" ~ "Unknown",
      SexualOrientation == "Unknown" ~ "Unknown",
      SexualOrientation == "Unspecified sexual minority" ~
        "Unspecified sexual minority",
      SexualOrientation == "Gay" ~ "Gay",
      SexualOrientation == "Straight/Heterosexual" ~ "Straight/Heterosexual",
      T ~ "Unkown"
    ),
    GunLoaded = case_when(
      GunStoredLoaded1 == "Loaded" ~ "Loaded",
      GunStoredLoaded1 == "Unloaded" ~ "Unloaded",
      GunStoredLoaded1 == "Unknown" ~ "Unknown",
      # should we collapse other?
      T ~ NA_character_
    ),
    GunLocked = case_when(
      GunStoredLocked1 == "Locked" ~ "Locked",
      GunStoredLoaded1 == "Unlocked" ~ "Unlocked",
      GunStoredLoaded1 == "Unknown" ~ "Unknown",
      # should we collapse other?
      T ~ NA_character_
    )
  ) %>%
  mutate(
    # 	Suspect has contact with law enforcement in past year – variable name = ContactwithPoliceSuspect1
    scle = if_else(ContactWithPoliceSuspect1 == "Yes", 1, 0),
    # 	Suspect used substances prior to incident – variable name = SubstanceUseSuspectedSuspect1
    ssus = if_else(SubstanceUseSuspectedSuspect1 == "Yes", 1, 0),
    # 	Suspect had alcohol prior to incident – variable name = AlcoholUseSuspectedSuspect1
    saus = if_else(AlcoholUseSuspectedSuspect1 == "Yes", 1, 0),
    # 	Suspect attempted suicide after death of victim – variable name = AttemptedSuicideSuspect1
    sasa = if_else(AttemptedSuicideSuspect1 == "Yes", 1, 0),
    # 	Suspect was also a victim in incident – variable name = AlsoVictimSuspect1
    savs = if_else(AlsoVictimSuspect1 == "Yes", 1, 0),
    # 	History of abuse of victim by suspect – variable name = AbuseHistorySuspect1
    sahs = if_else(AbuseHistorySuspect1 == "Yes", 1, 0),
    # 	Suspect had mental illness – variable name = SuspectMentallyIllSuspect1
    shmi = if_else(MentallyIllSuspect1 == "Yes", 1, 0),
    # 	Suspect was a caregiver for victim – variable name = CareGiverSuspect1
    scfv = if_else(CareGiverSuspect1 == "Yes", 1, 0),
    # 	Suspect was released from institution in past month – variable name = RecentReleaseSuspect1
    srrs = if_else(
      RecentReleaseSuspect1 != "No evidence of recent release",
      1,
      0
    )
  ) %>%
  select(
    AgeYears_c,
    SexualOrientation,
    deathCountyText_126,
    MaritalStatus,
    Sex,
    RaceEthnicity_c,
    EducationLevel,
    Military,
    WeaponType1,
    CircumstancesKnown_c,
    DeathDate_year,
    method_fatal_injury,
    MentalHealthProblem_c,
    scle:srrs
  ) %>%
  pivot_longer(cols = scle:srrs, names_to = "suspect", values_to = "count")

write_csv(
  data_in,
  "inst/extdata/processed_data/data_extract.csv"
)
write_csv(
  circ,
  "inst/extdata/processed_data/circumstances_counts.csv"
)
write_csv(
  toxicology,
  "inst/extdata/processed_data/toxicology_counts.csv"
)

write_csv(
  mental_health,
  "inst/extdata/processed_data/mentalhealth_counts.csv"
)

write_csv(
  data_in2,
  "inst/extdata/processed_data/data_extract_homicide.csv"
)
write_csv(
  circ2,
  "inst/extdata/processed_data/circumstances_counts_homicide.csv"
)
write_csv(
  toxicology2,
  "inst/extdata/processed_data/toxicology_counts_homicide.csv"
)
write_csv(
  firearms,
  "inst/extdata/processed_data/firearms_counts_homicide.csv"
)
write_csv(
  suspect,
  "inst/extdata/processed_data/suspect_counts_homicide.csv"
)
# write_csv(mental_health2, "data/mentalhealth_counts_homicide.csv")

# data preparation for mapping --------------------------------------------
### NOTE: need to update CSV read at top of file to add extra years
prtcptg_counties <- counties %>%
  mutate(subregion = tolower(County)) %>%
  select(-County) %>%
  mutate(across(
    starts_with("20"),
    \(x) if_else(is.na(x), "Not Participating", "Participating")
  ))

# just the lat long points for the state county lines
ca_counties <- map_data("county") %>%
  filter(region == "california") %>%
  full_join(prtcptg_counties, relationship = "many-to-many") %>%
  mutate(across(everything(), ~ replace_na(.x, "Not Participating")), ) %>%
  pivot_longer(
    cols = starts_with("20"),
    names_to = "year",
    values_to = "participate"
  )


write_csv(
  ca_counties,
  "inst/extdata/processed_data/map_data.csv"
)
print("Files Saved")
