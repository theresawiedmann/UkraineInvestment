#========================
# Simple OLS regression
#========================

# Read and prepare dataframes

files <- list.files(
  "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel",
  pattern = "\\.csv$",
  full.names = TRUE
)


for (f in files) {
  
  df_name <- tools::file_path_sans_ext(basename(f))
  
  assign(
    df_name,
    read.csv(f, stringsAsFactors = FALSE),
    envir = .GlobalEnv
  )
}


# Regional GDP goes up until 2021, 
panel_rgdp <- panel %>%
  group_by(ADM1_EN) %>%
  mutate(
    RegGDPUAH_prewar = first(RegGDPUAH[Year == 2021]) # use 2021 RegGDP as pre-war GDP for wartime panel
  ) %>%
  ungroup()

# so far, we have only data for 2023-2025

panel_short <- panel_rgdp %>%
  filter(Year >= 2023)

# break down the panel for better handling (exclude sector specific vars, geographics, census 2001)


panel_reduced <- panel_short %>%
  select(
    Year,
    wardummy,
    war_events,
    ADM3_EN,
    ADM2_EN,
    ADM1_EN,
    AREA_SQKM,
    RegGDPUAH_prewar,
    OtherLanguagesPct,
    RussianPct,
    UkrainianPct,
    OtherNationalitiesPct,
    RussiansPct,
    UkrainiansPct,
    edu_high_urbPct,
    edu_secondary_urbPct,
    edu_high_rurPct,
    edu_secondary_rurPct,
    project_count,
    active_projects,
    complete_projects,
    cancelled_projects,
    pending_projects,
    unsuccessful_projects,
    grant_projects,
    loan_projects,
    budget_total,
    committed_total,
    contract_total,
    pending_to_active,
    active_to_cancelled,
    active_to_complete,
    active_to_unsuccessful,
    pending_to_cancelled,
    pending_to_unsuccessful,
    dist_adm2_km
  )

panel_adm2 <- panel_reduced %>%
  group_by(Year, ADM1_EN, ADM2_EN) %>%
  summarise(
    wardummy = first(wardummy),
    war_events = first(war_events),
    ADM3_EN = first(ADM3_EN),
    AREA_SQKM = first(AREA_SQKM),
    RegGDPUAH_prewar = first(na.omit(RegGDPUAH_prewar)),
    OtherLanguagesPct = first(OtherLanguagesPct),
    RussianPct = first(RussianPct),
    UkrainianPct = first(UkrainianPct),
    OtherNationalitiesPct = first(OtherNationalitiesPct),
    RussiansPct = first(RussiansPct),
    UkrainiansPct = first(UkrainiansPct),
    edu_high_urbPct = first(edu_high_urbPct),
    edu_secondary_urbPct = first(edu_secondary_urbPct),
    edu_high_rurPct = first(edu_high_rurPct),
    edu_secondary_rurPct = first(edu_secondary_rurPct),
    dist_adm2_km = first(dist_adm2_km),
    project_count = sum(project_count, na.rm = TRUE),
    active_projects = sum(active_projects, na.rm = TRUE),
    complete_projects = sum(complete_projects, na.rm = TRUE),
    cancelled_projects = sum(cancelled_projects, na.rm = TRUE),
    pending_projects = sum(pending_projects, na.rm = TRUE),
    unsuccessful_projects = sum(unsuccessful_projects, na.rm = TRUE),
    grant_projects = sum(grant_projects, na.rm = TRUE),
    loan_projects = sum(loan_projects, na.rm = TRUE),
    budget_total = sum(budget_total, na.rm = TRUE),
    committed_total = sum(committed_total, na.rm = TRUE),
    contract_total = sum(contract_total, na.rm = TRUE),
    pending_to_active = sum(pending_to_active, na.rm = TRUE),
    pending_to_cancelled = sum(pending_to_cancelled, na.rm = TRUE),
    pending_to_unsuccessful = sum(pending_to_unsuccessful, na.rm = TRUE),
    active_to_cancelled = sum(active_to_cancelled, na.rm = TRUE),
    active_to_complete = sum(active_to_complete, na.rm = TRUE),
    active_to_unsuccessful = sum(active_to_unsuccessful, na.rm = TRUE),
    .groups = "drop"
  )




model0 <- lm(
  project_count ~ war_events + dist_adm2_km + budget_total + committed_total,
  data = panel_adm2
)

summary(model0)

model1 <- lm(
  project_count ~
    war_events +
    RegGDPUAH_prewar,
  data = panel_adm2
)

summary(model1)

