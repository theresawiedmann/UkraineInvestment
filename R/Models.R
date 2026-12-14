#----------------------------
# Read and prepare dataframes
#----------------------------

files <- list.files(
  "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel",
  pattern = "\\.csv$",
  full.names = TRUE
)

for (f in files) {
  
  df_name <- tools::file_path_sans_ext(basename(f))
  
  assign(
    df_name,
    read.csv(f, stringsAsFactors = FALSE, row.names = NULL),
    envir = .GlobalEnv
  )
}

#------------------
# Extensive Margin
#------------------

m_ext <- feglm(
  any_project ~ war_events_l3 |
    community_id + YearMonth,
  family = binomial(),
  data = panel1
)

etable(m_ext)

#result: Conflict does not significantly affect whether a community receives 
# any project at all. 88.8% of the communities have no newly created project.
# Therefore, conflict intensity is not strongly related to whether a community
# receives any project at all. 

#------------------------------------------
# Model 1: DREAM project count ~ War events
#------------------------------------------

m1 <- fepois(
  project_count ~ war_events |
    community_id+ YearMonth,
  data = panel1
)

etable(m1)
summary(m1)


#------------------------------
# Model 2: Lagged specification
#------------------------------

m2 <- fepois(
  project_count ~ war_events_l3 |
    community_id + YearMonth,
  data = panel1
)

etable(m2)
summary(m2)

# further lags

m3 <- fepois(
  project_count ~ war_events_l6 |
    community_id + YearMonth,
  data = panel1
)

etable(m1, m2, m3)

# Since the extensive margin does not show an effect (= no detectable relationship
#with conflict), the effect appears to be on the intensive margin (= negative 
# relationship between project creation and conflict).
# Opposite to the extensive margin, conditional on project createn occurring, 
# periods of higher conflict are associated with fewer projects. 


#--------------------------------------
# Model 3: including front line distance
#--------------------------------------

# Are projects allocated differently depending on how close a hromada is to the frontline?

# check the correlation between distance and war events first
cor(
  panel2$war_events_l6,
  panel2$dist_adm3_km,
  use = "complete.obs"
)
# -0.111

# Holding constant nationwide monthly factors, do communities farther from the 
# frontline receive more or fewer new projects?
m4 <- fepois(
  project_count ~ log(dist_adm3_km + 1) |
    YearMonth,
  data = panel2
)

etable(m1, m2, m3, m4)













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

# since some ADM3 names exist in multiple raions, a unique identifier needs to be
# introduced. 

panel_short <- panel_short %>%
  mutate(
    ADM3_ID = interaction(
      ADM1_EN,
      ADM2_EN,
      ADM3_EN,
      drop = TRUE
    )
  )


write.csv(panel_short, "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/panel_short.csv",
          row.names = F)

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
    dist_adm3_km
  )

panel_adm3


<- panel_reduced %>%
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

