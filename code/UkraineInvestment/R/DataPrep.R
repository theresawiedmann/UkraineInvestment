# Data preparation 


############################################################
# LOAD ADMINISTRATIVE BOUNDARIES
############################################################

adm1 <- read_sf("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/DREAM/Shapefiles/ukr_admbnda_adm1_sspe_20240416.shp")
adm2 <- read_sf("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/DREAM/Shapefiles/ukr_admbnda_adm2_sspe_20240416.shp")
adm3 <- read_sf("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/DREAM/Shapefiles/ukr_admbnda_adm3_sspe_20240416.shp")

############################################################
# OPTIONAL: OLD PRE-2020 BOUNDARIES
############################################################

# Only needed when harmonizing datasets based on the old
# raion classification.

# oldadm1 <- read_sf("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/OldShapefiles/geoBoundaries-UKR-ADM1-all/geoBoundaries-UKR-ADM1.shp")
# oldadm2 <- read_sf("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/OldShapefiles/geoBoundaries-UKR-ADM2-all/geoBoundaries-UKR-ADM2.shp")

############################################################
# KEEP ONLY CURRENT UKRAINIAN TERRITORY USED IN ANALYSIS
############################################################

adm3 <- adm3 %>%
  filter(
    ADM1_EN != "Autonomous Republic of Crimea",
    ADM1_EN != "Sevastopol",
    ADM2_EN != "Chornobyl Exclusion Zone"
  )

############################################################
# HARMONIZE OBLAST NAMES
############################################################

adm3 <- adm3 %>%
  mutate(
    ADM1_EN = ifelse(
      ADM1_EN == "Ivano-Frankivska",
      "Ivanofrankivska",
      ADM1_EN
    )
  )

adm3 <- subset(adm3, select = -c(ADM3_UA, ADM3_RU, ADM3_PCODE, ADM2_UA, ADM2_RU, ADM2_PCODE, 
                                 ADM1_UA, ADM1_RU, ADM1_PCODE, ADM0_UA, ADM0_RU, ADM0_PCODE, 
                                 date, validOn, validTo))

# write.csv(sf::st_drop_geometry(adm3), "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/adm3.csv",
#           row.names = FALSE)

#adm3_export <- sf::st_drop_geometry(adm3)

# write.csv(adm3_export, "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/adm3.csv",
#           row.names = F)

############################################################
# BUILD CLEAN ADMINISTRATIVE LOOKUP
############################################################

adm_lookup <- adm3 %>%
  st_drop_geometry() %>%
  distinct(
    ADM1_EN,
    ADM2_EN,
    ADM3_EN
  ) %>%
  arrange(
    ADM1_EN,
    ADM2_EN,
    ADM3_EN
  )

############################################################
# EXPORT LOOKUP IF NEEDED
############################################################

write.csv(adm_lookup,"C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/adm_lookup.csv", row.names = FALSE)


# ############################################################
# # OLD -> NEW RAION CROSSWALK
# ############################################################
# 
# oldadm2_full <- oldadm2 %>%
#   st_join(
#     oldadm1 %>%
#       select(ADM1_EN = shapeName)
#   ) %>%
#   rename(
#     ADM2_EN = shapeName
#   )
# 
# adm_crosswalk <- oldadm2_full %>%
#   st_point_on_surface() %>%
#   st_join(
#     adm3 %>%
#       select(new_ADM2 = ADM2_EN)
#   ) %>%
#   st_drop_geometry() %>%
#   select(
#     ADM1_EN,
#     old_ADM2 = ADM2_EN,
#     new_ADM2
#   ) %>%
#   distinct()



# panel %>%
#   distinct(ADM1_EN, ADM2_EN) %>%
#   anti_join(
#     poplangnat %>% distinct(ADM1, ADM2),
#     by = c("ADM1_EN" = "ADM1", "ADM2_EN" = "ADM2")
#   )
# 
# adm2_crosswalk <- stringdist_left_join(
#   panel %>% distinct(ADM1_EN, ADM2_EN),
#   poplangnat %>% distinct(ADM1, ADM2),
#   by = c("ADM1_EN" = "ADM1", "ADM2_EN" = "ADM2"),
#   max_dist = 5,
#   distance_col = "dist"
# ) %>%
#   group_by(ADM1_EN, ADM2_EN) %>%
#   slice_min(dist, n = 1) %>%
#   ungroup()
# 
# crosswalk <- tribble(
#   ~ADM1,                ~ADM2_EN,        ~ADM2,           ~ADM1_EN,
#   "Volynska",           "Kovelskyi",     "Kovel",         "Volynska",
#   "Volynska",           "Lutskyi",       "Lutsk",         "Volynska",
#   "Rivnenska",          "Varaskyi",      "Varashkskyi",   "Rivnenska",
#   "Volynska",           "Volodymyrskyi", "Volodymyr",     "Volynska",
#   "Kyiv",               "Kyiv",           "Misto Kyiv",   "Kyiv"
# )
#  
# panel <- panel %>%
#   left_join(
#     crosswalk,
#     by = c(
#       "ADM1_EN" = "ADM1",
#       "ADM2_EN" = "ADM2_EN"
#     )
#   ) %>%
#   mutate(
#     ADM2_EN = coalesce(ADM2, ADM2_EN)
#   ) %>%
#   select(-ADM2)


# ==================
# Dependent Variable 
# ==================  

#### FDI ####

#### fDi Markets ####

fDi <- read_excel("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/fDi/UAFDI.xlsx", 
                  col_names = T)

fDi <- subset(fDi, select = -c(`Project month`, `Job Creation`, `Business function`))

write.csv(fDi, "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/fDi.csv",
          row.names = F)

#### Loading FDI data from NBU ####
# 1. Read total FDI, quarters
nbu_inward_by_regions_q <- read_excel(
  "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/NBU/Direct Investment in Ukraine_total_q.xlsx",
  sheet = "Flows, inward, regions",
  col_names = TRUE) 

nbu_inward_by_regions_q <- nbu_inward_by_regions_q %>%
  mutate(across(where(is.numeric), round, 2))

nbu_inward_by_regions_q <- nbu_inward_by_regions_q %>%
  pivot_longer(
    cols = -Region,
    names_to = "Quarter",
    values_to = "DirectInvestmentTotal"
  ) %>%
  mutate(
    Year = as.integer(sub("_.*", "", Quarter)),
    Quarter_num = as.integer(sub(".*_", "", Quarter))
  )

nbu_inward_by_regions_q <- nbu_inward_by_regions_q %>%
  filter(!Region %in% c("Sum", "Undistributed by regions"))

# 1.1 Read total FDI, years
nbu_inward_by_regions_y <- read_excel(
  "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/NBU/Direct Investment in Ukraine_total_y.xlsx",
  sheet = "Flows, inward, regions",
  col_names = TRUE)

nbu_inward_by_regions_y <- nbu_inward_by_regions_y %>%
  mutate(across(where(is.numeric), round, 2))

nbu_inward_by_regions_y <- nbu_inward_by_regions_y %>%
  pivot_longer(
    cols = -Region,
    names_to = "Year",
    values_to = "DirectInvestmentTotal"
  )

nbu_inward_by_regions_y <- nbu_inward_by_regions_y %>%
  filter(!Region %in% c("Undistributed by region"))

# 1.2 Read total FDI, flows by country, quarters
nbu_inward_by_country_q <- read_excel(
  "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/NBU/Direct Investment in Ukraine_total_q.xlsx",
  sheet = "Flows, inward, countries",
  col_names = TRUE)

nbu_inward_by_country_q <- nbu_inward_by_country_q %>%
  pivot_longer(
    cols = -Investor,
    names_to = "Quarter",
    values_to = "DirectInvestmentTotal"
  ) %>%
  mutate(
    Year = as.integer(sub("_.*", "", Quarter)),
    Quarter_num = as.integer(sub(".*_", "", Quarter))
  )

nbu_inward_by_country_q <- nbu_inward_by_country_q %>%
  mutate(Investor = str_squish(Investor)) %>%
  filter(!Investor %in% c("For information", "Undistributed by Countries3"))

# 1.2.1 Read total FDI, flows by country, years
nbu_inward_by_country_y <- read_excel(
  "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/NBU/Direct Investment in Ukraine_total_y.xlsx",
  sheet = "Flows, inward, countries",
  col_names = TRUE)

nbu_inward_by_country_y <- nbu_inward_by_country_y %>%
  mutate(across(where(is.numeric), round, 2))

nbu_inward_by_country_y <- nbu_inward_by_country_y %>%
  pivot_longer(
    cols = -Investor,
    names_to = "Year",
    values_to = "DirectInvestmentTotal"
  )

nbu_inward_by_country_y <- nbu_inward_by_country_y %>%
  mutate(
    Investor = ifelse(
      str_detect(Investor, "United Kingdom"),
      "United Kingdom",
      Investor
    )
  )

# 1.3 Read total FDI, flows by sector, quarterly
nbu_inward_by_sector_q <- read_excel(
  "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/NBU/Direct Investment in Ukraine_total_q.xlsx",
  sheet = "Flows, inward, sectors",
  col_names = TRUE)

nbu_inward_by_sector_q <- nbu_inward_by_sector_q %>%
  mutate(across(where(is.numeric), round, 2))

nbu_inward_by_sector_q <- nbu_inward_by_sector_q %>%
  pivot_longer(
    cols = -Sector,
    names_to = "Quarter",
    values_to = "Direct investment total"
  ) %>%
  mutate(
    Year = as.integer(sub("_.*", "", Quarter)),
    Quarter_num = as.integer(sub(".*_", "", Quarter))
  )

# 1.3.1 Read total FDI, flows by sector, annually
nbu_inward_by_sector_y <- read_excel(
  "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/NBU/Direct Investment in Ukraine_total_y.xlsx",
  sheet = "Flows, inward, sectors",
  col_names = TRUE)

nbu_inward_by_sector_y <- nbu_inward_by_sector_y %>%
  mutate(across(where(is.numeric), round, 2))

nbu_inward_by_sector_y <- nbu_inward_by_sector_y %>%
  pivot_longer(
    cols = -Sector,
    names_to = "Year",
    values_to = "DirectInvestmentTotal"
  )

# 1.4 Read total outward FDI, positions by regions
nbu_outward_by_regions_y <- read_excel(
  "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/NBU/Direct Investment in Ukraine_total_y.xlsx",
  sheet = "Positions, outward, regions",
  col_names = TRUE)

nbu_outward_by_regions_y <- nbu_outward_by_regions_y %>%
  pivot_longer(
    cols = -Region,
    names_to = "Year",
    values_to = "Direct investment total"
  ) %>%
  mutate(
    Year = as.integer(sub("_.*", "", Year))
  )

# 1.5 Read total outward FDI, positions by countries
nbu_outward_by_country_y <- read_excel(
  "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/NBU/Direct Investment in Ukraine_total_y.xlsx",
  sheet = "Positions, outward, countries",
  col_names = TRUE)

nbu_outward_by_country_y <- nbu_outward_by_country_y %>%
  pivot_longer(
    cols = -Country,
    names_to = "Year",
    values_to = "Direct investment total (in million USD)"
  ) %>%
  mutate(
    Year = as.integer(sub("_.*", "", Year))
  )

# 1.6 Read total outward FDI, positions by sectors
nbu_outward_by_sectors_y <- read_excel(
  "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/NBU/Direct Investment in Ukraine_total_y.xlsx",
  sheet = "Positions, outward, sectors",
  col_names = TRUE)

nbu_outward_by_sectors_y <- nbu_outward_by_sectors_y %>%
  pivot_longer(
    cols = -Sector,
    names_to = "Year",
    values_to = "Direct investment total (in million USD)"
  ) %>%
  mutate(
    Year = as.integer(sub("_.*", "", Year))
  )

#### DREAM ####

file_list <- list.files(
  path = "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/DREAM/Projects", 
  pattern = "*.xlsx", full.names = TRUE)

dream <- map_dfr(file_list, ~{
  tmp <- read_excel(.x)
  tmp %>%
    mutate(
      vintage = as.Date(
        str_extract(basename(.x), "\\d{4}-\\d{2}-\\d{2}"),
        format = "%Y-%m-%d"
      )
    ) %>%
    relocate(vintage, .before = 1)
})

dream <- subset(dream, select = -c(`Link to Portal`, `Initiator type`, `Project author`, Initiator, `Management body`, 
                                   Implementer, Balancer, `Locality type`, `Strategic documents`, `Legal basis`,
                                   `Shelter type`, `Canteen type`, `MOS Facility`, `MOH Facility`, `RDDP code`))
# turn the date var into YearMoth and Year and Month vars
# range: 2023-09-2026-02 (30 unique months available)

dream <- dream %>%
  mutate(
    Year = as.integer(substr(Date, 1, 4)),
    Month = as.integer(substr(Date, 6, 7)),
    YearMonth = paste0(Year, "-", sprintf("%02d", Month))
  )

# plot project creation over time

# dream %>%
#   count(YearMonth) %>%
#   ggplot(aes(x = YearMonth, y = n, group = 1)) +
#   geom_line() +
#   theme_minimal() +
#   labs(
#     x = "Month",
#     y = "Projects",
#     title = "Projects by month"
#   ) +
#   theme(axis.text.x = element_text(angle = 90))


projects_changed <- dream %>%
  group_by(`Project code`) %>%
  filter(n_distinct(`Project status`, na.rm = TRUE) > 1) %>%
  ungroup()

# # How many unique active or completed projects do not have a funding source recorded?
#
# dream %>%
#   filter(
#     `Project status`%in% c("active", "complete"),
#     is.na(`Funding source`)
#   ) %>%
#   summarise(
#     n_projects = n_distinct(`Project code`)
#   )
# 
# dream %>%
#   filter(
#     `Project status`%in% c("unsuccessful", "cancelled", "pending"),
#     is.na(`Funding source`)
#   ) %>%
#   summarise(
#     n_projects = n_distinct(`Project code`)
#   )
# 
# dream %>%
#   filter(
#     `Project status`%in% c("active", "complete"),
#     `Committed funding, ₴` == 0
#   ) %>%
#   summarise(
#     n_projects = n_distinct(`Project code`)
#   )

# Number and share of projects with funding changes

funding_changes <- dream %>%
  group_by(`Project code`) %>%
  summarise(
    min_funding = min(`Committed funding, ₴`, na.rm = TRUE),
    max_funding = max(`Committed funding, ₴`, na.rm = TRUE),
    changed = min_funding != max_funding,
    .groups = "drop"
  )

# determine the count
funding_changes %>%
  summarise(
    projects_changed = sum(changed),
    total_projects = n(),
    share_changed = 100 * mean(changed)
  )

# determine which projects changed a lot
largest_changes <- dream %>%
  group_by(`Project code`) %>%
  summarise(
    min_funding = min(`Committed funding, ₴`, na.rm = TRUE),
    max_funding = max(`Committed funding, ₴`, na.rm = TRUE),
    change = max_funding - min_funding,
    .groups = "drop"
  ) %>%
  filter(change > 0) %>%
  arrange(desc(change))

projectstatus <- dream %>%
  group_by(`Project status`, Region, District) %>%
  summarise(
    n_projects = n_distinct(`Project code`),
    .groups = "drop"
  ) %>%
  arrange(`Project status`, desc(n_projects))

# Sort funding sources in two groups

# Create a list of all region and district names
local_units <- c(
  unique(na.omit(dream$Region)),
  unique(na.omit(dream$District))
)

# Clean names
local_units <- local_units %>%
  trimws() %>%
  unique()

dream <- dream %>%
  mutate(
    FundingSourceGroup = sapply(
      `Funding source`,
      function(x){
        
        if(is.na(x)) return(NA_character_)
        
        if(any(
          str_detect(
            str_to_lower(x),
            str_to_lower(local_units)
          ),
          na.rm = TRUE
        )){
          "LocalFunders"
        } else {
          "InstitutionalFunders"
        }
      }
    )
  )

dream <- dream %>%
  relocate(FundingSourceGroup, .before = 24)

#--------------------
# DREAM database ADM2
#-----------------

# collapse the project-level dataframe to a year-district dataframe with project counts
# the date is not the scrape date but the date when the project was created.

dream_cross <- dream %>%
  group_by(Year, Region, District) %>%
  summarise(
    
    project_count = n_distinct(`Project code`),
    
    # status
    active_projects =
      n_distinct(`Project code`[`Project status` == "active"]),
    
    complete_projects =
      n_distinct(`Project code`[`Project status` == "complete"]),
    
    cancelled_projects =
      n_distinct(`Project code`[`Project status` == "cancelled"]),
    
    pending_projects =
      n_distinct(`Project code`[`Project status` == "pending"]),
    
    unsuccessful_projects =
      n_distinct(`Project code`[`Project status` == "unsuccessful"]),
    
    # funding source group
    local_funder_projects =
      n_distinct(`Project code`[
        FundingSourceGroup == "LocalFunders"
      ]),
    
    institutional_funder_projects =
      n_distinct(`Project code`[
        FundingSourceGroup == "InstitutionalFunders"
      ]),
    
    # funding form
    grant_projects =
      n_distinct(`Project code`[`Funding form` == "grant"]),
    
    loan_projects =
      n_distinct(`Project code`[`Funding form` == "loan"]),
    
    contricution_projects =
      n_distinct(`Project code`[`Funding form` == "contribution"]),
    
    # Type of assistance
    financial_projects = 
      n_distinct(`Project code`[`Type of assistance` == "financial support"]),
    
    nonfinancial_projects = 
      n_distinct(`Project code`[`Type of assistance` == "non-financial support"]),
    
    non_andfin_projects =
      n_distinct(`Project code`[`Type of assistance` == "financial support, non-financial support"]),
    
    #sectors
    industry_trade_services_projects =
      n_distinct(`Project code`[Sector == "Industry, Trade and Services"]),
    
    energy_extractives_projects =
      n_distinct(`Project code`[Sector == "Energy and Extractives"]),
    
    transportation_projects =
      n_distinct(`Project code`[Sector == "Transportation Services"]),
    
    water_sanitation_waste_projects =
      n_distinct(`Project code`[Sector == "Water, Sanitation and Waste Mngmt"]),
    
    public_administration_projects =
      n_distinct(`Project code`[Sector == "Public Administration"]),
    
    health_projects =
      n_distinct(`Project code`[Sector == "Health Care"]),
    
    education_projects =
      n_distinct(`Project code`[Sector == "Education"]),
    
    social_protection_projects =
      n_distinct(`Project code`[Sector == "Social Protection"]),
    
    communications_it_projects =
      n_distinct(`Project code`[Sector == "Communications and IT"]),
    
    agriculture_projects =
      n_distinct(`Project code`[Sector == "Agriculture, Fishing, Foresty"]),
    
    financial_sector_projects =
      n_distinct(`Project code`[Sector == "Financial Sector"]),
    
    other_sector_projects =
      n_distinct(`Project code`[Sector == "Other"]),
    
    # financial aggregates
    budget_total =
      sum(`Overall estimated budget, ₴`, na.rm = TRUE),
    
    committed_total =
      sum(`Committed funding, ₴`, na.rm = TRUE),
    
    contract_total =
      sum(as.numeric(gsub("-", "", `Contract value, ₴`)), 
      na.rm = TRUE),
    
    .groups = "drop"
  )

#---------------------
# Transition variables
#---------------------

# create transition variables

dream_transitions <- dream %>%
  arrange(`Project code`, vintage) %>%
  group_by(`Project code`) %>%
  mutate(
    previous_status = lag(`Project status`)
  ) %>%
  ungroup()

dream_transitions <- dream_transitions %>%
  filter(
    !is.na(previous_status), 
    previous_status != `Project status`
  ) %>%
  group_by(
    Year,
    Region,
    District,
    previous_status,
    `Project status`
  ) %>%
  summarise(
    n_projects = n_distinct(`Project code`),
    .groups = "drop"
  ) %>%
  tidyr::pivot_wider(
    names_from = c(previous_status, `Project status`),
    values_from = n_projects,
    names_glue = "{previous_status}_to_{`Project status`}",
    values_fill = 0
  )

# merge stocks and transition panels

dream_cross <- dream_cross %>%
  left_join(
    dream_transitions,
    by = c(
      "Year",
      "Region",
      "District"
    )
  )

# Make transition table for latex

transition_counts <- dream_cross %>%
  summarise(
    pending_to_active      = sum(pending_to_active, na.rm = TRUE),
    active_to_complete     = sum(active_to_complete, na.rm = TRUE),
    active_to_cancelled    = sum(active_to_cancelled, na.rm = TRUE),
    pending_to_cancelled   = sum(pending_to_cancelled, na.rm = TRUE),
    pending_to_unsuccessful= sum(pending_to_unsuccessful, na.rm = TRUE),
    active_to_unsuccessful = sum(active_to_unsuccessful, na.rm = TRUE)
  ) %>%
  tidyr::pivot_longer(
    everything(),
    names_to = "Transition",
    values_to = "Projects"
  ) %>%
  arrange(desc(Projects))

# # code for Latex table
# print(
#   xtable(transition_counts),
#   include.rownames = FALSE
# )

# since 22 unique projects (0.13% of sample) have more than one project location,
# I am dropping them from the sample. Determined by the following:

dream_cross <- dream_cross %>%
  filter(!grepl(",", Region))

# write.csv(sf::st_drop_geometry(dream_cross),  "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/dream_cross.csv",
#   row.names = FALSE)

#--------------------
# DREAM database ADM3
#--------------------

# create ADM3 hromada (community) level data from dream

dream_adm3 <- dream %>%
  mutate(
    Community = sub(",.*$", "", Community)
  )

dream_adm3 <- dream_adm3 %>%
  group_by(
    Year,
    Month,
    YearMonth,
    Region,
    District,
    Community
  ) %>%
  summarise(
    
    project_count = n_distinct(`Project code`),
    
    # status
    active_projects =
      n_distinct(`Project code`[`Project status` == "active"]),
    
    complete_projects =
      n_distinct(`Project code`[`Project status` == "complete"]),
    
    cancelled_projects =
      n_distinct(`Project code`[`Project status` == "cancelled"]),
    
    pending_projects =
      n_distinct(`Project code`[`Project status` == "pending"]),
    
    unsuccessful_projects =
      n_distinct(`Project code`[`Project status` == "unsuccessful"]),
    
    # funding source group
    local_funder_projects =
      n_distinct(`Project code`[
        FundingSourceGroup == "LocalFunders"
      ]),
    
    institutional_funder_projects =
      n_distinct(`Project code`[
        FundingSourceGroup == "InstitutionalFunders"
      ]),
    
    # funding form
    grant_projects =
      n_distinct(`Project code`[`Funding form` == "grant"]),
    
    loan_projects =
      n_distinct(`Project code`[`Funding form` == "loan"]),
    
    contricution_projects =
      n_distinct(`Project code`[`Funding form` == "contribution"]),
    
    # Type of assistance
    financial_projects =
      n_distinct(`Project code`[
        `Type of assistance` == "financial support"
      ]),
    
    nonfinancial_projects =
      n_distinct(`Project code`[
        `Type of assistance` == "non-financial support"
      ]),
    
    non_andfin_projects =
      n_distinct(`Project code`[
        `Type of assistance` ==
          "financial support, non-financial support"
      ]),
    
    # sectors
    industry_trade_services_projects =
      n_distinct(`Project code`[
        Sector == "Industry, Trade and Services"
      ]),
    
    energy_extractives_projects =
      n_distinct(`Project code`[
        Sector == "Energy and Extractives"
      ]),
    
    transportation_projects =
      n_distinct(`Project code`[
        Sector == "Transportation Services"
      ]),
    
    water_sanitation_waste_projects =
      n_distinct(`Project code`[
        Sector == "Water, Sanitation and Waste Mngmt"
      ]),
    
    public_administration_projects =
      n_distinct(`Project code`[
        Sector == "Public Administration"
      ]),
    
    health_projects =
      n_distinct(`Project code`[
        Sector == "Health Care"
      ]),
    
    education_projects =
      n_distinct(`Project code`[
        Sector == "Education"
      ]),
    
    social_protection_projects =
      n_distinct(`Project code`[
        Sector == "Social Protection"
      ]),
    
    communications_it_projects =
      n_distinct(`Project code`[
        Sector == "Communications and IT"
      ]),
    
    agriculture_projects =
      n_distinct(`Project code`[
        Sector == "Agriculture, Fishing, Foresty"
      ]),
    
    financial_sector_projects =
      n_distinct(`Project code`[
        Sector == "Financial Sector"
      ]),
    
    other_sector_projects =
      n_distinct(`Project code`[
        Sector == "Other"
      ]),
    
    # financial aggregates
    budget_total =
      sum(`Overall estimated budget, ₴`, na.rm = TRUE),
    
    committed_total =
      sum(`Committed funding, ₴`, na.rm = TRUE),
    
    contract_total =
      sum(
        as.numeric(gsub("-", "", `Contract value, ₴`)),
        na.rm = TRUE
      ),
    
    .groups = "drop"
  )

# write.csv(sf::st_drop_geometry(dream_adm3),  "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/dream_adm3.csv",
#           row.names = FALSE)


# ======================
# Independent variables
# ======================

#### IATI aid data ####

iati <- read_xlsx("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/IATI/CountryDevFinData.xlsx")

iati <- iati[iati$ProviderOrganisationType== "10 - Government", ]

iati <- iati %>%
  mutate(
    Budget = `Value (USD) (Budget)` / 1000000,
    Disbursement = `Value (USD) (Disbursement, Expenditure)` / 1000000
  )

iati_sum <- iati %>% 
  group_by(Year) %>%
  summarise(
    IATIBudget_total = sum(`Budget`, na.rm = TRUE),
    IATIDisbursement_total = sum(`Disbursement`, na.rm = TRUE),
    IATITotal = IATIBudget_total + IATIDisbursement_total,
    .groups = "drop"
  )

iati_sum <- iati_sum %>%
  mutate(
    IATITotal = comma(IATITotal),
    IATIBudget_total = comma(IATIBudget_total),
    IATIDisbursement_total = comma(IATIDisbursement_total)
  )

iati_sum <- iati_sum %>%
  mutate(Year = as.numeric(Year),
         IATITotal = as.numeric(gsub(",", "", IATITotal))
  )

# write.csv(iati_sum, "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/iati_sum.csv",
#           row.names = F)

# ======================
# Market Size variables 
# ======================

#### GDP ####
# ADM0 - 1987-2024
gdp <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/WBG/GDPWorldWBG.csv", 
                check.names = FALSE, sep = ";")

gdp$GDP <- gdp$GDP / 1000000

gdp <- gdp %>%
  mutate(
    ADM0 = "Ukraine"
    ) %>%
  filter(Year >= 2000, Year <= 2026)

# write.csv(gdp, "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/gdp.csv",
#          row.names =F)

# ADM1 - 2004-2021
reggdp <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Ukrstat/GDPregionalUA.csv",
                   check.names = FALSE, sep = ";")

reggdp <- subset(reggdp, select = -c(Indicator, Economic_activity_type, Frequency, 
                                     Unit_of_measure, Scaling, Decimals_displayed, 
                                     Observation_flag, Dataset_notes, Timeseries_notes,
                                     Observation_notes, `2002`, `2003`))

reggdp <- reggdp %>%
  pivot_longer(
    cols = -ADM1,
    names_to = "Year",
    values_to = "RegGDPUAH"
  )

reggdp <- reggdp %>%
  mutate(
    ADM1 = recode(
    ADM1,
    "Ivano-Frankivska" = "Ivanofrankivska"
  ))

# write.csv(reggdp, "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/reggdp.csv",
#           row.names = F)

#### Population ####

language <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language//Whole Ukraine/LanguageUA.csv", 
                     check.names = F, sep = ";")

names(language)[1] <- "ADM1"
names(language)[2] <- "Language"

language <- language %>%
  mutate(
    ADM1 = trimws(ADM1),
    ADM1 = na_if(ADM1, "")
  ) %>%
  fill(ADM1, .direction = "down")

language <- language %>%
  filter(!is.na(Language) & trimws(Language) != "")

language <- language %>%
  mutate(
    ADM1 = str_remove(ADM1, "\\s+[Oo]blast$")
  )

population <- language %>%
  filter(Language == "Total") %>%
  select(ADM1, Population2001 = `Population of the region, persons`)

#write.csv(population, "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/population.csv",
#          row.names = F)

#### Language ####

language <- language %>%
  filter(
    Language != "Total",
    ADM1 != "Ukraina",
    ADM1 != "Avtonomna Respublika Krym")

language <- language %>%
  mutate(
    `Share in the total population of the region, %` =
      as.numeric(`Share in the total population of the region, %`)
  ) %>%
  filter(!is.na(`Share in the total population of the region, %`))

language <- language %>%
  mutate(
    Language = case_when(
      Language %in% c("Ukrainian", "Russian") ~ Language,
      TRUE ~ "OtherLanguagesPct"
    )
  ) %>%
  group_by(ADM1, Language) %>%
  summarise(
    `Share in the total population of the region, %` = sum(`Share in the total population of the region, %`, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = Language,
    values_from = `Share in the total population of the region, %`,
    values_fill = 0
  )

language <- language %>%
  rename(
    UkrainianPct = Ukrainian,
    RussianPct = Russian
  )

# write.csv(language, "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/language.csv",
#          row.names = F)

#### Population by nationality and language ####

#### Vinnytska Oblast ####

vinnytska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Vinnytska_PopLangNat.csv", 
                       sep = ";", header = T, stringsAsFactors = F)

names(vinnytska)[1] <- "City"
names(vinnytska)[2] <- "Nationality"

# Convert empty strings to NA
vinnytska$City[vinnytska$City == ""] <- NA

# Fill City down
vinnytska <- vinnytska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

vinnytska <- vinnytska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

vinnytska <- vinnytska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

vinnytska <- vinnytska %>%
  mutate(
    ADM2 = recode(
      ADM2,
      
      # Zhmerynka raion
      "Barskyi" = "Zhmerynka",
      "Zhmerynskyi" = "Zhmerynka",
      
      # Vinnytsia raion
      "Vinnytskyi" = "Vinnytsia",
      "Litynskyi" = "Vinnytsia",
      "Tyvrivskyi" = "Vinnytsia",
      "Nemyrivskyi" = "Vinnytsia",
      
      # Haisyn raion
      "Haisynskyi" = "Haisyn",
      "Illinetskyi" = "Haisyn",
      "Teplytskyi" = "Haisyn",
      "Trostianetskyi" = "Haisyn",
      "Bershadskyi" = "Haisyn",
      "Ladyzhynska" = "Haisyn",
      
      # Khmilnyk raion
      "Khmilnytskyi" = "Khmilnyk",
      "Kalynivskyi" = "Khmilnyk",
      "Koziatynskyi" = "Khmilnyk",
      "Lypovetskyi" = "Khmilnyk",
      "Orativskyi" = "Khmilnyk",
      "Pohrebyshchenskyi" = "Khmilnyk",
      
      # Mohyliv-Podilskyi raion
      "Mohyliv-Podilskyi" = "Mohyliv-Podilskyi",
      "Murovanokurylovetskyi" = "Mohyliv-Podilskyi",
      "Chernivetskyi" = "Mohyliv-Podilskyi",
      "Yampilskyi" = "Mohyliv-Podilskyi",
      
      # Tulchyn raion
      "Tulchynskyi" = "Tulchyn",
      "Tomashpilskyi" = "Tulchyn",
      "Kryzhopilskyi" = "Tulchyn",
      "Pishchanskyi" = "Tulchyn",
      "Chechelnytskyi" = "Tulchyn",
      "Sharhorodskyi" = "Tulchyn"
    )
  )

vinnytska <- vinnytska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

vinnytska <- vinnytska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

vinnytska <- vinnytska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

vinnytska <- vinnytska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
    ) %>%
  ungroup()

#### Volynska Oblast #### 

volynska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Volynska_PopLangNat.csv", 
                      sep = ";", header = T, stringsAsFactors = F)

names(volynska)[1] <- "City"
names(volynska)[2] <- "Nationality"

# Convert empty strings to NA
volynska$City[volynska$City == ""] <- NA

# Fill City down
volynska <- volynska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

volynska <- volynska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

volynska <- volynska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

volynska <- volynska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # KAMIN-KASHYRSKYI RAION
      "Kamin-Kashyrskyi" = "Kamin-Kashyrskyi",
      "Liubeshivskyi" = "Kamin-Kashyrskyi",
      "Manevytskyi" = "Kamin-Kashyrskyi",
      
      # KOVEL RAION
      "Kovelskyi" = "Kovel",
      "Liubomlskyi" = "Kovel",
      "Ratnivskyi" = "Kovel",
      "Starovyzhivskyi" = "Kovel",
      "Shatskyi" = "Kovel",
      "Turiiskyi" = "Kovel",
      
      # LUTSK RAION
      "Lutskyi" = "Lutsk",
      "Horokhivskyi" = "Lutsk",
      "Kivertsivskyi" = "Lutsk",
      "Rozhyshchenskyi" = "Lutsk",
      "Lokachynskyi" = "Lutsk",
      
      # VOLODYMYR RAION
      "Volodymyr-Volynskyi" = "Volodymyr",
      "Ivanychivskyi" = "Volodymyr"
    )
  )

volynska <- volynska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

volynska <- volynska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

volynska <- volynska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

volynska <- volynska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Dnipropetrovska ####

dnipropetrovska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Dnipropetrovska_PopLangNat.csv", 
                     sep = ";", header = T, stringsAsFactors = F)

names(dnipropetrovska)[1] <- "City"
names(dnipropetrovska)[2] <- "Nationality"

# Convert empty strings to NA
dnipropetrovska$City[dnipropetrovska$City == ""] <- NA

# Fill City down
dnipropetrovska <- dnipropetrovska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

dnipropetrovska <- dnipropetrovska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

dnipropetrovska <- dnipropetrovska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

dnipropetrovska <- dnipropetrovska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # DNIPROVSKYI RAION
      "Dnipropetrovskyi" = "Dniprovskyi",
      "Krynychanskyi" = "Dniprovskyi",
      "Solonianskyi" = "Dniprovskyi",
      "Tsarychanskyi" = "Dniprovskyi",
      "Petrykivskyi" = "Dniprovskyi",
      
      # KRYVORIZKYI RAION
      "Kryvorizkyi" = "Kryvorizkyi",
      "Apostolivskyi" = "Kryvorizkyi",
      "Sofiivskyi" = "Kryvorizkyi",
      "Shyrokivskyi" = "Kryvorizkyi",
      
      # KAMIANSKYI RAION
      "Verkhnodniprovskyi" = "Kamianskyi",
      "Piatykhatskyi" = "Kamianskyi",
      "Kamianskyi" = "Kamianskyi",
      
      # NIKOPOLSKYI RAION
      "Nikopolskyi" = "Nikopolskyi",
      "Tomakivskyi" = "Nikopolskyi",
      
      # NOVOMOSKOVSKYI RAION
      "Novomoskovskyi" = "Novomoskovskyi",
      "Mahdalynivskyi" = "Novomoskovskyi",
      
      # PAVLOHRADSKYI RAION
      "Pavlohradskyi" = "Pavlohradskyi",
      "Yurivskyi" = "Pavlohradskyi",
      
      # SYNELNYKIVSKYI RAION
      "Synelnykivskyi" = "Synelnykivskyi",
      "Pokrovskyi" = "Synelnykivskyi",
      "Vasylkivskyi Raion (Dnipropetrovska Oblast)" = "Synelnykivskyi",
      "Mezhivskyi" = "Synelnykivskyi",
      "Petropavlivskyi" = "Synelnykivskyi",
      "Blyzniukivskyi" = "Synelnykivskyi"
    )
  )

dnipropetrovska <- dnipropetrovska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

dnipropetrovska <- dnipropetrovska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

dnipropetrovska <- dnipropetrovska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

dnipropetrovska <- dnipropetrovska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Donetska ####

donetska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Donetska_PopLangNat.csv", 
                            sep = ";", header = T, stringsAsFactors = F)

names(donetska)[1] <- "City"
names(donetska)[2] <- "Nationality"

# Convert empty strings to NA
donetska$City[donetska$City == ""] <- NA

# Fill City down
donetska <- donetska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

donetska <- donetska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

donetska <- donetska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

donetska <- donetska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # BAKHMUTSKYI RAION
      "Artemivskyi" = "Bakhmutskyi",
      "Bakhmutskyi" = "Bakhmutskyi",
      
      # VOLNOVASKYI RAION
      "Volnovaskyi" = "Volnovaskyi",
      "Velykonovosilkivskyi" = "Volnovaskyi",
      
      # POKROVSKYI RAION
      "Krasnoarmiiskyi" = "Pokrovskyi",
      "Dobropilskyi" = "Pokrovskyi",
      "Oleksandrivskyi" = "Pokrovskyi",
      
      # KRAMATORSKYI RAION
      "Slovianskyi" = "Kramatorskyi",
      "Krasnolymanskyi" = "Kramatorskyi",
      "Kostiantynivskyi" = "Kramatorskyi",
      
      # HORLIVSKYI RAION
      "Yasynuvatskyi" = "Horlivskyi",
      
      # DONETSKYI RAION
      "Marinskyi" = "Donetskyi",
      
      # KALMIUSKYI RAION
      "Starobeshivskyi" = "Kalmiuskyi",
      "Amvrosiivskyi" = "Kalmiuskyi",
      "Shakhtarskyi" = "Kalmiuskyi",
      
      # MARIUPOLSKYI RAION
      "Pershotravnevyi" = "Mariupolskyi",
      "Volodarskyi" = "Mariupolskyi",
      "Novoazovskyi" = "Mariupolskyi",
      "Telmanivskyi" = "Mariupolskyi"
    )
  )

donetska <- donetska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

donetska <- donetska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

donetska <- donetska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

donetska <- donetska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Zhytomyrska ####

zhytomyrska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Zhytomyrska_PopLangNat.csv", 
                     sep = ";", header = T, stringsAsFactors = F)

names(zhytomyrska)[1] <- "City"
names(zhytomyrska)[2] <- "Nationality"

# Convert empty strings to NA
zhytomyrska$City[zhytomyrska$City == ""] <- NA

# Fill City down
zhytomyrska <- zhytomyrska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

zhytomyrska <- zhytomyrska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

zhytomyrska <- zhytomyrska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

zhytomyrska <- zhytomyrska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # ZHYTOMYRSKYI RAION
      "Andrushivskyi" = "Zhytomyrskyi",
      "Brusylivskyi" = "Zhytomyrskyi",
      "Chudnivskyi" = "Zhytomyrskyi",
      "Korostyshivskyi" = "Zhytomyrskyi",
      "Popilnianskyi" = "Zhytomyrskyi",
      "Radomyshlskyi" = "Zhytomyrskyi",
      "Cherniakhivskyi" = "Zhytomyrskyi",
      "Zhytomyrskyi" = "Zhytomyrskyi",
      
      # BERDYCHIVSKYI RAION
      "Berdychivskyi" = "Berdychivskyi",
      "Liubarskyi" = "Berdychivskyi",
      "Romanivskyi" = "Berdychivskyi",
      "Ruzhynskyi" = "Berdychivskyi",
      
      # KOROSTENSKYI RAION
      "Korostenskyi" = "Korostenskyi",
      "Luhynskyi" = "Korostenskyi",
      "Malynskyi" = "Korostenskyi",
      "Narodytskyi" = "Korostenskyi",
      "Olevskyi" = "Korostenskyi",
      "Ovrutskyi" = "Korostenskyi",
      
      # ZVIAHELSKYI RAION
      "Baranivskyi" = "Zviahelskyi",
      "Novohrad-Volynskyi" = "Zviahelskyi",
      "Yemilchynskyi" = "Zviahelskyi",
      "Volodarsko-Volynskyi" = "Zviahelskyi",
      "Chervonoarmiiskyi" = "Zviahelskyi"
    )
  )

zhytomyrska <- zhytomyrska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

zhytomyrska <- zhytomyrska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

zhytomyrska <- zhytomyrska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

zhytomyrska <- zhytomyrska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Zakarpatska ####

zakarpatska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Zakarpatska_PopLangNat.csv", 
                        sep = ";", header = T, stringsAsFactors = F)

names(zakarpatska)[1] <- "City"
names(zakarpatska)[2] <- "Nationality"

# Convert empty strings to NA
zakarpatska$City[zakarpatska$City == ""] <- NA

# Fill City down
zakarpatska <- zakarpatska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

zakarpatska <- zakarpatska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

zakarpatska <- zakarpatska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

zakarpatska <- zakarpatska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # BEREHIVSKYI RAION
      "Berehivskyi" = "Berehivskyi",
      "Vynohradivskyi" = "Berehivskyi",
      
      # KHUSTSKYI RAION
      "Khustskyi" = "Khustskyi",
      "Irshavskyi" = "Khustskyi",
      
      # MUKACHIVSKYI RAION
      "Mukachivskyi" = "Mukachivskyi",
      "Svaliavskyi" = "Mukachivskyi",
      
      # RAKHIVSKYI RAION
      "Rakhivskyi" = "Rakhivskyi",
      
      # TIACHIVSKYI RAION
      "Tiachivskyi" = "Tiachivskyi",
      
      # UZHHORODSKYI RAION
      "Uzhhorodskyi" = "Uzhhorodskyi",
      "Perechynskyi" = "Uzhhorodskyi",
      "Velykobereznianskyi" = "Uzhhorodskyi",
      "Volovetskyi" = "Uzhhorodskyi",
      "Mizhhirskyi" = "Uzhhorodskyi"
    )
  )

zakarpatska <- zakarpatska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

zakarpatska <- zakarpatska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

zakarpatska <- zakarpatska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

zakarpatska <- zakarpatska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Zaporizka ####

zaporizka <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Zaporizka_PopLangNat.csv", 
                        sep = ";", header = T, stringsAsFactors = F)

names(zaporizka)[1] <- "City"
names(zaporizka)[2] <- "Nationality"

# Convert empty strings to NA
zaporizka$City[zaporizka$City == ""] <- NA

# Fill City down
zaporizka <- zaporizka %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

zaporizka <- zaporizka %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

zaporizka <- zaporizka %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

zaporizka <- zaporizka %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # BERDIANSKYI RAION
      "Berdianskyi" = "Berdianskyi",
      "Prymorskyi" = "Berdianskyi",
      "Chernihivskyi" = "Berdianskyi",
      "Bilmakskyi" = "Berdianskyi", # formerly Kuibyshevskyi
      "Kuibyshevskyi" = "Berdianskyi",
      
      # VASYLIVSKYI RAION
      "Vasylivskyi" = "Vasylivskyi",
      "Kamiansko-Dniprovskyi" = "Vasylivskyi",
      "Velykobilozerskyi" = "Vasylivskyi",
      "Mykhailivskyi" = "Vasylivskyi",
      
      # ZAPORIZKYI RAION
      "Zaporizkyi" = "Zaporizkyi",
      "Vilnianskyi" = "Zaporizkyi",
      "Novomykolaivskyi" = "Zaporizkyi",
      
      # MELITOPOLSKYI RAION
      "Melitopolskyi" = "Melitopolskyi",
      "Veselivskyi" = "Melitopolskyi",
      "Pryazovskyi" = "Melitopolskyi",
      "Yakymivskyi" = "Melitopolskyi",
      
      # POLOHIVSKYI RAION
      "Polohivskyi" = "Polohivskyi",
      "Rozivskyi" = "Polohivskyi",
      "Orikhivskyi" = "Polohivskyi",
      "Huliaipilskyi" = "Polohivskyi",
      "Tokmatskyi" = "Polohivskyi"
    )
  )

zaporizka <- zaporizka %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

zaporizka <- zaporizka %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

zaporizka <- zaporizka %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

zaporizka <- zaporizka %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Ivano-Frankivska ####

ivanofrankivska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/IvanoFrankivska_PopLangNat.csv", 
                      sep = ";", header = T, stringsAsFactors = F)

names(ivanofrankivska)[1] <- "City"
names(ivanofrankivska)[2] <- "Nationality"

# Convert empty strings to NA
ivanofrankivska$City[ivanofrankivska$City == ""] <- NA

# Fill City down
ivanofrankivska <- ivanofrankivska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

ivanofrankivska <- ivanofrankivska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

ivanofrankivska <- ivanofrankivska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

ivanofrankivska <- ivanofrankivska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # VERKHOVYNSKYI RAION
      "Verkhovynskyi" = "Verkhovynskyi",
      
      # KALUSKYI RAION
      "Kaluskyi" = "Kaluskyi",
      "Dolynskyi" = "Kaluskyi",
      "Rozhniativskyi" = "Kaluskyi",
      
      # KOLOMYISKYI RAION
      "Kolomyiskyi" = "Kolomyiskyi",
      "Horodenkivskyi" = "Kolomyiskyi",
      "Sniatynskyi" = "Kolomyiskyi",
      
      # KOSIVSKYI RAION
      "Kosivskyi" = "Kosivskyi",
      
      # NADVIRNIANSKYI RAION
      "Nadvirnianskyi" = "Nadvirnianskyi",
      "Bohorodchanskyi" = "Nadvirnianskyi",
      
      # IVANO-FRANKIVSKYI RAION
      "Halytskyi" = "Ivano-Frankivskyi",
      "Rohatynskyi" = "Ivano-Frankivskyi",
      "Tysmenytskyi" = "Ivano-Frankivskyi",
      "Tlumatskyi" = "Ivano-Frankivskyi"
    )
  )

ivanofrankivska <- ivanofrankivska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

ivanofrankivska <- ivanofrankivska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

ivanofrankivska <- ivanofrankivska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

ivanofrankivska <- ivanofrankivska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Kyivska ####

kyivska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Kyivska_PopLangNat.csv", 
                            sep = ";", header = T, stringsAsFactors = F)

names(kyivska)[1] <- "City"
names(kyivska)[2] <- "Nationality"

# Convert empty strings to NA
kyivska$City[kyivska$City == ""] <- NA

# Fill City down
kyivska <- kyivska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

kyivska <- kyivska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

kyivska <- kyivska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

kyivska <- kyivska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # BILOTSERKIVSKYI RAION
      "Bilotserkivskyi" = "Bilotserkivskyi",
      "Bohuslavskyi" = "Bilotserkivskyi",
      "Rokytnianskyi" = "Bilotserkivskyi",
      "Skvyrskyi" = "Bilotserkivskyi",
      "Stavyshchenskyi" = "Bilotserkivskyi",
      "Tarashchanskyi" = "Bilotserkivskyi",
      "Tetiivskyi" = "Bilotserkivskyi",
      "Volodarskyi" = "Bilotserkivskyi",
      
      # BORYSPILSKYI RAION
      "Boryspilskyi" = "Boryspilskyi",
      "Baryshivskyi" = "Boryspilskyi",
      "Yahotynskyi" = "Boryspilskyi",
      "Pereiaslav-Khmelnytskyi" = "Boryspilskyi",
      "Zghurivskyi" = "Boryspilskyi",
      
      # BROVARSKYI RAION
      "Brovarskyi" = "Brovarskyi",
      
      # BUCHANSKYI RAION
      "Borodianskyi" = "Buchanskyi",
      "Kyievo-Sviatoshynskyi" = "Buchanskyi",
      "Makarivskyi" = "Buchanskyi",
      
      # FASTIVSKYI RAION
      "Fastivskyi" = "Fastivskyi",
      "Vasylkivskyi" = "Fastivskyi",
      
      # OBUKHIVSKYI RAION
      "Obukhivskyi" = "Obukhivskyi",
      "Kaharlytskyi" = "Obukhivskyi",
      "Myronivskyi" = "Obukhivskyi",
      
      # VYSHHORODSKYI RAION
      "Vyshhorodskyi" = "Vyshhorodskyi",
      "Ivankivskyi" = "Vyshhorodskyi",
      "Poliskyi" = "Vyshhorodskyi"
    )
  )

kyivska <- kyivska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

kyivska <- kyivska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

kyivska <- kyivska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

kyivska <- kyivska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Kirovohradska ####

kirovohradska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Kirovohradska_PopLangNat.csv", 
                    sep = ";", header = T, stringsAsFactors = F)

names(kirovohradska)[1] <- "City"
names(kirovohradska)[2] <- "Nationality"

# Convert empty strings to NA
kirovohradska$City[kirovohradska$City == ""] <- NA

# Fill City down
kirovohradska <- kirovohradska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

kirovohradska <- kirovohradska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

kirovohradska <- kirovohradska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

kirovohradska <- kirovohradska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # HOLOVANIVSKYI RAION
      "Holovanivskyi" = "Holovanivskyi",
      "Vilshanskyi" = "Holovanivskyi",
      "Haivoronskyi" = "Holovanivskyi",
      "Novoarkhanhelskyi" = "Holovanivskyi",
      "Ulianovskyi" = "Holovanivskyi", 
      
      # KROPYVNYTSKYI RAION
      "Kirovohradskyi" = "Kropyvnytskyi",
      "Bobrynetskyi" = "Kropyvnytskyi",
      "Dolynskyi" = "Kropyvnytskyi",
      "Kompaniivskyi" = "Kropyvnytskyi",
      "Novhorodkivskyi" = "Kropyvnytskyi",
      "Oleksandrivskyi" = "Kropyvnytskyi",
      "Ustynivskyi" = "Kropyvnytskyi",
      
      # NOVOUKRAINSKYI RAION
      "Novoukrainskyi" = "Novoukrainskyi",
      "Dobrovelychkivskyi" = "Novoukrainskyi",
      "Malovyskivskyi" = "Novoukrainskyi",
      "Novomyrhorodskyi" = "Novoukrainskyi",
      
      # OLEKSANDRIISKYI RAION
      "Oleksandriiskyi" = "Oleksandriiskyi",
      "Znamianskyi" = "Oleksandriiskyi",
      "Onufriivskyi" = "Oleksandriiskyi",
      "Petrivskyi" = "Oleksandriiskyi",
      "Svitlovodskyi" = "Oleksandriiskyi"
    )
  )

kirovohradska <- kirovohradska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

kirovohradska <- kirovohradska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

kirovohradska <- kirovohradska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

kirovohradska <- kirovohradska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Luhanska ####

luhanska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Luhanska_PopLangNat.csv", 
                          sep = ";", header = T, stringsAsFactors = F)

names(luhanska)[1] <- "City"
names(luhanska)[2] <- "Nationality"

# Convert empty strings to NA
luhanska$City[luhanska$City == ""] <- NA

# Fill City down
luhanska <- luhanska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

luhanska <- luhanska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

luhanska <- luhanska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

luhanska <- luhanska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # STAROBILSKYI RAION
      "Starobilskyi" = "Starobilskyi",
      "Bilovodskyi" = "Starobilskyi",
      "Bilokurakynskyi" = "Starobilskyi",
      "Markivskyi" = "Starobilskyi",
      "Milovskyi" = "Starobilskyi",
      "Novopskovskyi" = "Starobilskyi",
      
      # SVATIVSKYI RAION
      "Svativskyi" = "Svativskyi",
      "Troitskyi" = "Svativskyi",
      
      # SIEVIERODONETSKYI RAION
      "Kreminskyi" = "Sievierodonetskyi",
      "Popasnianskyi" = "Sievierodonetskyi",
      
      # SHCHASTYNSKYI RAION
      "Novoaidarskyi" = "Shchastynskyi",
      "Stanychno-Luhanskyi" = "Shchastynskyi",
      
      # LUHANSKYI RAION
      "Slovianoserbskyi" = "Luhanskyi",
      
      # ALCHEVSKYI RAION
      "Perevalskyi" = "Alchevskyi",
      
      # DOVZHANSKYI RAION
      "Sverdlovskyi" = "Dovzhanskyi",
      
      # ROVENKIVSKYI RAION
      "Antratsytivskyi" = "Rovenkivskyi",
      "Lutuhynskyi" = "Rovenkivskyi",
      "Krasnodonskyi" = "Rovenkivskyi"
    )
  )

luhanska <- luhanska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

luhanska <- luhanska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

luhanska <- luhanska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

luhanska <- luhanska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Lvivska ####

lvivska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Lvivska_PopLangNat.csv", 
                     sep = ";", header = T, stringsAsFactors = F)

names(lvivska)[1] <- "City"
names(lvivska)[2] <- "Nationality"

# Convert empty strings to NA
lvivska$City[lvivska$City == ""] <- NA

# Fill City down
lvivska <- lvivska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

lvivska <- lvivska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

lvivska <- lvivska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

lvivska <- lvivska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # DROHOBYTSKYI RAION
      "Drohobytskyi" = "Drohobytskyi",
      
      # ZOLOCHIVSKYI RAION
      "Brodivskyi" = "Zolochivskyi",
      "Buskyi" = "Zolochivskyi",
      "Zolochivskyi" = "Zolochivskyi",
      
      # LVIVSKYI RAION
      "Kamianka-Buzkyi" = "Lvivskyi",
      "Peremyshlianskyi" = "Lvivskyi",
      "Pustomytivskyi" = "Lvivskyi",
      "Zhovkivskyi" = "Lvivskyi",
      "Mykolaivskyi" = "Lvivskyi",
      
      # SAMBIRSKYI RAION
      "Sambirskyi" = "Sambirskyi",
      "Starosambirskyi" = "Sambirskyi",
      "Turkivskyi" = "Sambirskyi",
      "Mostyskyi" = "Sambirskyi",
      "Horodotskyi" = "Sambirskyi",
      
      # STRYISKYI RAION
      "Stryiskyi" = "Stryiskyi",
      "Skolivskyi" = "Stryiskyi",
      "Zhydachivskyi" = "Stryiskyi",
      
      # YAVORIVSKYI RAION
      "Yavorivskyi" = "Yavorivskyi",
      
      # CHERVONOHRADSKYI RAION
      "Radekhivskyi" = "Chervonohradskyi",
      "Sokalskyi" = "Chervonohradskyi"
    )
  )

lvivska <- lvivska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

lvivska <- lvivska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

lvivska <- lvivska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

lvivska <- lvivska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Mykolaivska ####

mykolaivska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Mykolaivska_PopLangNat.csv", 
                    sep = ";", header = T, stringsAsFactors = F)

names(mykolaivska)[1] <- "City"
names(mykolaivska)[2] <- "Nationality"

# Convert empty strings to NA
mykolaivska$City[mykolaivska$City == ""] <- NA

# Fill City down
mykolaivska <- mykolaivska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

mykolaivska <- mykolaivska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

mykolaivska <- mykolaivska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

mykolaivska <- mykolaivska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # BASHTANSKYI RAION
      "Bashtanskyi" = "Bashtanskyi",
      "Bereznehuvatskyi" = "Bashtanskyi",
      "Kazankivskyi" = "Bashtanskyi",
      "Novobuzkyi" = "Bashtanskyi",
      "Snihurivskyi" = "Bashtanskyi",
      
      # MYKOLAIVSKYI RAION
      "Mykolaivskyi" = "Mykolaivskyi",
      "Berezanskyi" = "Mykolaivskyi",
      "Veselynivskyi" = "Mykolaivskyi",
      "Novoodeskyi" = "Mykolaivskyi",
      "Ochakivskyi" = "Mykolaivskyi",
      "Zhovtnevyi" = "Mykolaivskyi",
      
      # PERVOMAISKYI RAION
      "Pervomaiskyi" = "Pervomaiskyi",
      "Arbuzynskyi" = "Pervomaiskyi",
      "Bratskyi" = "Pervomaiskyi",
      "Kryvoozerskyi" = "Pervomaiskyi",
      "Vradiivskyi" = "Pervomaiskyi",
      
      # VOZNESENSKYI RAION
      "Voznesenskyi" = "Voznesenskyi",
      "Domanivskyi" = "Voznesenskyi",
      "Yelanetskyi" = "Voznesenskyi"
    )
  )

mykolaivska <- mykolaivska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

mykolaivska <- mykolaivska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

mykolaivska <- mykolaivska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

mykolaivska <- mykolaivska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Odeska ####

odeska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Odeska_PopLangNat.csv", 
                        sep = ";", header = T, stringsAsFactors = F)

names(odeska)[1] <- "City"
names(odeska)[2] <- "Nationality"

# Convert empty strings to NA
odeska$City[odeska$City == ""] <- NA

# Fill City down
odeska <- odeska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

odeska <- odeska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

odeska <- odeska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

odeska <- odeska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # BEREZIVSKYI RAION
      "Berezivskyi" = "Berezivskyi",
      "Mykolaivskyi" = "Berezivskyi",
      "Shyriaivskyi" = "Berezivskyi",
      "Ivanivskyi" = "Berezivskyi",
      
      # BILHOROD-DNISTROVSKYI RAION
      "Bilhorod-Dnistrovskyi" = "Bilhorod-Dnistrovskyi",
      "Saratskyi" = "Bilhorod-Dnistrovskyi",
      "Tatarbunarskyi" = "Bilhorod-Dnistrovskyi",
      
      # BOLHRADSKYI RAION
      "Bolhradskyi" = "Bolhradskyi",
      "Artsyzkyi" = "Bolhradskyi",
      "Tarutynskyi" = "Bolhradskyi",
      
      # IZMAILSKYI RAION
      "Izmailskyi" = "Izmailskyi",
      "Kiliiskyi" = "Izmailskyi",
      "Reniiskyi" = "Izmailskyi",
      
      # ODESKYI RAION
      "Ovidiopolskyi" = "Odeskyi",
      "Biliaivskyi" = "Odeskyi",
      "Lymanskyi" = "Odeskyi",
      "Kominternivskyi" = "Odeskyi",
      
      # PODILSKYI RAION
      "Podilskyi" = "Podilskyi",
      "Kotovskyi" = "Podilskyi",
      "Baltskyi" = "Podilskyi",
      "Ananivskyi" = "Podilskyi",
      "Liubashivskyi" = "Podilskyi",
      "Savranskyi" = "Podilskyi",
      "Oknianskyi" = "Podilskyi",
      "Krasnooknianskyi" = "Podilskyi",
      "Kodymskyi" = "Podilskyi",
      
      # ROZDILNIANSKYI RAION
      "Rozdilnianskyi" = "Rozdilnianskyi",
      "Velykomykhailivskyi" = "Rozdilnianskyi",
      "Zakharivskyi" = "Rozdilnianskyi",
      "Frunzivskyi" = "Rozdilnianskyi"
    )
  )

odeska <- odeska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

# create matching language-column names
odeska <- odeska %>%
  mutate(
    lang_match = case_when(
      Nationality == "Ukrainians" ~ "Ukrainian",
      Nationality == "Russians" ~ "Russian",
      Nationality == "Belarusians" ~ "Belarusian",
      Nationality == "Moldovians" ~ "Moldovian",
      Nationality == "Slovaks" ~ "Slovak",
      Nationality == "Hungarians" ~ "Hungarian",
      Nationality == "Romanians" ~ "Romanian",
      Nationality == "Tatars" ~ "Crimean.Tatar",
      
      TRUE ~ "Other.language"
    )
  )

odeska_cols <- setdiff(
  names(odeska),
  c("City", "Whole.population", "Nationality", "native.language", "ADM2", "lang_match")
)

for(col in odeska_cols) {
  
  odeska[[col]] <- ifelse(
    odeska$lang_match == col,
    odeska$native.language,
    odeska[[col]]
  )
  
}

odeska <- odeska %>%
  select(-native.language, -lang_match)

odeska <- odeska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

odeska <- odeska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

odeska <- odeska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Poltavska ####

poltavska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Poltavska_PopLangNat.csv", 
                   sep = ";", header = T, stringsAsFactors = F)

names(poltavska)[1] <- "City"
names(poltavska)[2] <- "Nationality"

# Convert empty strings to NA
poltavska$City[poltavska$City == ""] <- NA

# Fill City down
poltavska <- poltavska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

poltavska <- poltavska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

poltavska <- poltavska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

poltavska <- poltavska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # KREMENCHUTSKYI RAION
      "Kremenchutskyi" = "Kremenchutskyi",
      "Hlobynskyi" = "Kremenchutskyi",
      "Kobeliatskyi" = "Kremenchutskyi",
      "Kozelshchynskyi" = "Kremenchutskyi",
      "Semenivskyi" = "Kremenchutskyi",
      
      # LUBENSKYI RAION
      "Lubenskyi" = "Lubenskyi",
      "Hrebinkivskyi" = "Lubenskyi",
      "Lokhvytskyi" = "Lubenskyi",
      "Orzhytskyi" = "Lubenskyi",
      "Pyriatynskyi" = "Lubenskyi",
      "Chornukhynskyi" = "Lubenskyi",
      "Khorolskyi" = "Lubenskyi",
      
      # MYRHORODSKYI RAION
      "Myrhorodskyi" = "Myrhorodskyi",
      "Hadiatskyi" = "Myrhorodskyi",
      "Velykobahachanskyi" = "Myrhorodskyi",
      "Shyshatskyi" = "Myrhorodskyi",
      
      # POLTAVSKYI RAION
      "Poltavskyi" = "Poltavskyi",
      "Dykanskyi" = "Poltavskyi",
      "Karlivskyi" = "Poltavskyi",
      "Kobeliatskyi" = "Poltavskyi",
      "Kotelevskyi" = "Poltavskyi",
      "Mashivskyi" = "Poltavskyi",
      "Novosanzharskyi" = "Poltavskyi",
      "Reshetylivskyi" = "Poltavskyi",
      "Chutivskyi" = "Poltavskyi",
      "Zinkivskyi" = "Poltavskyi"
    )
  )

poltavska <- poltavska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

poltavska <- poltavska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

poltavska <- poltavska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

poltavska <- poltavska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Rivnenska ####

rivnenska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Rivnenska_PopLangNat.csv", 
                      sep = ";", header = T, stringsAsFactors = F)

names(rivnenska)[1] <- "City"
names(rivnenska)[2] <- "Nationality"

# Convert empty strings to NA
rivnenska$City[rivnenska$City == ""] <- NA

# Fill City down
rivnenska <- rivnenska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

rivnenska <- rivnenska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

rivnenska <- rivnenska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

rivnenska <- rivnenska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # DUBENSKYI RAION
      "Dubenskyi" = "Dubenskyi",
      "Demydivskyi" = "Dubenskyi",
      "Mlynivskyi" = "Dubenskyi",
      "Radyvylivskyi" = "Dubenskyi",
      
      # RIVNENSKYI RAION
      "Rivnenskyi" = "Rivnenskyi",
      "Bereznivskyi" = "Rivnenskyi",
      "Hoshchanskyi" = "Rivnenskyi",
      "Koretskyi" = "Rivnenskyi",
      "Kostopilskyi" = "Rivnenskyi",
      "Ostrozkyi" = "Rivnenskyi",
      "Zdolbunivskyi" = "Rivnenskyi",
      
      # SARNENSKYI RAION
      "Sarnenskyi" = "Sarnenskyi",
      "Dubrovytskyi" = "Sarnenskyi",
      "Rokytnivskyi" = "Sarnenskyi",
      
      # VARASHSKYI RAION
      "Volodymyretskyi" = "Varashskyi",
      "Zarichnenskyi" = "Varashskyi"
    )
  )

rivnenska <- rivnenska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

rivnenska <- rivnenska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

rivnenska <- rivnenska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

rivnenska <- rivnenska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Sumska ####

sumska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Sumska_PopLangNat.csv", 
                      sep = ";", header = T, stringsAsFactors = F)

names(sumska)[1] <- "City"
names(sumska)[2] <- "Nationality"

# Convert empty strings to NA
sumska$City[sumska$City == ""] <- NA

# Fill City down
sumska <- sumska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

sumska <- sumska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

sumska <- sumska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

sumska <- sumska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # KONOTOPSKYI RAION
      "Konotopskyi" = "Konotopskyi",
      "Burynskyi" = "Konotopskyi",
      "Krolevetskyi" = "Konotopskyi",
      
      # OKHTYRSKYI RAION
      "Okhtyrskyi" = "Okhtyrskyi",
      "Velykopysarivskyi" = "Okhtyrskyi",
      "Trostianetskyi" = "Okhtyrskyi",
      
      # ROMENSKYI RAION
      "Romenskyi" = "Romenskyi",
      "Lypovodolynskyi" = "Romenskyi",
      "Nedryhailivskyi" = "Romenskyi",
      
      # SHOSTKYNSKYI RAION
      "Shostkynskyi" = "Shostkynskyi",
      "Hlukhivskyi" = "Shostkynskyi",
      "Putyvlskyi" = "Shostkynskyi",
      "Seredyno-Budskyi" = "Shostkynskyi",
      "Yampilskyi" = "Shostkynskyi",
      
      # SUMSKYI RAION
      "Sumskyi" = "Sumskyi",
      "Bilopilskyi" = "Sumskyi",
      "Krasnopilskyi" = "Sumskyi",
      "Lebedynskyi" = "Sumskyi"
    )
  )

sumska <- sumska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

sumska <- sumska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

sumska <- sumska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

sumska <- sumska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Ternopilska #### 

ternopilska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Ternopilska_PopLangNat.csv", 
                   sep = ";", header = T, stringsAsFactors = F)

names(ternopilska)[1] <- "City"
names(ternopilska)[2] <- "Nationality"

# Convert empty strings to NA
ternopilska$City[ternopilska$City == ""] <- NA

# Fill City down
ternopilska <- ternopilska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

ternopilska <- ternopilska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

ternopilska <- ternopilska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

ternopilska <- ternopilska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # CHORTKIVSKYI RAION
      "Chortkivskyi" = "Chortkivskyi",
      "Borshchivskyi" = "Chortkivskyi",
      "Buchatskyi" = "Chortkivskyi",
      "Husiatynskyi" = "Chortkivskyi",
      "Monastyryskyi" = "Chortkivskyi",
      "Zalishchytskyi" = "Chortkivskyi",
      
      # KREMENETSKYI RAION
      "Kremenetskyi" = "Kremenetskyi",
      "Lanovetskyi" = "Kremenetskyi",
      "Shumskyi" = "Kremenetskyi",
      
      # TERNOPILSKYI RAION
      "Ternopilskyi" = "Ternopilskyi",
      "Berezhanskyi" = "Ternopilskyi",
      "Kozivskyi" = "Ternopilskyi",
      "Pidhaietskyi" = "Ternopilskyi",
      "Pidvolochyskyi" = "Ternopilskyi",
      "Terebovlianskyi" = "Ternopilskyi",
      "Zbarazkyi" = "Ternopilskyi",
      "Zborivskyi" = "Ternopilskyi"
    )
  )

ternopilska <- ternopilska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

ternopilska <- ternopilska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

ternopilska <- ternopilska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

ternopilska <- ternopilska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Kharkivska ####

kharkivska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Kharkivska_PopLangNat.csv", 
                        sep = ";", header = T, stringsAsFactors = F)

names(kharkivska)[1] <- "City"
names(kharkivska)[2] <- "Nationality"

# Convert empty strings to NA
kharkivska$City[kharkivska$City == ""] <- NA

# Fill City down
kharkivska <- kharkivska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

kharkivska <- kharkivska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

kharkivska <- kharkivska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

kharkivska <- kharkivska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # BOHODUKHIVSKYI RAION
      "Bohodukhivskyi" = "Bohodukhivskyi",
      "Valkivskyi" = "Bohodukhivskyi",
      "Kolomatskyi" = "Bohodukhivskyi",
      "Krasnokutskyi" = "Bohodukhivskyi",
      "Zolochivskyi" = "Bohodukhivskyi",
      
      # CHUHUIVSKYI RAION
      "Chuhuivskyi" = "Chuhuivskyi",
      "Vovchanskyi" = "Chuhuivskyi",
      "Pechenizkyi" = "Chuhuivskyi",
      "Zmiivskyi" = "Chuhuivskyi",
      "Pechenizkyi" = "Chuhuivskyi",
      
      # KHARKIVSKYI RAION
      "Kharkivskyi" = "Kharkivskyi",
      "Derhachivskyi" = "Kharkivskyi",
      "Novovodolazkyi" = "Kharkivskyi",
      
      # IZIUMSKYI RAION
      "Iziumskyi" = "Iziumskyi",
      "Balakliiskyi" = "Iziumskyi",
      "Barvinkivskyi" = "Iziumskyi",
      "Borivskyi" = "Iziumskyi",
      
      # KRASNOHRADSKYI RAION
      "Krasnohradskyi" = "Krasnohradskyi",
      "Kehychivskyi" = "Krasnohradskyi",
      "Sakhnovshchynskyi" = "Krasnohradskyi",
      "Zachepylivskyi" = "Krasnohradskyi",
      
      # KUPIANSKYI RAION
      "Kupianskyi" = "Kupianskyi",
      "Dvorichanskyi" = "Kupianskyi",
      "Shevchenkivskyi" = "Kupianskyi",
      "Velykoburlutskyi" = "Kupianskyi",
      
      # LOZIVSKYI RAION
      "Lozivskyi" = "Lozivskyi",
      "Blyzniukivskyi" = "Lozivskyi",
      "Pervomaiskyi" = "Lozivskyi"
    )
  )

kharkivska <- kharkivska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

kharkivska <- kharkivska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

kharkivska <- kharkivska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

kharkivska <- kharkivska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Khersonska ####

khersonska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Khersonska_PopLangNat.csv", 
                       sep = ";", header = T, stringsAsFactors = F)

names(khersonska)[1] <- "City"
names(khersonska)[2] <- "Nationality"

# Convert empty strings to NA
khersonska$City[khersonska$City == ""] <- NA

# Fill City down
khersonska <- khersonska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

khersonska <- khersonska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

khersonska <- khersonska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

khersonska <- khersonska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # BERYSLAVSKYI RAION
      "Beryslavskyi" = "Beryslavskyi",
      "Velykooleksandrivskyi" = "Beryslavskyi",
      "Vysokopilskyi" = "Beryslavskyi",
      "Novovorontsovskyi" = "Beryslavskyi",
      
      # HENICHESKYI RAION
      "Henicheskyi" = "Henicheskyi",
      "Ivanivskyi" = "Henicheskyi",
      "Nyzhnosirohozkyi" = "Henicheskyi",
      "Novotroitskyi" = "Henicheskyi",
      
      # KAKHOVSKYI RAION
      "Kakhovskyi" = "Kakhovskyi",
      "Hornostaivskyi" = "Kakhovskyi",
      "Velykolepetyskyi" = "Kakhovskyi",
      "Verkhnorohachytskyi" = "Kakhovskyi",
      
      # KHERSONSKYI RAION
      "Bilozerskyi" = "Khersonskyi",
      "Kalanchatskyi" = "Khersonskyi",
      "Oleshkivskyi" = "Khersonskyi",
      "Tsiurupynskyi" = "Khersonskyi",
      
      # SKADOVSKYI RAION
      "Skadovskyi" = "Skadovskyi",
      "Holoprystanskyi" = "Skadovskyi",
      "Chaplynskyi" = "Skadovskyi"
    )
  )

khersonska <- khersonska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

khersonska <- khersonska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

khersonska <- khersonska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

khersonska <- khersonska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Khmelnytska ####

khmelnytska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Khmelnytska_PopLangNat.csv", 
                       sep = ";", header = T, stringsAsFactors = F)

names(khmelnytska)[1] <- "City"
names(khmelnytska)[2] <- "Nationality"

# Convert empty strings to NA
khmelnytska$City[khmelnytska$City == ""] <- NA

# Fill City down
khmelnytska <- khmelnytska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

khmelnytska <- khmelnytska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

khmelnytska <- khmelnytska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

khmelnytska <- khmelnytska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # KHMELNYTSKYI RAION
      "Khmelnytskyi" = "Khmelnytskyi",
      "Vinkovetskyi" = "Khmelnytskyi",
      "Volochyskyi" = "Khmelnytskyi",
      "Derazhnianskyi" = "Khmelnytskyi",
      "Letychivskyi" = "Khmelnytskyi",
      "Starosyniavskyi" = "Khmelnytskyi",
      "Teofipolskyi" = "Khmelnytskyi",
      "Yarmolynetskyi" = "Khmelnytskyi",
      "Krasylivskyi" = "Khmelnytskyi",
      
      # KAMIANETS-PODILSKYI RAION
      "Kamianets-Podilskyi" = "Kamianets-Podilskyi",
      "Dunaievetskyi" = "Kamianets-Podilskyi",
      "Novoushytskyi" = "Kamianets-Podilskyi",
      "Chemerovetskyi" = "Kamianets-Podilskyi",
      "Horodotskyi" = "Kamianets-Podilskyi",
      
      # SHEPETIVSKYI RAION
      "Shepetivskyi" = "Shepetivskyi",
      "Bilohirskyi" = "Shepetivskyi",
      "Iziaslavskyi" = "Shepetivskyi",
      "Polonskyi" = "Shepetivskyi",
      "Slavutskyi" = "Shepetivskyi",
      "Starokostiantynivskyi" = "Shepetivskyi"
    )
  )

khmelnytska <- khmelnytska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

khmelnytska <- khmelnytska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

khmelnytska <- khmelnytska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

khmelnytska <- khmelnytska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Cherkaska ####

cherkaska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Cherkaska_PopLangNat.csv", 
                        sep = ";", header = T, stringsAsFactors = F)

names(cherkaska)[1] <- "City"
names(cherkaska)[2] <- "Nationality"

# Convert empty strings to NA
cherkaska$City[cherkaska$City == ""] <- NA

# Fill City down
cherkaska <- cherkaska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

cherkaska <- cherkaska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

cherkaska <- cherkaska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

cherkaska <- cherkaska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # ZVENYHORODSKYI RAION
      "Zvenyhorodskyi" = "Zvenyhorodskyi",
      "Horodyshchenskyi" = "Zvenyhorodskyi",
      "Katerynopilskyi" = "Zvenyhorodskyi",
      "Lysianskyi" = "Zvenyhorodskyi",
      "Shpolianskyi" = "Zvenyhorodskyi",
      "Talnivskyi" = "Zvenyhorodskyi",
      
      # ZOLOTONISKYI RAION
      "Zolotoniskyi" = "Zolotoniskyi",
      "Drabivskyi" = "Zolotoniskyi",
      "Chornobaivskyi" = "Zolotoniskyi",
      
      # UMANSKYI RAION
      "Umanskyi" = "Umanskyi",
      "Zhashkivskyi" = "Umanskyi",
      "Mankivskyi" = "Umanskyi",
      "Monastyryshchenskyi" = "Umanskyi",
      "Khrystynivskyi" = "Umanskyi",
      
      # CHERKASKYI RAION
      "Cherkaskyi" = "Cherkaskyi",
      "Kamianskyi" = "Cherkaskyi",
      "Kanivskyi" = "Cherkaskyi",
      "Smilianskyi" = "Cherkaskyi",
      "Chyhyrynskyi" = "Cherkaskyi",
      "Korsun-Shevchenkivskyi" = "Cherkaskyi"
    )
  )

cherkaska <- cherkaska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

cherkaska <- cherkaska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

cherkaska <- cherkaska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

cherkaska <- cherkaska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Chernivetska ####

chernivetska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Chernivetska_PopLangNat.csv", 
                      sep = ";", header = T, stringsAsFactors = F)

names(chernivetska)[1] <- "City"
names(chernivetska)[2] <- "Nationality"

# Convert empty strings to NA
chernivetska$City[chernivetska$City == ""] <- NA

# Fill City down
chernivetska <- chernivetska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

chernivetska <- chernivetska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

chernivetska <- chernivetska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

chernivetska <- chernivetska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # DNISTROVSKYI RAION
      "Khotynskyi" = "Dnistrovskyi",
      "Kelmenetskyi" = "Dnistrovskyi",
      "Sokyrianskyi" = "Dnistrovskyi",
      
      # CHERNIVETSKYI RAION
      "Chernivetskyi" = "Chernivetskyi",
      "Hertsaivskyi" = "Chernivetskyi",
      "Hlybotskyi" = "Chernivetskyi",
      "Kitsmanskyi" = "Chernivetskyi",
      "Novoselytskyi" = "Chernivetskyi",
      "Storozhynetskyi" = "Chernivetskyi",
      "Zastavnivskyi" = "Chernivetskyi",
      
      # VYZHNYTSKYI RAION
      "Vyzhnytskyi" = "Vyzhnytskyi",
      "Putylskyi" = "Vyzhnytskyi"
    )
  )

chernivetska <- chernivetska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

chernivetska <- chernivetska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

chernivetska <- chernivetska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

chernivetska <- chernivetska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Chernihivska ####

chernihivska <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Chernihivska_PopLangNat.csv", 
                         sep = ";", header = T, stringsAsFactors = F)

names(chernihivska)[1] <- "City"
names(chernihivska)[2] <- "Nationality"

# Convert empty strings to NA
chernihivska$City[chernihivska$City == ""] <- NA

# Fill City down
chernihivska <- chernihivska %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

chernihivska <- chernihivska %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

chernihivska <- chernihivska %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

chernihivska <- chernihivska %>%
  mutate(
    ADM2 = recode(
      
      ADM2,
      
      # CHERNIHIVSKYI RAION
      "Chernihivskyi" = "Chernihivskyi",
      "Horodnianskyi" = "Chernihivskyi",
      "Kozeletskyi" = "Chernihivskyi",
      "Kulykivskyi" = "Chernihivskyi",
      "Ripkynskyi" = "Chernihivskyi",
      
      # KORIUKIVSKYI RAION
      "Koriukivskyi" = "Koriukivskyi",
      "Menskyi" = "Koriukivskyi",
      "Semenivskyi" = "Koriukivskyi",
      "Snovskyi" = "Koriukivskyi", # formerly Shchorskyi
      "Shchorskyi" = "Koriukivskyi",
      "Sosnytskyi" = "Koriukivskyi",
      
      # NIZHYNSKYI RAION
      "Nizhynskyi" = "Nizhynskyi",
      "Bakhmatskyi" = "Nizhynskyi",
      "Bobrovytskyi" = "Nizhynskyi",
      "Bornianskyi" = "Nizhynskyi",
      "Borznianskyi" = "Nizhynskyi",
      "Nosivskyi" = "Nizhynskyi",
      
      # NOVHOROD-SIVERSKYI RAION
      "Novhorod-Siverskyi" = "Novhorod-Siverskyi",
      "Koropskyi" = "Novhorod-Siverskyi",
      "Sribnianskyi" = "Novhorod-Siverskyi",
      
      # PRYLUTSKYI RAION
      "Prylutskyi" = "Prylutskyi",
      "Ichnianskyi" = "Prylutskyi",
      "Talalaivskyi" = "Prylutskyi",
      "Varvynskyi" = "Prylutskyi"
    )
  )

chernihivska <- chernihivska %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

chernihivska <- chernihivska %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

chernihivska <- chernihivska %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

chernihivska <- chernihivska %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Kyiv ####

kyiv <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Language/Kyiv_PopLangNat.csv", 
                         sep = ";", header = T, stringsAsFactors = F)

names(kyiv)[1] <- "City"
names(kyiv)[2] <- "Nationality"

# Convert empty strings to NA
kyiv$City[kyiv$City == ""] <- NA

# Fill City down
kyiv <- kyiv %>%
  mutate(
    City = trimws(City),
    City = na_if(City, "")
  ) %>%
  fill(City, .direction = "down")

kyiv <- kyiv %>%
  filter(!is.na(Nationality) & trimws(Nationality) != "")

kyiv <- kyiv %>%
  filter(
    !grepl("^m\\.", City),
    !grepl("\\(miskrada\\)", City)
  ) %>%
  mutate(
    ADM2 = City %>%
      str_remove("\\s+RAION$") %>%
      str_squish() %>%
      str_to_lower() %>%
      str_to_title()
  )

kyiv <- kyiv %>%
  mutate(
    ADM2 = str_replace(ADM2, "sia$", "skyi"),
    ADM2 = str_replace(ADM2, "n$", "nskyi"),
    ADM2 = str_replace(ADM2, "^Khmilnyk$", "Khmilnytskyi"),
    ADM2 = str_replace(ADM2, "^Zhmerynka$", "Zhmerynskyi")
  )

kyiv <- kyiv %>%
  filter(Nationality != "Whole population") %>%
  mutate(
    Nationality = case_when(
      Nationality == "Ukrainians" ~ "Ukrainians",
      Nationality == "Russians" ~ "Russians",
      TRUE ~ "OtherNat"
    )
  )

kyiv <- kyiv %>%
  mutate(
    Whole.population.nat = case_when(
      Whole.population %in% c("-", "...", "x", "") ~ NA_character_,
      TRUE ~ Whole.population
    ),
    Whole.population.nat = as.numeric(Whole.population.nat)
  )

kyiv <- kyiv %>%
  group_by(ADM2, Nationality) %>%
  summarise(
    Whole.population.nat = sum(Whole.population.nat, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ADM2) %>%
  mutate(
    share.population.nat = round(
      (Whole.population.nat / sum(Whole.population.nat, na.rm = TRUE))*100,
      2)
  ) %>%
  ungroup()

#### Merge all oblasts into poplangnat ####

oblast_names <- c(
  "Vinnytska",
  "Volynska",
  "Dnipropetrovska",
  "Donetska",
  "Zhytomyrska",
  "Zakarpatska",
  "Zaporizka",
  "IvanoFrankivska",
  "Kyivska",
  "Kirovohradska",
  "Luhanska",
  "Lvivska",
  "Mykolaivska",
  "Odeska",
  "Poltavska",
  "Rivnenska",
  "Sumska",
  "Ternopilska",
  "Kharkivska",
  "Khersonska",
  "Khmelnytska",
  "Cherkaska",
  "Chernivetska",
  "Chernihivska",
  "Kyiv"
)

poplangnat <- map_dfr(
  tolower(oblast_names),
  ~ get(.x) %>%
    mutate(
      ADM1 = str_to_title(.x)
    )
) %>%
  relocate(ADM1, .before = ADM2)

poplangnat <- poplangnat %>%
  pivot_wider(
    id_cols = c(ADM1, ADM2),
    names_from = Nationality,
    values_from = c(
      Whole.population.nat,
      share.population.nat
    ),
    names_glue = "{.value}_{Nationality}"
  )

poplangnat <- poplangnat %>%
  rename(
    pop_ukr = Whole.population.nat_Ukrainians,
    pop_rus = Whole.population.nat_Russians,
    pop_other = Whole.population.nat_OtherNat,
    
    UkrainiansPct = share.population.nat_Ukrainians,
    RussiansPct = share.population.nat_Russians,
    OtherNationalitiesPct = share.population.nat_OtherNat
  )

poplangnat <- subset(poplangnat, select = -c(pop_other, pop_rus, pop_ukr))

# write.csv(poplangnat, "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/poplangnat.csv",
#           row.names = F)

# ========================
# Human Capital Variables 
# ========================

#### Education ####

education <- read.csv(
  "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Census/Education/Education_oblast.csv",
  sep = ";",
  header = FALSE,
  skip = 2,
  stringsAsFactors = FALSE
)

names(education) <- c(
  "ADM1",
  "edu_high_urb",
  "edu_secondary_urb",
  "edu_high_rur",
  "edu_secondary_rur"
)

education <- education %>%
  filter(
    ADM1 != "Sevastopol (miskrada)"
  ) %>%
  mutate(
    ADM1 = str_remove(ADM1, "\\s+oblast$")
  )

# convert education variables to numeric
education <- education %>%
  mutate(
    across(
      -ADM1,
      ~ as.numeric(replace(as.character(.x), .x == "-", NA))
    )
  )

education$edu_high_urbPct <- education$edu_high_urb/1000
education$edu_secondary_urbPct <- education$edu_secondary_urb/1000
education$edu_high_rurPct <- education$edu_high_rur/1000
education$edu_secondary_rurPct <- education$edu_secondary_rur/1000

education <- subset(education, select = -c(edu_high_rur, edu_high_urb, edu_secondary_urb, edu_secondary_rur))

# write.csv(education, "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/education.csv",
#           row.names = F)

# ==================
# Gravity Variables
# ==================

gravity19 <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Gravity/release_2.0_2015_2019.csv", 
                    sep = ";", header = T, stringsAsFactors = F)
gravity14 <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Gravity/release_2.0_2010_2014.csv", 
                      sep = ";", header = T, stringsAsFactors = F)
gravity09 <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Gravity/release_2.0_2005_2009.csv", 
                      sep = ";", header = T, stringsAsFactors = F)
gravity04 <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Gravity/release_2.0_2000_2004.csv", 
                      sep = ";", header = T, stringsAsFactors = F)

gravity <- bind_rows(gravity19, gravity14, gravity09, gravity04)

gravity <- subset(gravity, select = c(year, country_o, iso3_o, dynamic_code_o, country_d, iso3_d,
                                      dynamic_code_d, distance, pop_o, pop_d, gdp_pwt_cur_o,
                                      gdp_pwt_cur_d,gdp_pwt_const_o,gdp_pwt_const_d))

# gravity <- subset(gravity, select = -c(iso3_o, iso3_d, landlocked_o, landlocked_d, island_o, 
#                                        island_d, region_o, region_d, gdp_pwt_const_o, 
#                                        gdp_pwt_const_d, gdp_pwt_cur_d, gdp_pwt_cur_o,
#                                        gdp_wdi_cap_const_d, gdp_wdi_cap_const_o, gdp_wdi_cur_d,
#                                        gdp_wdi_cap_cur_d, gdp_wdi_cap_cur_o, gdp_wdi_cur_o,
#                                        gdp_wdi_const_d, gdp_wdi_const_o, colony_of_destination_ever,
#                                        colony_of_origin_ever, colony_ever, common_colonizer,
#                                        common_legal_origin, contiguity)
                  )

# write.csv(gravity, "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/gravity.csv",
#          row.names = F)

#=============================
#### Front line distance ####
#=============================

frontline <- st_read("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Figures/frontline.gpkg")

# reload adm2 and 3 in case they have lost their sf ability

# Ensure same CRS
#adm2 <- st_transform(adm2, st_crs(frontline))
adm3 <- st_transform(adm3, st_crs(frontline))

# ADM2 distances
# adm2_dist <- adm2 %>%
#   st_centroid() %>%
#   mutate(
#     dist_adm2_km =
#       as.numeric(st_distance(geometry, frontline)) / 1000
#   ) %>%
#   st_drop_geometry() %>%
#   select(ADM2_EN, dist_adm2_km)

# st_write(adm2_dist, "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/adm2_dist.csv",
#          delete_dsn = T)

# ADM3 distances
adm3_dist <- adm3 %>%
  st_centroid() %>%
  mutate(
    dist_adm3_km =
      as.numeric(st_distance(geometry, frontline)) / 1000
  ) %>%
  st_drop_geometry() %>%
  select(ADM3_EN, dist_adm3_km)

# st_write(adm3_dist, "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/adm3_dist.csv",
#         delete_dsn = T)

#============================
#### VIINA conflict data ####
#============================

# Load viina data
viina26 <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/VIINA/Data/event_info_latest_2026.csv")
viina25 <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/VIINA/Data/event_info_latest_2025.csv")
viina24 <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/VIINA/Data/event_info_latest_2024.csv")
viina23 <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/VIINA/Data/event_info_latest_2023.csv")
viina22 <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/VIINA/Data/event_info_latest_2022.csv")

# Convert to sf object (replace "lon" and "lat" with your actual column names)
viina26 <- st_as_sf(viina26, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
viina25 <- st_as_sf(viina25, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
viina24 <- st_as_sf(viina24, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
viina23 <- st_as_sf(viina23, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
viina22 <- st_as_sf(viina22, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)

viina22$Year <- 2022
viina23$Year <- 2023
viina24$Year <- 2024
viina25$Year <- 2025
viina26$Year <- 2026

viina <- bind_rows(
  viina22,
  viina23,
  viina24,
  viina25,
  viina26
)

viina <- viina %>%
  mutate(
    date = as.character(date),
    Year = as.integer(substr(date, 1, 4)),
    Month = as.integer(substr(date, 5, 6)),
    YearMonth = paste0(
      Year,
      "-",
      sprintf("%02d", Month)
    )
  )

# pull correct administrative names from adm3 (viina uses old names)

# ensure same CRS
adm3 <- st_transform(adm3, st_crs(viina))

# derive current administrative units from coordinates
viina <- st_join(
  viina,
  adm3 %>%
    select(ADM1_EN, ADM2_EN, ADM3_EN),
  join = st_within,
  left = TRUE
)

viina <- viina %>%
  select(
    -ADM1_NAME,
    -ADM1_CODE,
    -ADM2_NAME,
    -ADM2_CODE
  )

# remove the unmatched names, e.g. Crimea, Chernobyl and Sevastopol)

viina <- viina %>%
  filter(!is.na(ADM3_EN))

# Assigning each event to an ADM3/community level

viina_monthly <- viina %>%
  filter(!is.na(ADM3_EN)) %>%
  st_drop_geometry() %>%
  group_by(
    YearMonth,
    ADM1_EN,
    ADM2_EN,
    ADM3_EN
  ) %>%
  summarise(
    war_events = n(),
    .groups = "drop"
  )

viina_monthly <- viina_monthly %>%
  filter(YearMonth >= "2023-09")

# write.csv(sf::st_drop_geometry(viina_monthly), "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/viina_monthly.csv",
#          row.names = F)

# merge all years of VIINA together
viina <- rbind(viina22, viina23, viina24, viina25, viina26)
viina <- st_as_sf(viina, coords = c("longitude", "latitude"), crs = 4326)

intersects <- st_intersects(viina, adm1)

# exclude all events that are outside the ADM1 limits. There were some events 
# outside Ukraine. 

viina <- viina[lengths(st_intersects(viina, adm1)) > 0, ]

ua_oblasts <- gadm(country = "UKR", level = 1, path = tempdir())
ua_oblasts <- st_as_sf(ua_oblasts)

ua_oblasts <- ua_oblasts %>%
  mutate(NAME_1 = case_when(
    NAME_1 == "Kiev" ~ "Kyiv",
    NAME_1 == "Kiev City" ~ "Kyivska",
    TRUE ~ NAME_1
  ))

ua_oblasts <- ua_oblasts %>%
  filter(GID_1 != "?")

centroids <- st_centroid(ua_oblasts)

# ggplot() +
#   geom_sf(data = dreamadm1, fill = "antiquewhite", color = "black") +
#   geom_sf(data = viina, color = "purple", size = 2) +
#   theme_minimal() +
#   labs(title = "Conflict Data (VIINA) in Ukraine as of June, 2026")

# ggplot() +
#   geom_sf(data = ua_oblasts, fill = "grey95", color = "black") +
#   geom_sf(data = viina, color = "purple", size = 1.5) +
#   geom_sf_text(data = ua_oblasts, aes(label = NAME_1), size = 3) +
#   theme_minimal()

# ggplot() +
#   geom_sf(data = ua_oblasts, fill = "antiquewhite", color = "black") +
#   geom_sf(data = viina, aes(color = "Conflict events"), size = 2) +
#   geom_sf(
#     data = dream, 
#     aes(color = "Reconstruction project ideas"), 
#     size = 2
#     ) +
#   geom_text_repel(data = centroids,
#     aes(
#       x = st_coordinates(centroids)[,1],
#       y = st_coordinates(centroids)[,2],
#       label = NAME_1
#     ),
#     size = 5.5,
#     max.overlaps = Inf
#   ) +
#   scale_color_manual(
#     name = "",
#     values = c("Conflict events" = "aquamarine3")
#   ) +
#   theme_minimal() +
#   labs(
#     title = "Conflict Data (VIINA) in Ukraine in 2026 (until June)",
#     x = "Longitude",
#     y = "Latitude"
#   )

# as Geoserver is down, use viina for coords

coords <- st_coordinates(viina)
viina <- cbind(viina, coords)

viina_labels <- viina %>%
  group_by(ADM1_NAME) %>%
  slice(1)

map_ua <- ggplot() +
     #geom_sf(data = ua_oblasts, fill = "antiquewhite", color = "black") +
     geom_sf(data = dream_adm3, fill = "grey", color = "black", linewidth = 0.3) +
     geom_sf(data = viina, aes(color = "Conflict events"), size = 2) +
     geom_sf(
       data = dream,
       aes(color = "Reconstruction project ideas"),
       size = 2
       ) +
     geom_text_repel(
       data = viina_labels,
       aes(x = X,
           y = Y,
           label = ADM1_NAME),
       size = 5,
       max.overlaps = Inf
       ) +
     scale_color_manual(
        name = "",
        values = c("Conflict events #" = "red",
                   "Reconstruction project ideas" = "green")
       ) +
     theme_minimal() +
     labs(
         title = "Conflict Data (VIINA) in Ukraine in 2026 (until June)",
         x = "Longitude",
         y = "Latitude"
       ) +
        theme(text = element_text(family = "sans"),
              legend.text = element_text(size = 12),
              legend.position = "bottom")
# 
# ggsave(
#   filename = "map_ua.png",
#   plot = map_ua,
#   dpi = 300,
#   width = 8,
#   height = 6
# )

# Create shaded plot depending on count of conflict events

viina <- viina %>%
  mutate(ADM1_NAME = recode(ADM1_NAME,
                            "Kiev" = "Kyivska",
                            "Kiev City" = "Kyiv",
                            "Dnipropetrovs'k" = "Dnipropetrovska",
                            "Vinnytsya" = "Vinnytska",
                            "Volyn" = "Volynska",
                            "Donets'k" = "Donetska",
                            "Zhytomyr" = "Zhytomyrska",
                            "Transcarpathia" = "Zakarpatska",
                            "Zaporizhzhya" = "Zaporizka",
                            "Ivano-Frankivs'k" = "Ivano-Frankivska",
                            "Kirovohrad" = "Kirovohradska",
                            "Luhans'k" = "Luhanska",
                            "L'viv" = "Lvivska",
                            "Mykolayiv" = "Mykolaivska",
                            "Odessa" = "Odeska",
                            "Poltava" = "Poltavska",
                            "Rivne" = "Rivnenska",
                            "Sumy" = "Sumska",
                            "Ternopil'" = "Ternopilska",
                            "Kharkiv" = "Kharkivska",
                            "Kherson" = "Khersonska",
                            "Khmel'nyts'kyy" = "Khmelnytska",
                            "Cherkasy" = "Cherkaska",
                            "Chernivtsi" = "Chernivetska",
                            "Chernihiv" = "Chernihivska",
                            "Crimea"  = "Autonomous Republic of Crimea",
                            "Sevastopol'" = "Sevastopol",
  ))

# viina_counts_adm1 <- viina %>%
#   st_drop_geometry() %>%
#   group_by(ADM1_NAME) %>%
#   summarise(events = n(), .groups = "drop")
# 
# write.csv(viina_counts_adm1, "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/viina_count_adm1.csv",
#           row.names = F)

viina <- viina %>%
  mutate(
    ADM2_NAME = trimws(ADM2_NAME),
    ADM2_NAME = na_if(ADM2_NAME, "")
  )

viina <- viina %>%
  mutate(
    ADM2_NAME = stringi::stri_trans_general(ADM2_NAME, "Latin-ASCII"),
    ADM2_NAME = gsub("[^A-Za-z -]", "", ADM2_NAME)
  )

viina_count_adm2 <- viina %>%
  st_drop_geometry() %>%
  group_by(ADM2_NAME) %>%
  summarise(events = n(), .groups = "drop")


viina_count_adm3 <- viina %>%
  st_drop_geometry() %>%
  group_by(ADM3_NAME) %>%
  summarise(events = n(), .groups = "drop")

# write.csv(viina_count_adm2, "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/viina_count_adm2.csv",
#           row.names = F)

adm1_plot <- adm1 %>%
  left_join(viina_counts_adm2, by = c("ADM1_EN" = "ADM1_NAME"))

adm1_plot$events[is.na(adm1_plot$events)] <- 0

# map_shade <- ggplot() +
#   geom_sf(
#     data = dreamadm1_plot,
#     aes(fill = events),
#     color = "black",
#     linewidth = 0.2
#   ) +
#   geom_sf(
#     data = dream,
#     aes(color = "Reconstruction project ideas"),
#     size = 1.5,
#     alpha = 0.7
#   ) +
#   geom_text_repel(
#     data = viina_labels,
#     aes(x = X, y = Y, label = ADM1_NAME),
#     size = 10,
#     family = "cm",
#     max.overlaps = Inf
#   ) +
#   scale_fill_gradient(
#     low = "bisque",
#     high = "firebrick",
#     name = "Conflict events #",
#     breaks = seq(
#       0,
#       max(dreamadm1_plot$events, na.rm = TRUE),
#       by = 25000
#     )
#   ) +
#   scale_color_manual(
#     name = "",
#     values = c("Reconstruction project ideas" = "limegreen")
#   ) +
#   theme_minimal(base_family = "cm") +
#   labs(
#     title = "Conflict and Project Ideas Ukraine, 2022–2026",
#     x = "Longitude",
#     y = "Latitude"
#   ) +
#   theme(
#     plot.title = element_text(size = 30, face = "bold"),
#     text = element_text(family = "cm"),
#     legend.text = element_text(size = 24),
#     legend.title = element_text(size = 25, face = "bold"),
#     legend.position = "right"
#   )
# 
# 
# ggsave(
#   filename = "map_shade.png",
#   plot = map_shade,
#   dpi = 300,
#   width = 8,
#   height = 6
# )


#========================
# External Trade of Goods
#========================

extrade <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/Ukrstat/ExtTradeGoodsUA.csv", 
                     sep = ",", header = T, stringsAsFactors = F)

extrade <- extrade %>%
  filter(Region != "Ukraine",
         Section.category != "Business entities by the number of employees")

extrade <- subset(extrade, select = -c(Size.by.number.of.people,Type.of.measure,Unit.of.measure,Scaling,
                                       Section.category,Groups.of.goods, Goods, Counterparty.country, Type.of.economic.activity,
                                       Frequency,Decimals.displayed,Observation.flag,Dataset.notes,Timeseries.notes,
                                       Observation.notes))

extrade <- extrade %>%
  rename(USDTsd = Observation.value,
         Year = Time.period,
         ADM1_EN = Region,
         Trade.type = Indicator)

extrade <- extrade %>%
  pivot_wider(
    names_from = Trade.type,
    values_from = USDTsd
  ) %>%
  rename(
    Exports.goods = `Exports of goods`,
    Imports.goods = `Imports of goods`
  )

# write.csv(extrade, "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/extrade.csv",
#           row.names = F)


#=================================================
# No. enterprises with custom brokerage activities
#=================================================

customs <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/DataGovUA/customsbrokers.csv", 
                    sep = ",", header = T, stringsAsFactors = F)

#================================================
# No. enterprises who operate storage warehouses
#================================================

warehouse <- read.csv("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/DataGovUA/customswarehouses.csv", 
                    sep = ",", header = T, stringsAsFactors = F)

brokers <- read_excel("C:/Users/wiedmann4/Dropbox/UkraineInvestment/Data/DataGovUA/customsbrokers.xlsx")

# translating Ukrainian headers

brokers <- brokers %>%
  rename(
    `EDRPOU DRFO` = `ЄДРПОУ\r\nДРФО`,
    Name = Найменування,
    Address = Адреса, 
    PermitNumber = `Номер\r\nдозволу`,
    Validfrom = `Дозвіл\r\nдіє з`,
    Validto = `Дозвіл\r\nдіяв по`,
    Stopped = `Зупинено з-по`,
    AddInfo = `Додаткова інформація`
  )

brokers <- subset(brokers, select = c(`EDRPOU DRFO`,Address,Validfrom,Stopped))

# remove Ukraine as first part in address

brokers <- brokers %>%
  mutate(
    Address_clean = Address %>%
      str_squish() %>%
      str_remove(
        regex("^(Україна|Ukraine)\\s*,?\\s*", ignore_case = TRUE)
      ) %>%
      str_trim()
  )

brokers <- brokers %>%
  mutate(
    parts = str_split(Address_clean, ",")
  )

brokers <- brokers %>%
  rowwise() %>%
  mutate(
    
    ADM1_UA = {
      x <- str_trim(unlist(parts))
      
      hit <- x[
        str_detect(
          x,
          regex("ОБЛ\\.|ОБЛАСТЬ",
                ignore_case = TRUE)
        )
      ]
      
      if(length(hit) > 0) hit[1] else NA_character_
    },
    
    ADM2_UA = {
      x <- str_trim(unlist(parts))
      
      hit <- x[
        str_detect(
          x,
          regex("Р-Н|РАЙОН",
                ignore_case = TRUE)
        )
      ]
      
      if(length(hit) > 0) hit[1] else NA_character_
    },
    
    ADM3_UA = {
      x <- str_trim(unlist(parts))
      
      hit <- x[
        str_detect(
          x,
          regex(
            "^М\\.|^МІСТО|^С\\.|^СЕЛО|^СМТ",
            ignore_case = TRUE
          )
        )
      ]
      
      if(length(hit) > 0) hit[1] else NA_character_
    }
    
  ) %>%
  ungroup()



# Start translations

deepl_key <- "d9c5dc7c-0cb4-40f3-b736-f368606947ef:fx"

translate_deepl <- function(text) {
  
  tryCatch({
    
    if (is.na(text) || text == "")
      return(NA_character_)
    
    res <- POST(
      "https://api-free.deepl.com/v2/translate",
      add_headers(
        Authorization = paste("DeepL-Auth-Key", deepl_key)
      ),
      body = list(
        text = text,
        source_lang = "UK",
        target_lang = "EN"
      ),
      encode = "form"
    )
    
    out <- content(res, as = "parsed")
    
    if (is.null(out$translations))
      return(NA_character_)
    
    out$translations[[1]]$text
    
  }, error = function(e) {
    
    message("Error translating: ", text)
    
    NA_character_
    
  })
}

# translate brokers' address

address_lookup <- brokers %>%
  distinct(Address) %>%
  mutate(
    Address_EN = sapply(Address, translate_deepl)
  )

brokers <- brokers %>%
  left_join(address_lookup, by = "Address")

# Extract administrative levels of brokers

brokers <- brokers %>%
  separate(
    Address_EN,
    into = c(
      "Country",
      "PostalCode",
      "ADM1",
      "ADM2",
      "Street",
      "Office"
    ),
    sep = ",",
    fill = "right",
    extra = "merge",
    remove = FALSE
  ) %>%
  mutate(
    across(
      c(Country, PostalCode, ADM1, ADM2, Street, Office),
      ~ str_squish(.x)
    ),
    
    # Remove "Oblast" or "Region"
    ADM1 = ADM1 %>%
      str_remove(regex("\\s*Oblast\\s*$", ignore_case = TRUE)) %>%
      str_remove(regex("\\s*Region\\s*$", ignore_case = TRUE)) %>%
      str_squish()
  )

# clean the oblast names

brokers <- brokers %>%
  mutate(
    ADM1 = recode(
      ADM1,
      "Vinnytsia" = "Vinnytska",
      "Volyn" = "Volynska",
      "Dnipropetrovsk" = "Dnipropetrovska",
      "Donetsk" = "Donetska",
      "Zhytomyr" = "Zhytomyrska",
      "Zakarpattia" = "Zakarpatska",
      "Zaporizhzhia" = "Zaporizka",
      "Ivano-Frankivsk" = "Ivanofrankivska",
      "Kyiv" = "Kyivska",
      "Kirovohrad" = "Kirovohradska",
      "Luhansk" = "Luhanska",
      "Lviv" = "Lvivska",
      "Mykolaiv" = "Mykolaivska",
      "Odesa" = "Odeska",
      "Poltava" = "Poltavska",
      "Rivne" = "Rivnenska",
      "Sumy" = "Sumska",
      "Ternopil" = "Ternopilska",
      "Kharkiv" = "Kharkivska",
      "Kherson" = "Khersonska",
      "Khmelnytskyi" = "Khmelnytska",
      "Cherkasy" = "Cherkaska",
      "Chernivtsi" = "Chernivetska",
      "Chernihiv" = "Chernihivska",
      .default = ADM1
    )
  )

adm1_lookup <- warehouse %>%
  distinct(facilityAddressAdminUnitL1) %>%
  mutate(
    facilityAddressAdminUnitL1_en =
      sapply(facilityAddressAdminUnitL1, translate_deepl)
  )

adm2_lookup <- warehouse %>%
  distinct(facilityAddressAdminUnitL2) %>%
  mutate(
    facilityAddressAdminUnitL2_en =
      sapply(facilityAddressAdminUnitL2, translate_deepl)
  )

enterprise_lookup <- warehouse %>%
  distinct(enterpriseName) %>%
  mutate(
    enterpriseName_en =
      sapply(enterpriseName, translate_deepl)
  )

warehouse <- warehouse %>%
  left_join(adm1_lookup,
            by = "facilityAddressAdminUnitL1") %>%
  left_join(adm2_lookup,
            by = "facilityAddressAdminUnitL2")

warehouse <- warehouse %>%
  mutate(
    ADM1_EN = recode(
      facilityAddressAdminUnitL2_en,
      
      "Vinnytsia Oblast"       = "Vinnytska",
      "Volyn Oblast"           = "Volynska",
      "Dnipropetrovsk Oblast"  = "Dnipropetrovska",
      "Donetsk Oblast"         = "Donetska",
      "Zhytomyr Oblast"        = "Zhytomyrska",
      "Transcarpathian Oblast" = "Zakarpatska",
      "Zaporizhzhia Oblast"    = "Zaporizka",
      "Ivano-Frankivsk Oblast" = "Ivanofrankivska",
      "Kyiv Oblast"            = "Kyivska",
      "the city of Kyiv"       = "Kyiv",
      "Kirovohrad Oblast"      = "Kirovohradska",
      "Luhansk Oblast"         = "Luhanska",
      "Lviv Oblast"            = "Lvivska",
      "Mykolaiv Oblast"        = "Mykolaivska",
      "Odesa Oblast"           = "Odeska",
      "Poltava Oblast"         = "Poltavska",
      "Rivne Oblast"           = "Rivnenska",
      "Sumy Oblast"            = "Sumska",
      "Ternopil Oblast"        = "Ternopilska",
      "Kharkiv Oblast"         = "Kharkivska",
      "Kherson Oblast"         = "Khersonska",
      "Khmelnytskyi Oblast"    = "Khmelnytska",
      "Cherkasy Oblast"        = "Cherkaska",
      "Chernivtsi Oblast"      = "Chernivetska",
      "Chernihiv Oblast"       = "Chernihivska",
      
      .default = facilityAddressAdminUnitL2_en
    )
  )

warehouse <- subset(warehouse, select= c(enterpriseName,enterpriseId,authorizationNumber,
                                         facilityAreaVolume,ADM1_EN))


write.csv(warehouse, "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/warehouse.csv",
                     row.names = F)

#==================
#### NTL data ####
#==================

bearer <- get_nasa_token(username = "theresawiedmann", password = "")

bearer <- "eyJ0eXAiOiJKV1QiLCJvcmlnaW4iOiJFYXJ0aGRhdGEgTG9naW4iLCJzaWciOiJlZGxqd3RwdWJrZXlfb3BzIiwiYWxnIjoiUlMyNTYifQ.eyJ0eXBlIjoiVXNlciIsInVpZCI6InRoZXJlc2F3aWVkbWFubiIsImV4cCI6MTc4ODI0OTcwMSwiaWF0IjoxNzgzMDY1NzAxLCJpc3MiOiJodHRwczovL3Vycy5lYXJ0aGRhdGEubmFzYS5nb3YiLCJpZGVudGl0eV9wcm92aWRlciI6ImVkbF9vcHMiLCJhY3IiOiJlZGwiLCJhc3N1cmFuY2VfbGV2ZWwiOjN9.tuQsq3tKKllByZ6yAo6BBhYycyZV61MLHmRJ5bUPKPR5FjBRo11UERDujThHfG6yYo0m7ysNm_bf3OVNpJXhHMB6cnK88JZcvxSzpVFIJqCOzW_wyrs4ggmas6aJ7dIMORUjMttFFWriSHUvWsVHkj0fmjm7KQMeOXvC2IJjQFZNpcSZvl-5jA5aOCbiH2VFeBcu_fLmz3O0U99PA7vNfr62ogi5kn_M943AFRDIZEqjmuFH7u6RkzDvCMzEvAMuJqYlNpi-iJasCUQfZ6agIg_6mJr2nRMrptQm8uP5KOD-WZUlNMXpsvk3Q2fGGqUO1d1kvaJ2Pz_V5ZXBJu-XOg"

dms2dd <- function(d, m, s) d + m/60 + s/3600
lat <- dms2dd(50, 9, 7.0)
lon <- dms2dd(37, 39, 49.7)

pt <- st_sf(id = 1, geometry = st_sfc(st_point(c(lon, lat)), crs = 4326))

# buffer in a metric CRS (UTM 37N covers eastern Ukraine well)
buf <- pt |>
  st_transform(32637) |>
  st_buffer(5000) |>
  st_transform(4326)   # blackmarbler requires WGS84 input

# MONTHLY

r <- bm_extract(
  roi_sf          = buf,
  product_id      = "VNP46A3",          # monthly, gap-filled, cloud-corrected
  date            = "2022-06",
  bearer          = bearer,
  aggregation_fun = c("mean", "median"),
  quality_flag_rm = c(2)                # drop poor-quality/low-confidence pixels
)

months <- format(seq(as.Date("2022-01-01"), as.Date("2022-12-01"), by = "month"), "%Y-%m")

panel_monthly <- bm_extract(
  roi_sf          = buf,
  product_id      = "VNP46A3",
  date            = months,
  bearer          = bearer,
  aggregation_fun = "mean",
  quality_flag_rm = c(2),
  check_all_tiles_exist = F
)

# DAILY

days <- format(seq(as.Date("2022-02-20"), as.Date("2022-02-28"), by = "day"), "%Y-%m-%d")

panel_daily <- bm_extract(
  roi_sf          = buf,
  product_id      = "VNP46A2",
  date            = days,
  bearer          = bearer,
  aggregation_fun = c("mean", "median"),
  quality_flag_rm = c(2),
  check_all_tiles_exist = F
)

days <- format(seq(as.Date("2022-03-01"), as.Date("2022-03-10"), by = "day"), "%Y-%m-%d")

panel_daily1 <- bm_extract(
  roi_sf          = buf,
  product_id      = "VNP46A2",
  date            = days,
  bearer          = bearer,
  aggregation_fun = c("mean", "median"),
  quality_flag_rm = c(2),
  check_all_tiles_exist = F
)

# create list of data for all street precision war events

events <- viina |>
  filter(GEO_PRECISION == "STREET") |>
  select(event_id, longitude, latitude, asciiname, ADM1_NAME, ADM2_NAME, date, time) |>
  distinct()
events <- events |>
  mutate(date = as.Date(as.character(date), format = "%Y%m%d"))
events_sf <- events |>
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = F)

events_buf <- events_sf |>
  st_transform(32637) |> st_buffer(5000) |> st_transform(4326)

offsets <- -3:6   # 3 before, event day, 6 after = 10 days

event_dates <- events |>
  st_drop_geometry() |>
  select(event_id, date) |>
  crossing(offset = offsets) |>
  mutate(target_date = date + offset)

# collapse to: for each calendar date, which event ids need it
dates_needed <- event_dates |>
  group_by(target_date) |>
  summarise(ids = list(unique(event_id)), .groups = "drop") |>
  arrange(target_date)

results <- vector("list", nrow(dates_needed))

for (i in seq_len(nrow(dates_needed))) {
  d   <- dates_needed$target_date[i]
  ids <- dates_needed$ids[[i]]
  roi_sub <- events_buf |> filter(event_id %in% ids)
  
  results[[i]] <- tryCatch(
    bm_extract(
      roi_sf                = roi_sub,
      product_id             = "VNP46A2",
      date                   = format(d, "%Y-%m-%d"),
      bearer                 = bearer,
      aggregation_fun         = "mean",
      quality_flag_rm         = c(2),
      check_all_tiles_exist  = FALSE
    ),
    error = function(e) { message("failed ", d, ": ", e$message); NULL }
  )
  
  if (i %% 20 == 0) {
    saveRDS(bind_rows(results), "ntl_daily_progress.rds")  # checkpoint
    message(i, "/", nrow(dates_needed))
  }
}

daily_long <- bind_rows(results)
saveRDS(daily_long, "ntl_daily_long.rds")

daily_long <- daily_long |> rename(target_date = date) |> mutate(target_date = as.Date(target_date))

panel_long <- event_dates |>
  left_join(daily_long, by = c("event_id", "target_date"))
# id | event_date | offset | target_date | mean | n_pixels   <- good for regressions/event-study plots

# panel_wide <- panel_long |>
#   mutate(col = paste0("ntl_", ifelse(offset < 0, paste0("m", abs(offset)), paste0("p", offset)))) |>
#   select(event_id, date, col, ntl_mean) |>
#   pivot_wider(names_from = col, values_from = ntl_mean)
## id | event_date | ntl_m3 | ntl_m2 | ntl_m1 | ntl_p0 | ntl_p1 ... ntl_p6

panel_long <- panel_long |>
  mutate(low_quality = prop_non_na_pixels < 0.5)   # flag threshold — adjust as needed

# option 1: NA out unreliable readings rather than silently including them
panel_long <- panel_long |>
  mutate(mean = ifelse(low_quality, NA, mean))

# option 2: just carry the flag through and let your analysis decide





