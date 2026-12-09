# ========================
# Panel data set creation
# ========================

# Read dataframes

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

# Run DataPrep.R first

#### District-year panel #### 
# Why do some districts receive more projects than others?
# Where are reconstruction projects allocated?

panel <- adm3

panel <- gdp %>%
  left_join(panel, by = c("ADM0" = "ADM0_EN"))

reggdp <- reggdp %>%
  mutate(Year = as.integer(Year))

panel <- panel %>%
  left_join(reggdp, by = c("ADM1_EN" = "ADM1", "Year"))

panel <- panel %>%
  left_join(language, by = c("ADM1_EN" = "ADM1"))

panel <- panel %>%
  left_join(population, by = c("ADM1_EN" = "ADM1"))

panel <- panel %>%
  left_join(poplangnat, by = c("ADM2_EN" = "ADM2", "ADM1_EN" = "ADM1"))

panel <- panel %>%
  left_join(education, by = c("ADM1_EN" = "ADM1"))

# panel <- panel %>%
#   left_join(gravity, by = c("Year" = "year"))

# for year-community analysis
panel <- panel %>%
  left_join(dream_adm3, by = c("Year", "ADM1_EN" = "Region", "ADM2_EN" = "District", "ADM3_EN" = "Community"))

panel <- panel %>%
  mutate(
    wardummy = as.integer(Year >= 2022 & Year <= 2026)
  ) %>%
  relocate(wardummy, .before = 2)

# panel <- panel %>%
#   left_join(fDi, by = c("Year" = "Project.year"))

panel <- panel %>%
  left_join(
    viina_count_adm2 %>%
      rename(war_events = events),
    by = c("ADM2_EN" = "ADM2_NAME")
  ) %>%
  mutate(
    war_events = ifelse(
      wardummy == 1,
      coalesce(war_events, 0),
      0
    ) 
  ) %>% 
  relocate(war_events, .before = 3)

# panel <- panel %>%
#   left_join(
#     extrade, by = c("Year", "ADM1_EN")
#     ) %>%
#   relocate(Exports.goods, .before = 5)
# 
# panel <- panel %>%
#   relocate(Imports.goods, .before = 6)

panel <- panel %>%
  left_join(adm2_dist, by = "ADM2_EN")

# write.csv(panel, "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/panel.csv",
#            row.names = F)


#### Project-transition panel ####
# Why do some projects succeed while others fail? When do DREAMs come true?

transition_panel <- dream %>%
  arrange(Project.code, vintage) %>%
  group_by(Project.code) %>%
  mutate(
    previous_status = lag(Project.status),
    
    changed_status = if_else(
      !is.na(previous_status) &
        previous_status != Project.status,
      1L,
      0L
    ),
    
    transition = if_else(
      changed_status == 1,
      paste(previous_status,
            "to",
            Project.status),
      NA_character_
    ),
    
    initial_status = first(Project.status),
    
    current_status = Project.status
  ) %>%
  ungroup()
