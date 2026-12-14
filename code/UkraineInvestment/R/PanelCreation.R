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
    read.csv(f, stringsAsFactors = FALSE, row.names = NULL),
    envir = .GlobalEnv
  )
}

# Run DataPrep.R first

#--------------------------
# District-YearMonth panel 
#--------------------------
# Why do some districts receive more projects than others?
# Where are reconstruction projects allocated?

# standardize DREAM names
dream_adm3 <- dream_adm3 %>%
  rename(
    ADM1_EN = Region,
    ADM2_EN = District,
    ADM3_EN = Community
  )

# create all communities
communities <- adm3 %>%
  st_drop_geometry() %>%
  distinct(
    ADM1_EN,
    ADM2_EN,
    ADM3_EN
  )

# create all months
months <- data.frame(
  YearMonth = sort(unique(dream_adm3$YearMonth))
)

# Community x Month skeleton
panel1 <- tidyr::crossing(
  communities,
  months
)

# add conflict data
panel1 <- panel1 %>%
  left_join(
    viina_monthly,
    by = c(
      "YearMonth",
      "ADM1_EN",
      "ADM2_EN",
      "ADM3_EN"
    )
  ) %>%
  mutate(
    war_events = coalesce(war_events, 0)
  )

# add DREAM data
panel1 <- panel1 %>%
  left_join(
    dream_adm3,
    by = c(
      "YearMonth",
      "ADM1_EN",
      "ADM2_EN",
      "ADM3_EN"
    )
  )

panel1 <- panel1 %>%
  mutate(
    project_count = coalesce(project_count, 0)
  )

panel1 <- panel1 %>%
  tidyr::separate(
    YearMonth,
    into = c("Year", "Month"),
    sep = "-",
    remove = FALSE,
    convert = TRUE
  )

panel1 <- panel1 %>%
  mutate(
    wardummy = 1
  ) %>%
  relocate(
    wardummy,
    .after = Year
  )

# creation of community ID since there are several hromadas with the same name
# in different regions and districts.

panel1 <- panel1 %>%
  mutate(
    community_id = interaction(
      ADM1_EN,
      ADM2_EN,
      ADM3_EN,
      drop = TRUE
    )
  )

panel1 <- panel1 %>%
  mutate(
    any_project = as.integer(project_count > 0)
  )

panel1 <- panel1 %>%
  arrange(community_id, YearMonth) %>%
  group_by(community_id) %>%
  mutate(
    war_events_l1 = lag(war_events, 1),
    war_events_l3 = lag(war_events, 3),
    war_events_l6 = lag(war_events, 6)
  ) %>%
  ungroup()

# # Final checks
# range(panel1$YearMonth)
# 
# sum(panel1$war_events)
# 
# sum(panel1$project_count)
# 
# n_distinct(panel1$ADM3_EN)
# 
# nrow(panel1)


#--------------------------
# Panel dataset for Model 1
#--------------------------

# write.csv(sf::st_drop_geometry(panel1), "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/panel1.csv",
#           row.names = FALSE)


# add distance to frontline

panel2 <- panel1 %>%
  left_join(adm3_dist, by = "ADM3_EN")

panel2 <- panel2 %>%
  mutate(
    log_dist = log(dist_adm3_km + 1)
  )

#--------------------------
# Panel dataset for Model 2
#--------------------------

# write.csv(sf::st_drop_geometry(panel2), "C:/Users/wiedmann4/Dropbox/UkraineInvestment/Temp/Panel/panel2.csv",
#           row.names = FALSE)



#--------------------------------------------
# Further panel additions - disregard for now
#--------------------------------------------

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

# panel <- panel %>%
#   left_join(fDi, by = c("Year" = "Project.year"))


# panel <- panel %>%
#   left_join(
#     extrade, by = c("Year", "ADM1_EN")
#     ) %>%
#   relocate(Exports.goods, .before = 5)
# 
# panel <- panel %>%
#   relocate(Imports.goods, .before = 6)

# panel <- panel %>%
#   left_join(adm2_dist, by = "ADM2_EN")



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
