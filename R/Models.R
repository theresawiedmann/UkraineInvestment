#========================
# Simple OLS regression
#========================

# Read dataframes

files <- list.files(
  "C:/Users/wiedmann4/Dropbox/Ukraine Investment/Temp/Panel",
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


panel_adm2 <- panel %>%
  group_by(
    Year,
    ADM1_EN,
    ADM2_EN
  ) %>%
  summarise(
    across(everything(), first),
    .groups = "drop"
  )

panel_adm2 <- panel_adm2 %>%
  filter(Year >= 2023)


model0 <- lm(
  project_count ~ war_events,
  data = panel_adm2
)

summary(model0)

model1 <- lm(
  project_count ~
    war_events +
    RegGDPUAH,
  data = panel_adm2
)

summary(model1)

