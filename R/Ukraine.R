setwd("C:/Users/wiedmann4/Dropbox/Ukraine Investment")
library(tidyverse)
library(dplyr)
library(readxl)
library(scales)
library(ggplot2)
library(sf)
library(patchwork)
library(raster)
library(rnaturalearth)
library(geodata)
library(ggrepel)
library(extrafont)
library(showtext)
font_add_google("Crimson Text", "cm")
showtext_auto()
library(lubridate)
library(fixest)

#### Corruption GDL Data ####

gdl <- read.csv("GDL-CorruptionData-1.0.csv", header = TRUE, sep = ";")
gdlUA <- filter(gdl, country == "Ukraine")
ggplot(data = gdlUA, mapping = aes(x = year, y = fullsci, color = region)
       ) +
  scale_y_discrete(breaks = seq(40,60, by = 2))+
  geom_point()
print(sort(unique(gdlUA$region_sci)))


#### Introduce GODAD datasets ####

godad <- read.csv("~/aidcorruption/Data work/adm2pan_china_india_wb.csv")
godadua <- filter(godad, name_0 == "Ukraine")
print(sort(unique(godadua$name_1)))
print(colnames(unique(godadua)))
godadua <- godadua[-c(734, 1916), ]

# Create new variable name_1.1 based on name_1 values
godadua$name_1.1 <- case_when(
  # Central region
  godadua$name_1 %in% c("Vinnytsya", "Kirovohrad", "Poltava", "Cherkasy", "Khmel'nyts'kyy") ~ 
    "Central (Vinnycka, Kirovogradska, Poltavska, Cherk",
  
  # East region
  godadua$name_1 %in% c("Dnipropetrovs'k", "Donets'k", "Luhans'k", "Kharkiv") ~ 
    "East (Dnipropetrovska, Donecka, Luganska, Kharkivs",
  
  # North region
  godadua$name_1 %in% c("Zhytomyr", "Kiev", "Kiev City", "Sumy", "Chernivtsi", "Chernihiv") ~ 
    "North (Gytomyrska, Kyivska, Sumska, Chernigivska,",
  
  # South region
  godadua$name_1 %in% c("Crimea", "Zaporizhzhya", "Mykolayiv", "Odessa", "Kherson", "Sevastopol'") ~ 
    "South (AR Krym, Zaporizka, Mykolaivska, Odeska, Kh",
  
  # West region
  godadua$name_1 %in% c("Volyn", "Transcarpathia", "Ivano-Frankivs'k", "L'viv", "Rivne", "Ternopil'") ~ 
    "West (Volynska, Zakarpatska, Iv-Frankivska, Lvivsk",
  
  # Keep original value for any unmatched entries
  TRUE ~ godadua$name_1
)

godaduasel <- godadua %>% select(name_0, name_1, name_2, name_1.1, CHN_comm, year, IND_comm, WB_comm)
godaduasel$WB_commM <- godaduasel$WB_comm / 1000000

#lower_bound <- quantile(godaduasel$WB_commM, 0.05, na.rm = TRUE)
#upper_bound <- quantile(godaduasel$WB_commM, 0.95, na.rm = TRUE)
#godaduasel$WB_commM_winsorized <- pmin(pmax(godaduasel$WB_commM, lower_bound), upper_bound)

#godaduasel <- godaduasel[-c(1916), ]
ggplot(data = godaduasel, mapping = aes(x = year, y = WB_commM, color = name_1.1)
       )+
  #scale_y_discrete(breaks = seq(0,1300000000, by = 2000000))+
  geom_point()
  #geom_smooth(method ="lm")
  


#### DREAM Database ####

dream <- read.csv("C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/DREAM/dream_ideas_with_finance_collapsed.csv")

dream <- dream %>%
  filter(
    !is.na(pcode_longitude),
    !is.na(pcode_latitude)
  )

dream <- st_as_sf(
  dream,
  coords = c("pcode_longitude", "pcode_latitude"),  # IMPORTANT: lon first!
  crs = 4326
)

dream_ideas <- readRDS("C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/DREAM/dream_ideas_without_finance.rds")

dreamadm0 <- st_read("C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/DREAM/ukr_admbnda_adm0_sspe_20240416.shp")
dreamadm1 <- st_read("C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/DREAM/ukr_admbnda_adm1_sspe_20240416.shp")
dreamadm2 <- st_read("C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/DREAM/ukr_admbnda_adm2_sspe_20240416.shp")
dreamadm3 <- st_read("C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/DREAM/ukr_admbnda_adm3_sspe_20240416.shp")

# Plot Hromada level (ADM3) of Ukraine
# ggplot(dreamadm3) +
#   geom_sf(fill = "#69b3a2", color = "white") +
#   theme_void()

#### VIINA conflict data ####

# Load viina data
viina26 <- read.csv("C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/VIINA/Data/event_info_latest_2026.csv")
viina25 <- read.csv("C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/VIINA/Data/event_info_latest_2025.csv")
viina24 <- read.csv("C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/VIINA/Data/event_info_latest_2024.csv")
viina23 <- read.csv("C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/VIINA/Data/event_info_latest_2023.csv")
viina22 <- read.csv("C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/VIINA/Data/event_info_latest_2022.csv")


# Convert to sf object (replace "lon" and "lat" with your actual column names)
viina26 <- st_as_sf(viina26, coords = c("longitude", "latitude"), crs = 4326)
viina25 <- st_as_sf(viina25, coords = c("longitude", "latitude"), crs = 4326)
viina24 <- st_as_sf(viina24, coords = c("longitude", "latitude"), crs = 4326)
viina23 <- st_as_sf(viina23, coords = c("longitude", "latitude"), crs = 4326)
viina22 <- st_as_sf(viina22, coords = c("longitude", "latitude"), crs = 4326)

# merge all years of VIINA together

viina <- rbind(viina22, viina23, viina24, viina25, viina26)

viina <- st_as_sf(viina, coords = c("longitude", "latitude"), crs = 4326)

intersects <- st_intersects(viina, dreamadm1)

viina <- viina[lengths(st_intersects(viina, dreamadm1)) > 0, ]

world <- ne_countries(scale = "medium", returnclass = "sf")
ukraine <- world[world$name == "Ukraine", ]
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


# map_ua <- ggplot() +
#      #geom_sf(data = ua_oblasts, fill = "antiquewhite", color = "black") +
#      geom_sf(data = dreamadm1, fill = "grey", color = "black", linewidth = 0.3) +
#      geom_sf(data = viina, aes(color = "Conflict events"), size = 2) +
#      geom_sf(
#        data = dream, 
#        aes(color = "Reconstruction project ideas"), 
#        size = 2
#        ) +
#      geom_text_repel(
#        data = viina_labels,
#        aes(x = X,
#            y = Y,
#            label = ADM1_NAME),
#        size = 5,
#        max.overlaps = Inf
#        ) +
#      scale_color_manual(
#         name = "",
#         values = c("Conflict events #" = "red",
#                    "Reconstruction project ideas" = "green")
#        ) +
#      theme_minimal() +
#      labs(
#          title = "Conflict Data (VIINA) in Ukraine in 2026 (until June)",
#          x = "Longitude",
#          y = "Latitude"
#        ) +
#         theme(text = element_text(family = "sans"),
#               legend.text = element_text(size = 12),
#               legend.position = "bottom")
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

viina_counts <- viina %>%
  st_drop_geometry() %>%
  group_by(ADM1_NAME) %>%
  summarise(events = n(), .groups = "drop")

dreamadm1_plot <- dreamadm1 %>%
  left_join(viina_counts, by = c("ADM1_EN" = "ADM1_NAME"))

dreamadm1_plot$events[is.na(dreamadm1_plot$events)] <- 0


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

#### Correlation - FDI:Conflict ####

# Convert events to sf object
viina_sf <- st_as_sf(viina, coords = c("longitude", "latitude"), crs = 4326)

# Load oblast shapefile (must contain ADM1_NAME)
dreamadm1 <- st_read("C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/DREAM/ukr_admbnda_adm1_sspe_20240416.shp")

# Spatial join: assign each event to an oblast
viina_sf <- st_join(viina_sf, dreamadm1["ADM1_EN"])

viina_sf <- viina_sf %>%
  mutate(
    date = ymd(date),        # converts YYYYMMDD → Date
    Year = year(date)
  )

# Extract year
viina_sf <- viina_sf %>%
  mutate(Year = year(date))

# Aggregate to oblast-year 

conflict_oblast_year <- viina_sf %>%
  st_drop_geometry() %>%
  group_by(ADM1_NAME, Year) %>%
  summarise(
    conflict_events = n(),
    .groups = "drop"
  )

fdi_clean <- nbu_inward_by_regions_y %>%
  mutate(
    Year = as.numeric(Year),
    DirectInvestmentTotal = as.numeric(gsub(",", "", DirectInvestmentTotal))
  )

conflict_oblast_year <- conflict_oblast_year %>%
  mutate(ADM1_NAME = recode(ADM1_NAME,
                            "Kyivska" = "Kyiv oblast",
                            "Dnipropetrovska" = "Dnipropetrovsk oblast",
                            "Vinnytska" = "Vinnytsia oblast",
                            "Volynska" = "Volyn oblast",
                            "Donetska" = "Donetsk oblast",
                            "Zhytomyrska" = "Zhytomyr oblast",
                            "Zakarpatska" = "Zakarpattia oblast",
                            "Zaporizka" = "Zaporizhzhia oblast",
                            "Ivano-Frankivska" = "Ivano-Frankivsk oblast",
                            "Kirovohradska" = "Kirovohrad oblast",
                            "Luhanska" = "Luhansk oblast",
                            "Lvivska" = "Lviv oblast",
                            "Mykolaivska" = "Mykolaiv oblast",
                            "Odeska" = "Odesa oblast",
                            "Poltavska" = "Poltava oblast",
                            "Rivnenska" = "Rivne oblast",
                            "Sumska" = "Sumy oblast",
                            "Ternopilska" = "Ternopil oblast",
                            "Kharkivska" = "Kharkiv oblast",
                            "Khersonska" = "Kherson oblast",
                            "Khmelnytska" = "Khmelnytskyi oblast",
                            "Cherkaska" = "Cherkasy oblast",
                            "Chernivetska" = "Chernivtsi oblast"
  ))

panel_data <- fdi_clean %>%
  left_join(conflict_oblast_year, by = c("Region" = "ADM1_NAME", "Year")) %>%
  mutate(
    conflict_events = replace_na(conflict_events, 0)
  )

panel_data <- panel_data %>%
  filter(Year >= 2022)

# Simple Pearson correlations
cor(panel_data$DirectInvestmentTotal, panel_data$conflict_events, use = "complete.obs")

# result: 0.08582292

# Within-oblast correlation
# “Does FDI change within an oblast when conflict intensity changes?”

panel_data <- panel_data %>%
  group_by(Region) %>%
  mutate(
    FDI_dm = DirectInvestmentTotal - mean(DirectInvestmentTotal, na.rm = TRUE),
    conflict_dm = conflict_events - mean(conflict_events, na.rm = TRUE)
  ) %>%
  ungroup()

cor(panel_data$FDI_dm, panel_data$conflict_dm, use = "complete.obs")

# result: -0.1959764

# Lagged correlation 
# Does past conflict correlate with current FDI?
panel_data <- panel_data %>%
  arrange(Region, Year) %>%
  group_by(Region) %>%
  mutate(
    conflict_lag1 = lag(conflict_events, 1)
  ) %>%
  ungroup()

cor(panel_data$DirectInvestmentTotal, panel_data$conflict_lag1, use = "complete.obs")

# result: 0.2008698

ggplot(panel_data, aes(x = conflict_events, y = DirectInvestmentTotal)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal()

# Transforming FDI using the inverse hyperbolic sine (IHS)

panel_data <- panel_data %>%
  mutate(
    ihs_FDI = asinh(DirectInvestmentTotal)
  )
# Simple Pearson correlation
cor(panel_data$ihs_FDI, panel_data$conflict_events)

# result: -0.2021276

# Within-oblast correlation
# “Does FDI change within an oblast when conflict intensity changes?”

panel_data <- panel_data %>%
  group_by(Region) %>%
  mutate(
    FDI_dm = ihs_FDI - mean(ihs_FDI, na.rm = TRUE),
    conflict_dm = conflict_events - mean(conflict_events, na.rm = TRUE)
  ) %>%
  ungroup()

cor(panel_data$FDI_dm, panel_data$conflict_dm, use = "complete.obs")

# result: -0.2149158

# Lagged correlation 
# Does past conflict correlate with current FDI?
panel_data <- panel_data %>%
  arrange(Region, Year) %>%
  group_by(Region) %>%
  mutate(
    conflict_lag1 = lag(conflict_events, 1)
  ) %>%
  ungroup()

cor(panel_data$ihs_FDI, panel_data$conflict_lag1, use = "complete.obs")

# result: -0.1825294

panel_data <- panel_data %>%
  group_by(Region) %>%
  mutate(
    ihs_FDI_within = ihs_FDI - mean(ihs_FDI, na.rm = TRUE),
    conflict_lag1_within = conflict_lag1 - mean(conflict_lag1, na.rm = TRUE)
  ) %>%
  ungroup()


panel_data_plot <- panel_data %>%
  filter(!is.na(conflict_lag1_within))

cor <- ggplot(panel_data, aes(x = conflict_events, y = ihs_FDI)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal(base_family = "cm") +
  labs(
    title = "Simple Pearson correlation between FDI and conflict events",
    x = "Conflict events count",
    y = "FDI (inverse hyperbolic sine)"
  ) +
  theme(
    plot.title = element_text(size = 30, face = "bold"),
    axis.title = element_text(size = 22),
    axis.text = element_text(size = 16),
    text = element_text(family = "cm")
  )

ggsave(
  filename = "correlation.png",
  plot = cor,
  dpi = 300,
  width = 6,
  height = 4
)

lag <- ggplot(panel_data, aes(x = conflict_lag1, y = ihs_FDI)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal(base_family = "cm") +
  labs(
    title = "Lagged correlation between FDI and conflict events",
    x = "Lagged conflict events count",
    y = "FDI (inverse hyperbolic sine)"
  ) +
  theme(
    plot.title = element_text(size = 30, face = "bold"),
    axis.title = element_text(size = 22),
    axis.text = element_text(size = 16),
    text = element_text(family = "cm")
  )

ggsave(
  filename = "lag_correlation.png",
  plot = lag,
  dpi = 300,
  width = 6,
  height = 4
)

within <- ggplot(panel_data, aes(x = conflict_dm, y = FDI_dm)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal(base_family = "cm") +
  labs(
    title = "Within oblast correlation between FDI and conflict events",
    x = "Conflict events count",
    y = "FDI (inverse hyperbolic sine)"
  ) +
  theme(
    plot.title = element_text(size = 30, face = "bold"),
    axis.title = element_text(size = 22),
    axis.text = element_text(size = 16),
    text = element_text(family = "cm")
  )

ggsave(
  filename = "within_correlation.png",
  plot = within,
  dpi = 300,
  width = 6,
  height = 4
)

# within oblast and lagged correlation
cor_within_lagged <- ggplot(
  panel_data_plot,
  aes(x = conflict_lag1_within, y = ihs_FDI_within)
  ) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  
  labs(
    title = "Within-region lagged relationship between conflict and FDI",
    x = "Conflict events (t-1), demeaned",
    y = "FDI (IHS), demeaned"
  ) +
  
  theme_minimal(base_family = "cm") +
  theme(
    plot.title = element_text(size = 24, face = "bold"),
    axis.title = element_text(size = 20),
    axis.text = element_text(size = 16)
  )

ggsave(
  filename = "within_lag.png",
  plot = cor_within_lagged,
  dpi = 300,
  width = 6,
  height = 4
)
