#### Loading FDI data from NBU ####
# 1. Read total FDI, quarters
nbu_inward_by_regions_q <- read_excel(
  "C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/NBU/Direct Investment in Ukraine_total_q.xlsx",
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
  "C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/NBU/Direct Investment in Ukraine_total_y.xlsx",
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
  "C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/NBU/Direct Investment in Ukraine_total_q.xlsx",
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

# # collapse to year level
# nbu_inward_by_country_y <- nbu_inward_by_country_q %>%
#   group_by(Year, Investor) %>%
#   summarise(DirectInvestmentTotal = sum(DirectInvestmentTotal, na.rm = TRUE),
#             across(everything(), first),
#             .groups = 'drop')

# 1.2.1 Read total FDI, flows by country, years
nbu_inward_by_country_y <- read_excel(
  "C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/NBU/Direct Investment in Ukraine_total_y.xlsx",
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
  "C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/NBU/Direct Investment in Ukraine_total_q.xlsx",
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

# collapse to year level
# nbu_inward_by_sector_y <- nbu_inward_by_sector_q %>%
#   group_by(Year, Sector) %>%
#   summarise(DirectInvestmentTotal = sum(DirectInvestmentTotal, na.rm = TRUE),
#             across(everything(), first),
#             .groups = 'drop')

# 1.3.1 Read total FDI, flows by sector, annually
nbu_inward_by_sector_y <- read_excel(
  "C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/NBU/Direct Investment in Ukraine_total_y.xlsx",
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
  "C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/NBU/Direct Investment in Ukraine_total_y.xlsx",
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
  "C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/NBU/Direct Investment in Ukraine_total_y.xlsx",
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
  "C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/NBU/Direct Investment in Ukraine_total_y.xlsx",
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

#### Plotting the NBU FDI data ####

#### Quarters ####

# Inward FDI by country, quarters

# Identify top 10 investor countries over full period
top_countries_q <- nbu_inward_by_country_q %>%
  group_by(Investor) %>%
  summarise(DirectInvestmentTotal = sum(DirectInvestmentTotal, na.rm = TRUE)) %>%
  arrange(desc(DirectInvestmentTotal)) %>%
  slice(1:10) %>%
  pull(Investor)

# Without EU countries

nbu_inward_by_country_q <- nbu_inward_by_country_q %>%
  mutate(Investor = str_squish(Investor))

nbu_inward_by_country_q_noEU <- nbu_inward_by_country_q %>%
  filter(Investor != "EU countries2")

top_countries_q_noEU <- nbu_inward_by_country_q_noEU %>%
  group_by(Investor) %>%
  summarise(DirectInvestmentTotal = sum(DirectInvestmentTotal, na.rm = TRUE)) %>%
  arrange(desc(DirectInvestmentTotal)) %>%
  slice(1:10) %>%
  pull(Investor)

top_five_q_noEU <- nbu_inward_by_country_q_noEU %>%
  group_by(Investor) %>%
  summarise(DirectInvestmentTotal = sum(DirectInvestmentTotal, na.rm = TRUE)) %>%
  arrange(desc(DirectInvestmentTotal)) %>%
  slice(1:5) %>%
  pull(Investor)

# Filter data
plot_data_q <- nbu_inward_by_country_q %>%
  filter(Investor %in% top_countries_q)

plot_data_q_noEU <- nbu_inward_by_country_q_noEU %>%
  filter(Investor %in% top_countries_q_noEU)

plot_five_q_noEU <- nbu_inward_by_country_q_noEU %>%
  filter(Investor %in% top_five_q_noEU)

nbu_inward_by_country_q <- plot_data_q %>%
  mutate(Quarter = as.yearqtr(Quarter, format = "%Y_%q"))

nbu_inward_by_country_q_noEU <- plot_data_q_noEU %>%
  mutate(Quarter = as.yearqtr(Quarter, format = "%Y_%q"))

nbu_inward_by_country_q_noEU5 <- plot_five_q_noEU %>%
  mutate(Quarter = as.yearqtr(Quarter, format = "%Y_%q"))

# ggplot(
#   data= nbu_inward_by_country_q,
#   aes(x = Quarter, 
#       y = DirectInvestmentTotal,
#       group = Investor,
#       colour = Investor)
# ) +
#   geom_line(size = 0.8) + 
#   labs(
#     title = "Inward FDI to Ukraine by Investor Country (Quarterly)",
#     x = "Quarter",
#     y = "Direct investment total (in million USD)",
#     color = "Investor Country"
#   ) +
#   scale_y_continuous(labels = comma)+ 
#   theme_minimal()
#   )

# ggplot(
#   data= nbu_inward_by_country_q_noEU,
#   aes(x = Quarter, 
#       y = DirectInvestmentTotal,
#       group = Investor,
#       colour = Investor)
# ) +
#   geom_line(size = 0.8) + 
#   labs(
#     title = "Inward FDI to Ukraine by Investor Country (Quarterly) (excl. EU countries as a group)",
#     x = "Quarter",
#     y = "Direct investment total (in million USD)",
#     color = "Investor Country"
#   ) +
#   scale_y_continuous(labels = comma)+ 
#   theme_minimal()
# )

# ggplot(
#   data= nbu_inward_by_country_q_noEU5,
#   aes(x = Quarter, 
#       y = DirectInvestmentTotal,
#       group = Investor,
#       colour = Investor)
# ) +
#   geom_line(size = 0.8) + 
#   labs(
#     title = "Inward FDI to Ukraine by Investor Country (Quarterly) (excl. EU countries as a group)",
#     x = "Quarter",
#     y = "Direct investment total (in million USD)",
#     color = "Investor Country"
#   ) +
#   scale_y_continuous(labels = comma)+ 
#   theme_minimal()
# )

# Considering round tripping: taking out Cyprus, Netherlands, Switzerland and Austria

nbu_inward_by_country_q_noRT <- nbu_inward_by_country_q_noEU %>%
  mutate(Investor = str_squish(Investor)) %>%
  filter(!Investor %in% c("Cyprus", "Netherlands", "Switzerland", "Austria"))

top_countries_q_noRT <- nbu_inward_by_country_q_noRT %>%
  group_by(Investor) %>%
  summarise(DirectInvestmentTotal = sum(DirectInvestmentTotal, na.rm = TRUE)) %>%
  arrange(desc(DirectInvestmentTotal)) %>%
  slice(1:10) %>%
  pull(Investor)

plot_data_q_noRT <- nbu_inward_by_country_q_noRT %>%
  filter(Investor %in% top_countries_q_noRT)

nbu_inward_by_country_q_noRT <- plot_data_q_noRT %>%
  mutate(Quarter = as.yearqtr(Quarter, format = "%Y_%q"))

# ggplot(
#   data= nbu_inward_by_country_q_noRT,
#   aes(x = Quarter, 
#       y = DirectInvestmentTotal,
#       group = Investor,
#       colour = Investor)
# ) +
#   geom_line(size = 0.8) + 
#   labs(
#     title = "Inward FDI to Ukraine by Investor Country (Quarterly) (excl. EU countries as a group and Round-Tripping Countries)",
#     x = "Quarter",
#     y = "Direct investment total (in million USD)",
#     color = "Investor Country"
#   ) +
#   scale_y_continuous(labels = comma)+ 
#   theme_minimal()
# )

#### Years ####
 
# Inward FDI by country, years

# Identify top 10 investor countries over full period
top_countries_y <- nbu_inward_by_country_y %>%
  group_by(Investor) %>%
  summarise(DirectInvestmentTotal = sum(DirectInvestmentTotal, na.rm = TRUE)) %>%
  arrange(desc(DirectInvestmentTotal)) %>%
  slice(1:10) %>%
  pull(Investor)

# Filter data
plot_data_y <- nbu_inward_by_country_y %>%
  filter(Investor %in% top_countries_y)

# ggplot(
#   data= plot_data_y,
#   aes(x = Year,
#       y = DirectInvestmentTotal,
#       group = Investor,
#       colour = Investor)
# ) +
#   geom_line(size = 0.8) +
#   labs(
#     title = "Inward FDI to Ukraine by Investor Country (Annualy)",
#     x = "Year",
#     y = "Direct investment total (in million USD)",
#     color = "Investor Country"
#   ) +
#   scale_y_continuous(labels = comma)+
#   theme_minimal()
# )

# Considering round tripping: taking out Cyprus, Netherlands, Switzerland 
# and Austria

nbu_inward_by_country_y_noRT <- nbu_inward_by_country_y %>%
  mutate(Investor = str_squish(Investor)) %>%
  filter(!Investor %in% c("Cyprus", "Netherlands", "Switzerland", "Austria"))

top_countries_y_noRT <- nbu_inward_by_country_y_noRT %>%
  group_by(Investor) %>%
  summarise(DirectInvestmentTotal = sum(DirectInvestmentTotal, na.rm = TRUE)) %>%
  arrange(desc(DirectInvestmentTotal)) %>%
  slice(1:10) %>%
  pull(Investor)

plot_data_y_noRT <- nbu_inward_by_country_y_noRT %>%
  filter(Investor %in% top_countries_y_noRT)

plot_data_y_noRT <- plot_data_y_noRT %>%
  mutate(Year = as.numeric(Year))

# InwardFDIAnoRT <- ggplot(
#   data = plot_data_y_noRT,
#   aes(
#     x = Year,
#     y = DirectInvestmentTotal,
#     group = Investor,
#     colour = Investor
#   )
# ) +
#   geom_line(linewidth = 0.8) +
#   
#   geom_vline(
#     xintercept = 2022,
#     color = "red",
#     linewidth = 0.6,
#     linetype = "dashed"
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Investor Country (Annually) (excl. Round-Tripping Countries)",
#     x = "Year",
#     y = "Direct Investment Total (in million USD)",
#     color = "Investor Country"
#   ) +
#   
#   scale_y_continuous(labels = scales::comma) +
#   
#   scale_x_continuous(
#     breaks = seq(min(plot_data_y_noRT$Year),
#                  max(plot_data_y_noRT$Year),
#                  by = 1)
#   ) +
#   
#   theme_minimal(base_family = "cm") +
#   
#   theme(
#     plot.title = element_text(size = 30, face = "bold"),
#     legend.text = element_text(size = 24),
#     legend.title = element_text(size = 26),
#     axis.title = element_text(size = 20),
#     axis.text = element_text(size = 20)
#   )
# 
# ggsave(
#   filename = "Inward FDI to Ukraine by Investor Country (Annually) (excl. Round-Tripping Countries).png",
#   plot = InwardFDIAnoRT,
#   dpi = 300,
#   width = 8,
#   height = 6
# )

table_topcountry_y_noRT <- nbu_inward_by_country_y_noRT %>%
  group_by(Investor) %>%
  summarise(DirectInvestmentTotal = sum(DirectInvestmentTotal, na.rm = TRUE)) %>%
  arrange(desc(DirectInvestmentTotal)) %>%
  slice_head(n = 10) %>%
  mutate(Rank = row_number()) %>%
  select(Rank, Investor, DirectInvestmentTotal)

table_topcountry_y_noRT <- nbu_inward_by_country_y_noRT %>%
  mutate(period = ifelse(Year <= 2021, "pre", "post")) %>%
  group_by(Investor) %>%
  summarise(
    Total_All = sum(DirectInvestmentTotal, na.rm = TRUE),
    Total_2015_2021 = sum(DirectInvestmentTotal[Year <= 2021], na.rm = TRUE),
    Total_2022_2025 = sum(DirectInvestmentTotal[Year > 2021], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(Total_All)) %>%
  slice_head(n = 10) %>%
  mutate(Rank = row_number()) %>%
  dplyr::select(
    Rank,
    Investor,
    Total_All,
    Total_2015_2021,
    Total_2022_2025
  )

# gt_table <- table_topcountry_y_noRT %>%
#   gt() %>%
#   cols_label(
#     Rank = "",
#     Investor = "Country",
#     Total_All = "Total",
#     Total_2015_2021 = "2015–2021",
#     Total_2022_2025 = "2022–2025"
#   ) %>%
#   fmt_number(
#     columns = -c(Rank, Investor),
#     decimals = 1
#   ) %>%
#   tab_options(
#     table.border.top.width = px(1),
#     table.border.bottom.width = px(1),
#     column_labels.border.bottom.width = px(1),
#     table.font.size = 13,
#     table.font.names = "cm"
#     ) #%>%
#   #tab_header(title = md("**Top 10 FDI investors 2015-2025** (pre and during war periods)"))
# 
# 
# gtsave(
#   gt_table,
#   filename = "table_topcountries.png",
#   vwidth = 600,
#   vheight = 300
# )

# ggplot(
#   table_plot,
#   aes(y = reorder(Investor, -FDIshare))
# ) +
#   geom_text(aes(x = 0, label = sprintf("%2d", Rank)), hjust = 0) +
#   geom_text(aes(x = 0.1, label = Investor), hjust = 0) +
#   geom_text(aes(x = 1, label = sprintf("%.4f", FDIshare)), hjust = 1) +
#   facet_wrap(~period, ncol = 1, scales = "free_y") +
#   labs(
#     title = "Top Investor Countries by FDI Relative to GDP",
#     subtitle = "Comparison of pre- and post-2022 periods",
#     x = NULL,
#     y = NULL
#   ) +
#   scale_x_continuous(
#     limits = c(0, 1.05),
#     breaks = c(0, 0.1, 1),
#     labels = c("Rank", "Investor", "FDI/GDP")
#   ) +
#   theme_minimal() +
#   theme(
#     panel.grid = element_blank(),
#     axis.text.y = element_blank(),
#     axis.ticks = element_blank(),
#     strip.text = element_text(face = "bold", size = 11),
#     axis.text.x = element_text(size = 10),
#     plot.title = element_text(face = "bold", size = 13)
#   )


# Histogram FDI by country 2015-2025 (annually)

# 1. Identify top investor countries 
top_investors<- plot_data_y_noRT %>%
  filter(Year >= 2015 & Year <= 2025) %>%
  group_by(Investor) %>%
  summarise(total_FDI = sum(DirectInvestmentTotal, na.rm = TRUE)) %>%
  arrange(desc(total_FDI)) %>%
  slice_head(n = 5) %>%
  pull(Investor)


# 2. Filter data for these countries
hist_data <- plot_data_y_noRT %>%
  filter(Investor %in% top_investors,
         Year >= 2015 & Year <= 2025)

# 3. Create histogram
# ggplot(hist_data, aes(x = DirectInvestmentTotal, fill = Investor)) +
#   geom_histogram(
#     bins = 30,
#     alpha = 0.5,
#     position = "identity"
#   ) +
#   scale_x_continuous(labels = comma) +
#   labs(
#     title = "Distribution of FDI Levels by Top Investor Countries (2015–2025)",
#     x = "Direct Investment",
#     y = "Frequency",
#     fill = "Investor Country"
#   ) +
#   theme_minimal(base_size = 13) +
#   theme(
#     plot.title = element_text(face = "bold"),
#     legend.position = "bottom"
#   )

# ggplot(hist_data, aes(x = DirectInvestmentTotal, color = Investor)) +
#   geom_density(size = 1) +
#   scale_x_continuous(labels = comma) +
#   labs(
#     title = "Density of FDI Levels by Top Investor Countries (2015–2025)",
#     x = "FDI",
#     y = "Density"
#   ) +
#   theme_minimal()

# Inward FDI by region

nbu_inward_by_regions_q <- nbu_inward_by_regions_q %>%
  mutate(Quarter = as.yearqtr(Quarter, format = "%Y_%q"))

# ggplot(
#   data= nbu_inward_by_regions_q,
#   aes(x = Quarter, 
#       y = DirectInvestmentTotal,
#       group = Region,
#       colour = Region)
# ) +
#   geom_line(size = 0.8) + 
#   labs(
#     title = "Inward FDI to Ukraine by Region (Quarterly)",
#     x = "Quarter",
#     y = "DirectInvestmentTotal",
#     color = "Region"
#   ) +
#   scale_y_continuous(labels = comma)+ 
#   theme_minimal()
# )

#### Plot on a map of Ukraine ####

ukraine_map <- st_read("C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/Shapefiles/ukr_admbnda_adm1_sspe_20230201.shp")

# Quarters

nbu_inward_by_regions_q <- nbu_inward_by_regions_q %>%
  mutate(Region = recode(Region,
                         "Kyiv" = "Kyivska",
                         "City of Kyiv" = "Kyiv",
                         "Dnipropetrovsk" = "Dnipropetrovska",
                         "Vinnytsya" = "Vinnytska",
                         "Volyn" = "Volynska",
                         "Donetsk" = "Donetska",
                         "Zhytomyr" = "Zhytomyrska",
                         "Zakarpattya" = "Zakarpatska",
                         "Zaporizhzhya" = "Zaporizka",
                         "Ivano-Frankivsk" = "Ivano-Frankivska",
                         "Kirovohrad" = "Kirovohradska",
                         "Luhansk" = "Luhanska",
                         "Lviv" = "Lvivska",
                         "Mykolayiv" = "Mykolaivska",
                         "Odesa" = "Odeska",
                         "Poltava" = "Poltavska",
                         "Rivne" = "Rivnenska",
                         "Sumy" = "Sumska",
                         "Ternopil" = "Ternopilska",
                         "Kharkiv" = "Kharkivska",
                         "Kherson" = "Khersonska",
                         "Khmelnytskiy" = "Khmelnytska",
                         "Cherkasy" = "Cherkaska",
                         "Chernivtsi" = "Chernivetska",
                         "Chernihiv" = "Chernihivska"
  ))

fdi_range <- range(nbu_inward_by_regions_q$DirectInvestmentTotal, na.rm = TRUE)

#### Quarters ####
#### 2019 ####

map_regions_2019 <- nbu_inward_by_regions_q %>%
  filter(Quarter == "2019 Q4")

map_regions_2019 <- map_regions_2019 %>%
  mutate(Region = str_squish(Region))

map_data19 <- ukraine_map %>%
  left_join(map_regions_2019, by = c("ADM1_EN" = "Region"))
# 
# ggplot(map_data19) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region",
#     subtitle = "Quarter: 2019 Q4",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2020 ####

map_regions_2020 <- nbu_inward_by_regions_q %>%
  filter(Quarter == "2020 Q4")

map_regions_2020 <- map_regions_2020 %>%
  mutate(Region = str_squish(Region))

map_data20 <- ukraine_map %>%
  left_join(map_regions_2020, by = c("ADM1_EN" = "Region"))

# ggplot(map_data20) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region",
#     subtitle = "Quarter: 2020 Q4",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2021 ####

map_regions_2021 <- nbu_inward_by_regions_q %>%
  filter(Quarter == "2021 Q4")

map_data21 <- ukraine_map %>%
  left_join(map_regions_2021, by = c("ADM1_EN" = "Region"))

map_regions_2021 <- map_regions_2021 %>%
  mutate(Region = str_squish(Region))

# ggplot(map_data21) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region",
#     subtitle = "Quarter: 2021 Q4",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2022 ####

map_regions_2022 <- nbu_inward_by_regions_q %>%
  filter(Quarter == "2022 Q4")

map_data22 <- ukraine_map %>%
  left_join(map_regions_2022, by = c("ADM1_EN" = "Region"))

map_regions_2022 <- map_regions_2022 %>%
  mutate(Region = str_squish(Region))

# ggplot(map_data22) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region",
#     subtitle = "Quarter: 2022 Q4",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2023 ####

map_regions_2023 <- nbu_inward_by_regions_q %>%
  filter(Quarter == "2023 Q4")

map_data23 <- ukraine_map %>%
  left_join(map_regions_2023, by = c("ADM1_EN" = "Region"))

map_regions_2023 <- map_regions_2023 %>%
  mutate(Region = str_squish(Region))

# ggplot(map_data23) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region",
#     subtitle = "Quarter: 2023 Q4",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2024 ####

map_regions_2024 <- nbu_inward_by_regions_q %>%
  filter(Quarter == "2024 Q4")

map_data24 <- ukraine_map %>%
  left_join(map_regions_2024, by = c("ADM1_EN" = "Region"))

map_regions_2024 <- map_regions_2024 %>%
  mutate(Region = str_squish(Region))

# ggplot(map_data24) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region",
#     subtitle = "Quarter: 2024 Q4",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2025 ####

map_regions_2025 <- nbu_inward_by_regions_q %>%
  filter(Quarter == "2025 Q4")

map_data25 <- ukraine_map %>%
  left_join(map_regions_2025, by = c("ADM1_EN" = "Region"))

map_regions_2025 <- map_regions_2025 %>%
  mutate(Region = str_squish(Region))

# ggplot(map_data25) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region",
#     subtitle = "Quarter: 2025 Q4",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### Plot without Kyiv ####

#### 2019 ####

map_data_noK19 <- map_data19[!map_data19$ADM1_EN == "Kyiv", ]
map_data_noK19 <- map_data_noK19[!map_data_noK19$ADM1_EN == "Kyivska", ]

fdi_range_noK <- c(-380, 800)

# ggplot(map_data_noK19) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_noK
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excl. Kyiv)",
#     subtitle = "Quarter: 2019 Q4",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2020 ####

map_data_noK20 <- map_data20[!map_data20$ADM1_EN == "Kyiv", ]
map_data_noK20 <- map_data_noK20[!map_data_noK20$ADM1_EN == "Kyivska", ]

# ggplot(map_data_noK20) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_noK
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excl. Kyiv)",
#     subtitle = "Quarter: 2020 Q4",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2021 ####

map_data_noK21 <- map_data21[!map_data21$ADM1_EN == "Kyiv", ]
map_data_noK21 <- map_data_noK21[!map_data_noK21$ADM1_EN == "Kyivska", ]

# ggplot(map_data_noK21) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_noK
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excl. Kyiv)",
#     subtitle = "Quarter: 2021 Q4",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2022 ####

map_data_noK22 <- map_data22[!map_data22$ADM1_EN == "Kyiv", ]
map_data_noK22 <- map_data_noK22[!map_data_noK22$ADM1_EN == "Kyivska", ]

# ggplot(map_data_noK22) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_noK
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excl. Kyiv)",
#     subtitle = "Quarter: 2022 Q4",,
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2023 ####

map_data_noK23 <- map_data23[!map_data23$ADM1_EN == "Kyiv", ]
map_data_noK23 <- map_data_noK23[!map_data_noK23$ADM1_EN == "Kyivska", ]

# ggplot(map_data_noK23) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_noK
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excl. Kyiv)",
#     subtitle = "Quarter: 2023 Q4",,
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2024 ####

map_data_noK24 <- map_data24[!map_data24$ADM1_EN == "Kyiv", ]
map_data_noK24 <- map_data_noK24[!map_data_noK24$ADM1_EN == "Kyivska", ]

# ggplot(map_data_noK24) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_noK
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excl. Kyiv)",
#     subtitle = "Quarter: 2024 Q4",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2025 ####

map_data_noK25 <- map_data25[!map_data25$ADM1_EN == "Kyiv", ]
map_data_noK25 <- map_data_noK25[!map_data_noK25$ADM1_EN == "Kyivska", ]

# ggplot(map_data_noK25) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_noK
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excl. Kyiv)",
#     subtitle = "Quarter: 2025 Q4",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### All years ####

# with Kyiv

map_data_all <- bind_rows(
  map_data19  %>% select(-Quarter) %>% mutate(year = 2019),
  map_data20  %>% select(-Quarter) %>% mutate(year = 2020),
  map_data21 %>% select(-Quarter) %>% mutate(year = 2021),
  map_data22 %>% select(-Quarter) %>% mutate(year = 2022),
  map_data23  %>% select(-Quarter) %>% mutate(year = 2023),
  map_data24  %>% select(-Quarter) %>% mutate(year = 2024),
  map_data25 %>% select(-Quarter) %>% mutate(year = 2025))

# ggplot(map_data_all) +
#     geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
# 
#     scale_fill_viridis_c(
#       option = "turbo",
#       labels = scales::comma,
#       limits = fdi_range,
#       na.value = "grey90"
#     ) +
# 
#     facet_wrap(~ year) +
# 
#     labs(
#       title = "Inward FDI to Ukraine by Region",
#       fill = "FDI (USD)"
#     ) +
# 
#     theme_minimal()

# without Kyiv
map_data_all_noK <- bind_rows(
  map_data19  %>% select(-Quarter) %>% mutate(year = 2019),
  map_data20 %>% select(-Quarter) %>% mutate(year = 2020),
  map_data21 %>% select(-Quarter) %>% mutate(year = 2021),
  map_data22 %>% select(-Quarter) %>% mutate(year = 2022),
  map_data23 %>% select(-Quarter) %>% mutate(year = 2023),
  map_data24 %>% select(-Quarter) %>% mutate(year = 2024),
  map_data25 %>% select(-Quarter) %>% mutate(year = 2025)
) %>%
  filter(!ADM1_EN %in% c("Kyiv", "Kyivska"))

# ggplot(map_data_all_noK) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     limits = fdi_range_noK,
#     na.value = "grey90",
#   ) +
#   
#   facet_wrap(~ year) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excluding Kyiv)",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### Years ####

nbu_inward_by_regions_y <- nbu_inward_by_regions_y %>%
  mutate(Region = recode(Region,
                         "Kyiv oblast" = "Kyivska",
                         "Kyiv" = "Kyiv",
                         "Dnipropetrovsk oblast" = "Dnipropetrovska",
                         "Vinnytsia oblast" = "Vinnytska",
                         "Volyn oblast" = "Volynska",
                         "Donetsk oblast" = "Donetska",
                         "Zhytomyr oblast" = "Zhytomyrska",
                         "Zakarpattia oblast" = "Zakarpatska",
                         "Zaporizhzhia oblast" = "Zaporizka",
                         "Ivano-Frankivsk oblast" = "Ivano-Frankivska",
                         "Kirovohrad oblast" = "Kirovohradska",
                         "Luhansk oblast" = "Luhanska",
                         "Lviv oblast" = "Lvivska",
                         "Mykolaiv oblast" = "Mykolaivska",
                         "Odesa oblast" = "Odeska",
                         "Poltava oblast" = "Poltavska",
                         "Rivne oblast" = "Rivnenska",
                         "Sumy oblast" = "Sumska",
                         "Ternopil oblast" = "Ternopilska",
                         "Kharkiv oblast" = "Kharkivska",
                         "Kherson oblast" = "Khersonska",
                         "Khmelnytskyi oblast" = "Khmelnytska",
                         "Cherkasy oblast" = "Cherkaska",
                         "Chernivtsi oblast" = "Chernivetska",
                         "Chernihiv oblast" = "Chernihivska"
  ))

fdi_range_y <- range(nbu_inward_by_regions_y$DirectInvestmentTotal, na.rm = TRUE)

#### 2015 ####

map_regions_2015 <- nbu_inward_by_regions_y %>%
  filter(Year== "2015")

map_regions_2015 <- map_regions_2015 %>%
  mutate(Region = str_squish(Region))

map_data15 <- ukraine_map %>%
  left_join(map_regions_2015, by = c("ADM1_EN" = "Region"))

# ggplot(map_data15) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region",
#     subtitle = "Year: 2015",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2016 ####

map_regions_2016 <- nbu_inward_by_regions_y %>%
  filter(Year== "2016")

map_regions_2016 <- map_regions_2016 %>%
  mutate(Region = str_squish(Region))

map_data16 <- ukraine_map %>%
  left_join(map_regions_2016, by = c("ADM1_EN" = "Region"))

# ggplot(map_data16) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region",
#     subtitle = "Year: 2016",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2017 ####

map_regions_2017 <- nbu_inward_by_regions_y %>%
  filter(Year== "2017")

map_regions_2017 <- map_regions_2017 %>%
  mutate(Region = str_squish(Region))

map_data17 <- ukraine_map %>%
  left_join(map_regions_2017, by = c("ADM1_EN" = "Region"))

# ggplot(map_data17) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region",
#     subtitle = "Year: 2017",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2018 ####

map_regions_2018 <- nbu_inward_by_regions_y %>%
  filter(Year== "2018")

map_regions_2018 <- map_regions_2018 %>%
  mutate(Region = str_squish(Region))

map_data18 <- ukraine_map %>%
  left_join(map_regions_2018, by = c("ADM1_EN" = "Region"))

# ggplot(map_data18) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region",
#     subtitle = "Year: 2018",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2019 ####

map_regions_2019 <- nbu_inward_by_regions_y %>%
  filter(Year== "2019")

map_regions_2019 <- map_regions_2019 %>%
  mutate(Region = str_squish(Region))

map_data19 <- ukraine_map %>%
  left_join(map_regions_2019, by = c("ADM1_EN" = "Region"))

# ggplot(map_data19) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region",
#     subtitle = "Year: 2019",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2020 ####

map_regions_2020 <- nbu_inward_by_regions_y %>%
  filter(Year== "2020")

map_regions_2020 <- map_regions_2020 %>%
  mutate(Region = str_squish(Region))

map_data20 <- ukraine_map %>%
  left_join(map_regions_2020, by = c("ADM1_EN" = "Region"))

# ggplot(map_data20) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region",
#     subtitle = "Year: 2020",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2021 ####

map_regions_2021 <- nbu_inward_by_regions_y %>%
  filter(Year== "2021")

map_data21 <- ukraine_map %>%
  left_join(map_regions_2021, by = c("ADM1_EN" = "Region"))

map_regions_2021 <- map_regions_2021 %>%
  mutate(Region = str_squish(Region))

# ggplot(map_data21) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region",
#     subtitle = "Year: 2021",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2022 ####

map_regions_2022 <- nbu_inward_by_regions_y %>%
  filter(Year== "2022")

map_data22 <- ukraine_map %>%
  left_join(map_regions_2022, by = c("ADM1_EN" = "Region"))

map_regions_2022 <- map_regions_2022 %>%
  mutate(Region = str_squish(Region))

# ggplot(map_data22) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region",
#     subtitle = "Year: 2022",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2023 ####

map_regions_2023 <- nbu_inward_by_regions_y %>%
  filter(Year== "2023")

map_data23 <- ukraine_map %>%
  left_join(map_regions_2023, by = c("ADM1_EN" = "Region"))

map_regions_2023 <- map_regions_2023 %>%
  mutate(Region = str_squish(Region))

# ggplot(map_data23) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region",
#     subtitle = "Year: 2023",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2024 ####

map_regions_2024 <- nbu_inward_by_regions_y %>%
  filter(Year== "2024")

map_data24 <- ukraine_map %>%
  left_join(map_regions_2024, by = c("ADM1_EN" = "Region"))

map_regions_2024 <- map_regions_2024 %>%
  mutate(Region = str_squish(Region))

# ggplot(map_data24) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region",
#     subtitle = "Year: 2024",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2025 ####

map_regions_2025 <- nbu_inward_by_regions_y %>%
  filter(Year== "2025")

map_regions_2025 <- map_regions_2025 %>%
  mutate(Region = str_squish(Region))

map_data_noK25 <- map_data_noK25 %>%
  mutate(ADM1_EN = str_squish(ADM1_EN))

map_data25 <- ukraine_map %>%
  left_join(map_regions_2025, by = c("ADM1_EN" = "Region"))

# ggplot(map_data25) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region",
#     subtitle = "Year: 2025",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### Plot without Kyiv ####

#### 2015 ####

map_data_noK15 <- map_data15[!map_data15$ADM1_EN == "Kyiv", ]
map_data_noK15 <- map_data_noK15[!map_data_noK15$ADM1_EN == "Kyivska", ]

fdi_range_noK_y <- c(-1200, 1700)

# ggplot(map_data_noK15) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_noK_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excl. Kyiv)",
#     subtitle = "Year: 2015",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2016 ####

map_data_noK16 <- map_data16[!map_data16$ADM1_EN == "Kyiv", ]
map_data_noK16 <- map_data_noK16[!map_data_noK16$ADM1_EN == "Kyivska", ]

# ggplot(map_data_noK16) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_noK_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excl. Kyiv)",
#     subtitle = "Year: 2016",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2017 ####

map_data_noK17 <- map_data17[!map_data17$ADM1_EN == "Kyiv", ]
map_data_noK17 <- map_data_noK17[!map_data_noK17$ADM1_EN == "Kyivska", ]

# ggplot(map_data_noK17) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_noK_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excl. Kyiv)",
#     subtitle = "Year: 2017",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2018 ####

map_data_noK18 <- map_data18[!map_data18$ADM1_EN == "Kyiv", ]
map_data_noK18 <- map_data_noK18[!map_data_noK18$ADM1_EN == "Kyivska", ]

# ggplot(map_data_noK18) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_noK_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excl. Kyiv)",
#     subtitle = "Year: 2018",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2019 ####

map_data_noK19 <- map_data19[!map_data19$ADM1_EN == "Kyiv", ]
map_data_noK19 <- map_data_noK19[!map_data_noK19$ADM1_EN == "Kyivska", ]

# ggplot(map_data_noK19) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_noK_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excl. Kyiv)",
#     subtitle = "Year: 2019",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2020 ####

map_data_noK20 <- map_data20[!map_data20$ADM1_EN == "Kyiv", ]
map_data_noK20 <- map_data_noK20[!map_data_noK20$ADM1_EN == "Kyivska", ]

# ggplot(map_data_noK20) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_noK_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excl. Kyiv)",
#     subtitle = "Year: 2020",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2021 ####

map_data_noK21 <- map_data21[!map_data21$ADM1_EN == "Kyiv", ]
map_data_noK21 <- map_data_noK21[!map_data_noK21$ADM1_EN == "Kyivska", ]

# ggplot(map_data_noK21) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_noK_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excl. Kyiv)",
#     subtitle = "Year: 2021",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2022 ####

map_data_noK22 <- map_data22[!map_data22$ADM1_EN == "Kyiv", ]
map_data_noK22 <- map_data_noK22[!map_data_noK22$ADM1_EN == "Kyivska", ]

# ggplot(map_data_noK22) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_noK_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excl. Kyiv)",
#     subtitle = "Year: 2022",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2023 ####

map_data_noK23 <- map_data23[!map_data23$ADM1_EN == "Kyiv", ]
map_data_noK23 <- map_data_noK23[!map_data_noK23$ADM1_EN == "Kyivska", ]

# ggplot(map_data_noK23) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_noK_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excl. Kyiv)",
#     subtitle = "Year: 2023",,
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2024 ####

map_data_noK24 <- map_data24[!map_data24$ADM1_EN == "Kyiv", ]
map_data_noK24 <- map_data_noK24[!map_data_noK24$ADM1_EN == "Kyivska", ]

# ggplot(map_data_noK24) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_noK_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excl. Kyiv)",
#     subtitle = "Year: 2024",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### 2025 ####

map_data_noK25 <- map_data25[!map_data25$ADM1_EN == "Kyiv", ]
map_data_noK25 <- map_data_noK25[!map_data_noK25$ADM1_EN == "Kyivska", ]

# ggplot(map_data_noK25) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "mako",
#     labels = scales::comma,
#     na.value = "grey90",
#     limits = fdi_range_noK_y
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excl. Kyiv)",
#     subtitle = "Year: 2025",
#     fill = "FDI (USD)"
#   ) +
#   
#   theme_minimal()

#### All years ####

# with Kyiv

map_data_all <- bind_rows(
  map_data15  %>% mutate(Year = 2015),
  map_data16  %>% mutate(Year = 2016),
  map_data17  %>% mutate(Year = 2017),
  map_data18  %>% mutate(Year = 2018),
  map_data19  %>% mutate(Year = 2019),
  map_data20  %>% mutate(Year = 2020),
  map_data21  %>% mutate(Year = 2021),
  map_data22  %>% mutate(Year = 2022),
  map_data23  %>% mutate(Year = 2023),
  map_data24  %>% mutate(Year = 2024),
  map_data25  %>% mutate(Year = 2025))


shade_years <- data.frame(
  Year = c(2022, 2023, 2024, 2025)
)

# InwardFDI <- ggplot(map_data_all) +
#   geom_rect(
#     data = shade_years,
#     xmin = -Inf, xmax = Inf,
#     ymin = -Inf, ymax = Inf,
#     inherit.aes = FALSE,
#     fill = "grey90",
#     alpha = 0.6
#   ) +
# 
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
# 
#   scale_fill_viridis_c(
#     option = "turbo",
#     labels = scales::comma,
#     limits = fdi_range_y,
#     na.value = "grey90"
#   ) +
# 
#   facet_wrap(~ Year) +
# 
#   labs(
#     title = "Inward FDI to Ukraine by Region",
#     fill = "FDI (USD)",
#     subtitle = "Shaded panels correspond to war period"
#   ) +
# 
#   theme_minimal()+
#   theme(
#     axis.text = element_blank(),
#     axis.ticks = element_blank(),
#     axis.title = element_blank(),
#     strip.text = element_text(face = "bold")
#   ) +
#   theme(text = element_text(family = "cm"),
# 
#         plot.title = element_text(size = 26, face = "bold"),
#         plot.subtitle = element_text(size = 20),
# 
#         legend.text = element_text(size = 18),
#         legend.title = element_text(size = 17),
#         strip.text = element_text(size = 18, face = "bold"),
#         legend.position = "right"
#   )
# 
# ggsave(
#   filename = "Inward FDI to Ukraine by Region.png",
#   plot = InwardFDI,
#   dpi = 300,
#   width = 8,
#   height = 6
# )

# without Kyiv
map_data_all_noK <- bind_rows(
  map_data15  %>% mutate(Year = 2015),
  map_data16  %>% mutate(Year = 2016),
  map_data17  %>% mutate(Year = 2017),
  map_data18  %>% mutate(Year = 2018),
  map_data19  %>% mutate(Year = 2019),
  map_data20  %>% mutate(Year = 2020),
  map_data21  %>% mutate(Year = 2021),
  map_data22 %>% mutate(Year = 2022),
  map_data23 %>% mutate(Year = 2023),
  map_data24 %>% mutate(Year = 2024),
  map_data25 %>% mutate(Year = 2025)
) %>%
  filter(!ADM1_EN %in% c("Kyiv", "Kyivska"))

# InwardFDInoK <- ggplot(map_data_all_noK) +
#   geom_rect(
#     data = shade_years,
#     xmin = -Inf, xmax = Inf,
#     ymin = -Inf, ymax = Inf,
#     inherit.aes = FALSE,
#     fill = "grey90",
#     alpha = 0.6
#   ) +
#   geom_sf(aes(fill = DirectInvestmentTotal), color = "white") +
#   
#   scale_fill_viridis_c(
#     option = "turbo",
#     labels = scales::comma,
#     limits = fdi_range_noK_y,
#     na.value = "grey90"
#   ) +
#   
#   facet_wrap(~ Year) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Region (excl. Kyiv)",
#     fill = "FDI (USD)",
#     subtitle = "Shaded panels correspond to war period"
#   ) +
#   
#   theme_minimal(base_family = "cm") +   # ✅ FIX HERE
#   
#   theme(
#     axis.text = element_blank(),
#     axis.ticks = element_blank(),
#     axis.title = element_blank(),
#     
#     plot.title = element_text(size = 26, face = "bold"),
#     plot.subtitle = element_text(size = 20),
#     
#     legend.text = element_text(size = 18),
#     legend.title = element_text(size = 17),
#     
#     strip.text = element_text(size = 18, face = "bold"),
#     legend.position = "right"
#   )

# ggsave(
#   filename = "Inward FDI to Ukraine by Region (excl. Kyiv).png",
#   plot = InwardFDInoK,
#   dpi = 300,
#   width = 8,
#   height = 6
#   )

#### GDP Data ####

gdp <- read.csv("C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/WBG/GDPWorldWBG.csv", check.names = FALSE, sep = ";")

gdp <- gdp[, names(gdp) != ""]

gdp <- gdp %>%
  select(where(~ !all(is.na(.)))) %>%
  rename_with(~ sub("^X", "", .)) %>%
  mutate(across(everything(), as.character)) %>%
  mutate(across(everything(), ~ na_if(., ""))) %>%
  pivot_longer(
    cols = matches("^\\d{4}$"),
    names_to = "Year",
    values_to = "GDP"
  ) %>%
  mutate(
    Year = as.numeric(Year),
    GDP  = as.numeric(GDP)
  )

names(gdp)[names(gdp) == "Country Name"] <- "Investor"
plot_data_y_noRT$Year <- as.numeric(plot_data_y_noRT$Year)

gdp_top <- gdp %>%
  filter(`Investor` %in% c("Hungary", "Luxembourg",
                             "Sweden", "Turkiye", "France", "Poland", 
                         "United Kingdom", "Germany",
                         "United States", 
                         "Russian Federation"))


gdp_top <- gdp_top %>%
  filter(Year >= 2015 & Year <= 2024)

gdp_top <- gdp_top %>% 
  mutate(GDP = GDP/1000000)

plot_data_y_noRT <- plot_data_y_noRT %>%
  mutate(Investor = recode(Investor,
                         "United Kingdom of Great Britain and Northern Ireland" = "United Kingdom",
                         "United States of America" = "United States",
                         "Turkey" = "Turkiye",
  ))

gdp_fdi <- gdp_fdi %>%
  filter(Year >= 2015 & Year <= 2024)

gdp_fdi <- plot_data_y_noRT %>%
  left_join(gdp_top, by = c("Investor", "Year")) %>%
  mutate(FDIshare = DirectInvestmentTotal/GDP)

gdp_fdi <- gdp_fdi %>%
  filter(`Investor` %in% c("Hungary", "Luxembourg",
                           "Sweden", "Turkiye", "France", "Poland", 
                           "United Kingdom", "Germany",
                           "United States", 
                           "Russian Federation"))


# Plot all years
# ggplot(gdp_fdi, aes(x = FDIshare, fill = Investor)) +
#   geom_histogram(
#     bins = 30,
#     alpha = 0.5,
#     position = "identity"
#   ) +
#   scale_x_continuous(
#     labels = percent_format(accuracy = 0.1)
#   ) +
# 
#   labs(
#     title = "Distribution of FDI Relative to Investor GDP (2015–2025)",
#     x = "FDI as % of GDP",
#     y = "Frequency",
#     fill = "Investor Country"
#   ) +
#   theme_minimal(base_size = 13) +
#   theme(
#     plot.title = element_text(face = "bold"),
#     legend.position = "bottom"
#   )

# Plot pre 2022 and 2022-2025 
# ggplot(gdp_fdi %>%
#          mutate(period = ifelse(Year < 2022, "Pre-2022", "2022–2025")),
#        aes(x = FDIshare, fill = Investor)) +
#   geom_histogram(bins = 30, alpha = 0.5, position = "identity") +
#   facet_wrap(~period) +
#   scale_x_continuous(labels = percent_format(accuracy = 0.1)) +
#   theme_minimal()

# graph lines 

# FDIGDP <- ggplot(
#   data = gdp_fdi,
#   aes(
#     x = Year,                    
#     y = FDIshare,
#     group = Investor,
#     colour = Investor
#   )
# ) +
#   geom_line(linewidth = 0.8) +
# 
#   geom_vline(
#     xintercept = 2022,
#     color = "red",
#     linetype = "dashed",
#     linewidth = 0.6
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Investor Country (Relative to Investor GDP)",
#     x = "Year",
#     y = "FDI / GDP",
#     color = "Investor Country"
#   ) +
#   
#   scale_y_continuous(labels = scales::percent) +
#   
#   scale_x_continuous(
#     breaks = seq(min(gdp_fdi$Year), max(gdp_fdi$Year), by = 1)
#   ) +
#   
#   theme_minimal(base_family = "cm") +
#   
#   theme(
#     plot.title = element_text(size = 30, face = "bold"),
#     legend.text = element_text(size = 24),
#     legend.title = element_text(size = 26),
#     axis.title = element_text(size = 20),
#     axis.text = element_text(size = 20)
#   )

# ggsave(
#   filename = "Inward FDI to Ukraine by Investor Country (Relative to Investor GDP).png",
#   plot = FDIGDP,
#   dpi = 300,
#   width = 8,
#   height = 6
# )


# remove Luxembourg

gdp_fdi_noLU <- gdp_fdi %>%
  filter(`Investor` %in% c("Hungary",
                           "Sweden", "Turkiye", "France", "Poland", 
                           "United Kingdom", "Germany",
                           "United States", 
                           "Russian Federation"))

# FDIGDPnoLU <- ggplot(
#   data = gdp_fdi_noLU,
#   aes(
#     x = Year,                    
#     y = FDIshare,
#     group = Investor,
#     colour = Investor
#   )
# ) +
#   geom_line(linewidth = 0.8) +
#   
#   geom_vline(
#     xintercept = 2022,
#     color = "red",
#     linetype = "dashed",
#     linewidth = 0.6
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Investor Country (Relative to Investor GDP, excl. Luxembourg)",
#     x = "Year",
#     y = "FDI / GDP",
#     color = "Investor Country"
#   ) +
#   
#   scale_y_continuous(labels = scales::percent) +
#   
#   scale_x_continuous(
#     breaks = seq(min(gdp_fdi$Year), max(gdp_fdi$Year), by = 1)
#   ) +
#   
#   theme_minimal(base_family = "cm") +
#   
#   theme(
#     plot.title = element_text(size = 30, face = "bold"),
#     legend.text = element_text(size = 24),
#     legend.title = element_text(size = 26),
#     axis.title = element_text(size = 20),
#     axis.text = element_text(size = 20)
#   )
# 
# ggsave(
#   filename = "Inward FDI to Ukraine by Investor Country (Relative to Investor GDP, excl. Luxembourg).png",
#   plot = FDIGDPnoLU,
#   dpi = 300,
#   width = 8,
#   height = 6
# )

#### Inward FDI by sector ####
#### Years ####

# Identify top 10 sectors over full period
top_sectors_y <- nbu_inward_by_sector_y %>%
  group_by(Sector) %>%
  summarise(DirectInvestmentTotal = sum(DirectInvestmentTotal, na.rm = TRUE)) %>%
  arrange(desc(DirectInvestmentTotal)) %>%
  slice(1:10) %>%
  pull(Sector)

# Filter data
plot_sector_y <- nbu_inward_by_sector_y %>%
  filter(Sector %in% top_sectors_y)

plot_sector_y <- plot_sector_y %>%
  filter(
    !Sector %in% c(
      "Manufacturing of food products, beverages and tobacco products",
      "Manufacture of rubber and plastics products, and other non-metallic mineral products"
    )
  )

plot_sector_y <- plot_sector_y %>%
  mutate(Year = as.numeric(Year))


# line <-ggplot(
#   data = plot_sector_y,
#   aes(
#     x = Year,
#     y = DirectInvestmentTotal,
#     group = Sector,
#     colour = str_wrap(Sector, 30)
#   )
# ) +
#   geom_line(linewidth = 0.8) +
# 
#   geom_vline(
#     xintercept = 2022,
#     color = "red",
#     linetype = "dashed",
#     linewidth = 1
#   ) +
#   
#   labs(
#     title = "Inward FDI to Ukraine by Sector (Annually)",
#     x = "Year",
#     y = "Direct investment total (in million USD)",
#     color = "Sector"
#   ) +
#   
#   scale_x_continuous(
#     breaks = seq(
#       min(plot_sector_y$Year),
#       max(plot_sector_y$Year),
#       by = 1
#     )
#   ) +
#   
#   theme_minimal(base_family = "cm", base_size = 18) +
#   
#   theme(
#     plot.title = element_text(size = 30, face = "bold"),
#     legend.position = "right",
#     legend.text = element_text(size = 24, lineheight = 0.4),
#     legend.title = element_text(size = 26, face = "bold"),
#     legend.key.size = unit(0.9, "cm"),
#     legend.spacing.y = unit(0.6, "cm"),
#     axis.text.x = element_text(size = 22),
#     axis.text.y = element_text(
#       size = 22,
#       lineheight = 0.4
#     ),
#   
#     panel.grid.major.y = element_line(color = "grey85", linewidth = 0.3),
#     panel.grid.major.x = element_line(color = "grey85", linewidth = 0.3),
#     
#     panel.grid.minor = element_blank()
#   )
# 
# ggsave(
#   filename = "Inward FDI to Ukraine by Sector (Annually).png",
#   plot = line,
#   dpi = 300,
#   width = 8,
#   height = 6
# )

plot_sector_sum <- plot_sector_y %>%
  group_by(Sector) %>%
  summarise(
    DirectInvestmentTotal = sum(DirectInvestmentTotal, na.rm = TRUE),
    .groups = "drop"
  )

# barchart <- ggplot(
#   plot_sector_sum,
#   aes(
#     x = DirectInvestmentTotal,
#     y = reorder(str_wrap(Sector, 30), DirectInvestmentTotal),
#     fill = str_wrap(Sector, 30)
#   )
# ) +
#   geom_col() +
#   labs(
#     title = "Total Inward FDI to Ukraine by Sector (2015–2025)",
#     x = "Direct investment total (in million USD)",
#     y = "Sector"
#   ) +
#   scale_x_continuous(labels = comma) +
#   theme_minimal(base_family = "cm", base_size = 18) +
#   theme(
#     plot.title = element_text(face = "bold"),
#     legend.position = "none"
#   )
# 
# ggsave(
#   filename = "Total Inward FDI to Ukraine by Sector (2015–2025).png",
#   plot = barchart,
#   dpi = 300,
#   width = 8,
#   height = 6
# )

plot_sector_period <- nbu_inward_by_sector_y %>%
  filter(Sector %in% top_sectors_y) %>%
  mutate(period = ifelse(Year < 2021, "Pre-2022", "2022–2025")) %>%
  group_by(period, Sector) %>%
  summarise(
    DirectInvestmentTotal = sum(DirectInvestmentTotal, na.rm = TRUE),
    .groups = "drop"
  )

max_val <- max(plot_sector_period$DirectInvestmentTotal, na.rm = TRUE)

plot_sector_period <- plot_sector_period %>%
  mutate(period = factor(period, levels = c("Pre-2022", "2022–2025")))

# barchart2 <- ggplot(
#   plot_sector_period,
#   aes(
#     x = DirectInvestmentTotal,
#     y = reorder(str_wrap(Sector, 25), DirectInvestmentTotal),
#     fill = str_wrap(Sector, 25)
#   )
# ) +
#   geom_col() +
# 
#   facet_wrap(~period, ncol = 2, scales = "free_y",
#              labeller = labeller(period = c(pre = "Pre–2022",
#                  post = "2022–2025"))
#              ) +
# 
#   scale_x_continuous(
#     labels = comma,
#     expand = expansion(mult = c(0, 0.05))
#   ) +
# 
#   coord_cartesian(clip = "on") +
# 
#   labs(
#     #title = "Total Inward FDI to Ukraine by Sector: Pre- and Post-2022",
#     x = "Direct investment total (in million USD)",
#     y = "Sector"
#   ) +
# 
#   theme_minimal(base_family = "cm", base_size = 35) +
# 
#   theme(
#       #plot.title = element_text(size = 30, face = "bold"),
#       legend.position = "none",
# 
#       axis.text.x = element_text(size = 38),
# 
#        axis.text.y = element_text(
#         size = 38,
#         lineheight = 0.3
#       ),
# 
#     panel.grid.major = element_line(color = "grey85", linewidth = 0.3),
#     panel.grid.minor = element_blank(),
# 
#     strip.text = element_text(size = 48, face = "bold")
#   )
# 
# ggsave(
#   filename = "Total Inward FDI to Ukraine by Sector (pre and during war).png",
#   plot = barchart2,
#   dpi = 300,
#   width = 9,
#   height = 7
# )

# Histogram FDI by sector 2015-2025 (annually)
# ggplot(
#   plot_sector_y %>%
#     mutate(period = ifelse(Year < 2022, "Pre-2022", "2022–2025")),
#   aes(
#     x = DirectInvestmentTotal,
#     fill = str_wrap(Sector, 30)
#   )
# ) +
#   geom_histogram(
#     bins = 20,
#     alpha = 0.5,
#     position = "identity"
#   ) +
#   facet_wrap(~period, ncol = 2) +
#   scale_x_continuous(labels = comma) +
#   labs(
#     title = "Distribution of Sectoral FDI by Period",
#     x = "Direct investment total (in million USD)",
#     y = "Frequency",
#     fill = "Sector"
#   ) +
#   theme_minimal(base_size = 13) +
#   theme(
#     plot.title = element_text(face = "bold"),
#     legend.position = "bottom",
#     legend.text = element_text(size = 8),
#     legend.title = element_text(size = 9),
#     legend.key.size = unit(0.9, "cm")
#   )

#### IATI aid data ####

iati <- read_xlsx("C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/IATI/CountryDevFinData.xlsx")

iati <- iati[iati$ProviderOrganisationType== "10 - Government", ]

iati <- iati %>%
  mutate(
    Budget = `Value (USD) (Budget)` / 1000000,
    Disbursement = `Value (USD) (Disbursement, Expenditure)` / 1000000
  )

iati_sum <- iati %>% 
  group_by(Year) %>%
  summarise(
    Budget_total = sum(`Budget`, na.rm = TRUE),
    Disbursement_total = sum(`Disbursement`, na.rm = TRUE),
    Total = Budget_total + Disbursement_total,
    .groups = "drop"
  )

iati_sum <- iati_sum %>%
  mutate(
    Total = comma(Total),
    Budget_total = comma(Budget_total),
    Disbursement_total = comma(Disbursement_total)
  )

iati_sum <- iati_sum %>%
  mutate(Year = as.numeric(Year),
         Total = as.numeric(gsub(",", "", Total))
  )

aidiati <- ggplot(
  data = iati_sum, 
  aes(
    x = Year, 
    y = Total
  )
) +
  geom_line(aes(group = 1)) +
  geom_point(size = 2) +
  
  labs(
    title = "Aid (Budget and Disbursement, Expenditure) Data 2002–2026 from IATI",
    x = "Year",
    y = "Aid (in million USD)"
  ) +
  scale_y_continuous(labels = scales::comma) +
  scale_x_continuous(
    breaks = seq(
      min(iati_sum$Year),
      max(iati_sum$Year),
      by = 2
    )
  ) +
  theme_minimal(base_family = "cm") +
  theme(
    plot.title = element_text(size = 18, face = "bold"),
    axis.title = element_text(size = 16),
    axis.text = element_text(size = 16)
  )

ggsave(
  filename = "Aid (Budget and Disbursement, Expenditure) Data 2002–2026 from IATI.png",
  plot = aidiati,
  dpi = 300,
  width = 5,
  height = 3
)

############
# NTL data #
############

bearer <- get_nasa_token(username = "theresawiedmann", password = "Pliezhausen72124!")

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

#### FDI Data set construction from ORBIS ####
setwd("C:/Users/wiedmann4/Dropbox/Ukraine Investment/")
orbis <- read.csv("C:/Users/wiedmann4/Dropbox/Ukraine Investment/Data/Orbis/Shareholder_UA.csv", sep=";")


orbis <- orbis %>%
  mutate(
    Shareholder_Direct_Pct_num = case_when(
      # Threshold values: take numeric part after ">"
      grepl("^>", Shareholder_Direct_Pct) ~
        as.numeric(gsub("[^0-9\\.]", "", Shareholder_Direct_Pct)),
      
      # Plain numbers (including comma decimals)
      grepl("^[0-9]+([,\\.][0-9]+)?$", Shareholder_Direct_Pct) ~
        as.numeric(gsub(",", ".", Shareholder_Direct_Pct)),
      
      # Everything else (MO, NG, WO, ADV, -, empty)
      TRUE ~ NA_real_
    )
  )

orbis <- orbis %>%
  select(-Shareholder_Direct_Pct) %>%
  rename(Shareholder_Direct_Pct = Shareholder_Direct_Pct_num)


orbis = subset(orbis, select = c(bvdid,contact_ctryiso,Shareholder_name,Shareholder_BvD_ID_Number,
                                 Shareholder_Country_ISOCode,Shareholder_City,Shareholder_Direct_Pct,
                                 Shareholder_total_Pct,NAME_INTERNAT,ADDR_INTERNAT,ADDR2_INTERNAT,
                                 POSTCODE,CITY_INTERNAT,COUNTRY,LATITUDE,LONGITUDE))

# Identify inward FDI at the shareholder–firm level (not firm-level FDI, it is link-level FDI)
inward_links <- orbis %>%
  mutate(
    inward_fdi_link = ifelse(
      !is.na(Shareholder_Direct_Pct) &
        Shareholder_Direct_Pct >= 10 &
        Shareholder_Country_ISOCode != contact_ctryiso, 
      1, 0
    )
  )


# Collapse to firm level
inward_fdi_firms <- inward_links %>%
  group_by(contact_ctryiso, bvdid) %>% # firm_id = BvD ID
  summarise(
    inward_fdi = max(inward_fdi_link, na.rm = TRUE),
    max_foreign_share = ifelse(
      any(Shareholder_Country_ISOCode != contact_ctryiso & !is.na(Shareholder_Direct_Pct)),
      max(Shareholder_Direct_Pct[Shareholder_Country_ISOCode != contact_ctryiso], na.rm = TRUE),
      NA_real_
    ),
    foreign_owner_count = sum(inward_fdi_link, na.rm = TRUE),
    .groups = "drop"
  )
