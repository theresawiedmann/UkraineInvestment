# ==================================================
# Master script
# Ukraine Project
# ==================================================

# Clear workspace
rm(list = ls())


# Load packages

#install.packages("blackmarbler")
#library(blackmarbler)
library(sf)
library(rnaturalearth)
library(geodata)
library(raster)
library(ggplot2)
library(readr)
#library(tidyterra)
library(terra)
library(httr)
library(httr2)
library(jsonlite)
library(exactextractr)
library(tidyverse)
library(dplyr)
library(purrr)
library(countrycode)
library(countries)
library(ggrepel)
library(tidyr)
library(stringr)
library(data.table)
library(xtable)
library(readxl)
library(stringr)
library(scales)
library(zoo)
library(pak)
library(gt)
library(fixest)
library(gtsummary)
library(ggplotify)
library(patchwork)
library(modelsummary)
library(webshot2)
library(showtext)
font_add_google("Crimson Text", "cm")
showtext_auto()

# Data preparation
source("R/NTL.R")
source("R/Ukraine.R")

# Analysis 
source("R/regressions.R")

# Figures and tables