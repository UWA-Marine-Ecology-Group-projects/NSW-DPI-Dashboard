library(shiny)
library(bslib)
library(leaflet)
# library(leafgl)
library(ggplot2)
library(dplyr)
library(bsicons)
library(sf)
library(shinycssloaders)
library(scales)
library(tidytext)
library(plotly)

source("R/helpers.R")          # defines filter_by_park(), ensure_sf_ll(), base_map(), etc.
source("R/mod_park_summary.R") # defines mod_park_summary_ui/server (contains session$onFlushed INSIDE)
source("R/theme.R")

# Load data -----
load("app_data/nsw_bruv_data.Rdata") # BRUVS
load("app_data/nsw_rls_data.Rdata")  # Dive (RLS and ATRC), made in dev/01_Download and format data for app/RLS/

# Calculate average latitude for main map ----
min_lat <- min(nsw_bruv_data$bruv_metadata$latitude_dd)
max_lat <- max(nsw_bruv_data$bruv_metadata$latitude_dd)

mean_lat <- (min_lat + max_lat)/2

# # Spatial files for maps ----
commonwealth.mp <- readRDS("app_data/spatial/commonwealth.mp.RDS") %>%
  st_as_sf() 

state_mp <- readRDS("app_data/spatial/sa_state_mp.RDS")

# # Pallettes for maps ----
state_pal <- colorFactor(c("#FFC2C1", # "Sanctuary Zone"
                           "#C2FCFF", # "General Use Zone"
                           "#FFFFBD", # "Habitat Protection Zone"
                           "#7ECE6F", #"Aquatic Reserve" 
                           "#0012FF"  #"Special Purpose Zone"   
  
  
  
  
  # "#f18080", # Restricted Access Zone (RAZ)
  #                          "#69a802", # Sanctuary Zone (SZ)
  #                          "#799CD2", # Habitat Protection (HPZ)
  #                          "#BED4EE" # General Managed Use Zone (GMUZ)
), state_mp$zone_type)
# 
unique(state_mp$zone_type)
# 
commonwealth.pal <- colorFactor(c("#f6c1d9", # Sanctuary
                                  "#7bbc63", # National Park
                                  "#fdb930", # Recreational Use
                                  "#fff7a3", # Habitat Protection
                                  '#b9e6fb', # Multiple Use
                                  '#ccc1d6'# Special Purpose
), commonwealth.mp$zone)


# These are used to build the metric UI plots -----
metric_defs <- c(
  cti           = "Community temperature index (CTI)",
  species_richness      = "Species richness",
  total_abundance = "Total abundance",
  alt   = "Abundance of large teleosts",
  blt   = "Biomass of large teleosts (BLT)",
  species = "Choose a species",
  b20 = "Biomass of teleosts ≥ 20 cm",
  b30 = "Biomass of teleosts ≥ 30 cm",
  a20 = "Abundance of teleosts ≥ 20 cm",
  a30 = "Abundance of teleosts ≥ 30 cm",
  elasmobranch_abundance = "Abundance of elasmobranchs (sharks and rays)",
  wrasse_abundance = "Abundance of wrasses",
  sparid_abundance = "Abundance of sparids",
  morwong_abundance = "Abundance of morwongs"
)

metric_y_lab <- list(
  species_richness      = "Average no. species",
  total_abundance = "Average no. individuals",
  cti           = "Community temperature index (°C)",
  alt = "Average no. individuals",
  blt   = "Biomass (kg)",
  species = "Average no. individuals",
  b20 = "Biomass (kg)",
  b30 = "Biomass (kg)",
  a20 = "Average no. individuals",
  a30 = "Average no. individuals",
  elasmobranch_abundance = "Average no. individuals",
  wrasse_abundance = "Average no. individuals",
  sparid_abundance = "Average no. individuals",
  morwong_abundance = "Average no. individuals"
)

# Deploy app ----
# renv::status()
# renv::snapshot(prompt = FALSE)
# 
# rsconnect::appDependencies()
