library(shiny)
library(bslib)
library(leaflet)
library(ggplot2)
library(dplyr)
library(bsicons)
library(sf)
library(shinycssloaders)
library(scales)
library(plotly)

source("R/theme.R")     # DPIRD colours, Fished / No-Take colours, plot theme
source("R/helpers.R")   # log axis, loading spinner
source("R/icons.R")     # DPIRD-style value box icons
source("R/metric_ui.R") # metric table, output ids and the metric panel UI

# Load data -----
load("app_data/nsw_bruv_data.Rdata") # BRUVS
load("app_data/nsw_rls_data.Rdata")  # Dive (RLS and ATRC), made in dev/01_Download and format data for app/RLS/

# Overview page numbers (BRUVS and Dive) ----
ov_bruv <- nsw_bruv_data$overview_stats[1, ]
ov_dive <- nsw_rls_data$overview_stats[1, ]

# Number of species observed (made by the metric scripts as species_observed).
# A genus-only record (e.g. "Pseudocaranx spp") only counts if no species of
# that genus was recorded.
count_species <- function(x) {
  if (is.null(x) || nrow(x) == 0) return(NA_integer_)
  x %>%
    dplyr::distinct(family, genus, species) %>%
    dplyr::mutate(genus_only = is.na(species) | species %in% c("spp", "spp.", "sp", "sp.")) %>%
    dplyr::group_by(family, genus) %>%
    dplyr::filter(!(genus_only & any(!genus_only))) %>%
    dplyr::ungroup() %>%
    nrow()
}

ov_species_bruv <- count_species(nsw_bruv_data$species_observed)
ov_species_dive <- count_species(nsw_rls_data$species_observed)
ov_species_all  <- count_species(dplyr::bind_rows(nsw_bruv_data$species_observed, nsw_rls_data$species_observed))

fmt_count <- function(x) if (is.na(x)) "–" else scales::comma(x)

# Centre of the maps ----
mean_lat <- mean(range(nsw_bruv_data$bruv_metadata$latitude_dd))

# Marine park layers for maps ----
# Simplified (faster) versions made by dev/simplify_marine_parks.R
commonwealth.mp <- readRDS("app_data/spatial/commonwealth_mp_simplified.RDS") %>% st_as_sf()
state_mp        <- readRDS("app_data/spatial/nsw_state_mp_simplified.RDS")

# Zone colours, named by zone so each zone always gets its own colour
state_zone_cols <- c(
  "Sanctuary Zone"          = "#FFC2C1",
  "General Use Zone"        = "#C2FCFF",
  "Habitat Protection Zone" = "#FFFFBD",
  "Aquatic Reserve"         = "#7ECE6F",
  "Special Purpose Zone"    = "#0012FF"
)
state_pal <- colorFactor(unname(state_zone_cols), levels = names(state_zone_cols), ordered = TRUE)

commonwealth_zone_cols <- c(
  "National Park (no-take)" = "#7bbc63",
  "Habitat Protection"      = "#fff7a3",
  "Multiple Use"            = "#b9e6fb",
  "Special Purpose"         = "#ccc1d6"
)
commonwealth.pal <- colorFactor(unname(commonwealth_zone_cols), levels = names(commonwealth_zone_cols), ordered = TRUE)
