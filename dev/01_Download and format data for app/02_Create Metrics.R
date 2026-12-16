# Load libraries
library(CheckEM)
library(dplyr)
library(stringr)
library(tidyr)
library(here)
library(sf)
library(vegan)

common_names <- CheckEM::australia_life_history %>%
  select(family, genus, species, australian_common_name)

# TODO - should Pseudocaranx georgianus be spp in everything?

# Read in data ----
bruv_metadata <- readRDS("data/raw/bruv_metadata_nsw.rds") %>%
  dplyr::select(campaignid, sample, everything()) %>%
  dplyr::mutate(year = str_sub(date_time, 1, 4)) %>%
  dplyr::mutate(date = as.Date(date_time)) %>%
  dplyr::mutate(month = str_sub(date_time, 6, 7)) %>%
  dplyr::filter(!month %in% c("01", "02", "12")) %>% # Remove summer
  glimpse

unique(bruv_metadata$campaignid) %>% sort()

campaigns <- bruv_metadata %>% distinct(campaignid, bioregion) 

compare_years <- bruv_metadata %>%
  distinct(campaignid, year) %>%
  mutate(campaign_year = str_sub(campaignid, 1, 4)) %>%
  dplyr::filter(!campaign_year == year)
 
# 2022_PSGLMP_stereoBRUVs - has drops in 2016?
# TODO ask Nathan/Matt1

unique(compare_years$campaign_year)

unique(bruv_metadata$month) %>% sort()

campaign_lookup <- bruv_metadata %>%
  dplyr::select(campaignid, sample, date_time, date) %>%
  sf::st_drop_geometry() %>%
  dplyr::arrange(campaignid, date) %>%
  dplyr::group_by(campaignid) %>%
  dplyr::mutate(
    days_since_previous = as.numeric(date - dplyr::lag(date)),
    new_event = is.na(days_since_previous) | days_since_previous > 14,
    event_number = cumsum(new_event)
  ) %>%
  dplyr::group_by(campaignid, event_number) %>%
  dplyr::mutate(
    start_date = min(date),
    new_campaignid = paste0(campaignid, "_", format(start_date, "%Y%m%d"))
  ) %>%
  dplyr::ungroup() %>%
  dplyr::select(campaignid, date, event_number, start_date, new_campaignid) %>%
  dplyr::mutate(start_month = str_sub(start_date, 1, 7)) %>%
  dplyr::mutate(year = str_sub(date, 1, 4)) %>%
  dplyr::distinct()

unique(bruv_metadata$campaignid)

write.csv(bruv_metadata %>% distinct(campaignid) %>% arrange(campaignid), "nsw_campaigns.csv")

unique(campaign_lookup$new_campaignid) # 88 unique

# THIS is too many plots for each campaign
bruv_metadata %>% 
  left_join(campaign_lookup) %>%
  distinct(bioregion, new_campaignid) %>%
  group_by(bioregion) %>%
  count()

bruv_metadata %>% 
  distinct(bioregion, year) %>%
  group_by(bioregion) %>%
  count()

# Create bioregion lookup ----
bioregions_shp <- sf::st_read("data/spatial/Marine_Bioregions.shp") %>% clean_names()

bioregions_shp <- st_transform(bioregions_shp, 4326)

bioregions <- bruv_metadata %>%
  select(sample_url, bioregion, status) %>%
  sf::st_drop_geometry()

# Create state marineparks ----
# TODO move this somewhere else

# state_shp <- sf::st_read("data/spatial/Collaborative_Australian_Protected_Areas_Database_(CAPAD)_2024_-_Marine.shp") %>%
#   clean_names() %>%
#   dplyr::filter(state %in% "NSW") %>%
#   dplyr::select(name, type, iucn, state, comments) %>%
#   mutate(
#     zone_type = str_extract(
#       comments,
#       regex(
#         "Habitat Protection Zone|Special Purpose Zone|Sanctuary Zone|General Use Zone|Aquatic Reserve",
#         ignore_case = FALSE
#       )
#     )
#   )
# 
# state_mp <- saveRDS(state_shp, "data/spatial/nsw_state_mp.RDS")

# Get list of fish/shark/rays species ----
fishes <- CheckEM::australia_life_history %>%
  dplyr::filter(class %in% c("Actinopterygii", "Elasmobranchii")) %>%
  dplyr::select(family, genus, species, rls_thermal_niche, australian_common_name)

unique(fishes$class)

bruv_count <- readRDS("data/raw/bruv_count_nsw.rds") %>%
  dplyr::mutate(species = if_else(genus %in% "Pseudocaranx", "georgianus", species)) %>%
  semi_join(fishes) %>%
  semi_join(bruv_metadata)

bruv_length <- readRDS("data/raw/bruv_length_nsw.rds") %>%
  left_join(bioregions) %>%
  semi_join(fishes) %>%
  semi_join(bruv_metadata)

# Create lists of samples to join to complete data ----
count_samples <- bruv_metadata %>%
  filter(successful_count %in% TRUE)

length_samples <- bruv_metadata %>%
  filter(successful_length %in% TRUE)

# Calculate Metrics ----
## Total Abundance ----
# TODO Make sure that all species are fish!!
# TODO Check if this should include spps

total_abundance_samples <- bruv_count %>%
  dplyr::group_by(sample_url) %>%
  dplyr::summarise(value = sum(count)) %>%
  dplyr::full_join(count_samples) %>%
  replace_na(list(value = 0)) %>%
  dplyr::mutate(metric = "total_abundance") %>%
  dplyr::select(campaignid, sample, sample_url, metric, value) %>%
  glimpse

## Species richness ----
# TODO Make sure that all species are fish!!

# Drop a genus "spp" record from a sample when a named species of the same
# genus is also in that sample (same rule as the Dive data)
species_richness_samples <- bruv_count %>%
  dplyr::filter(count > 0) %>%
  dplyr::group_by(sample_url, family, genus) %>%
  dplyr::filter(!(species == "spp" & any(species != "spp"))) %>%
  dplyr::ungroup() %>%
  distinct(sample_url, family, genus, species) %>%
  dplyr::group_by(sample_url) %>%
  dplyr::summarise(value = n()) %>%
  dplyr::full_join(count_samples) %>%
  replace_na(list(value = 0)) %>%
  dplyr::mutate(metric = "species_richness") %>%
  dplyr::select(campaignid, sample, sample_url, metric, value) %>%
  glimpse()

## CTI ----
cti_samples <- bruv_count %>%
  left_join(bruv_metadata) %>%
  CheckEM::create_cti() %>%
  dplyr::full_join(count_samples) %>%
  dplyr::filter(!is.na(cti)) %>%
  dplyr::mutate(metric = "cti") %>%
  dplyr::rename(value = cti) %>%
  dplyr::select(campaignid, sample, sample_url, metric, value) %>%
  glimpse()

names(cti_samples)

samples_missing_cti <- anti_join(bruv_metadata, cti_samples) %>%
  dplyr::select(sample_url) %>%
  left_join(total_abundance_samples) %>%
  dplyr::filter(value > 0) %>%
  left_join(bruv_count)

distinct_species <- samples_missing_cti %>% distinct(family, genus, species)

# TODO make sure there are no non-fish in the cti first!
# TODO check where the empty samples are
# TODO 23 species that don't have cti values- should we try and get these?
# TODO # 13 samples missing fish - ask Tim what to do for samples that did not observe any fish? Todd and I spoke about it and I think that I remove them.

## BLT ----
large_bodied_carnivores <- CheckEM::australia_life_history %>%
  dplyr::filter(fb_trophic_level > 2.8) %>%
  dplyr::filter(length_max_cm > 40) %>%
  dplyr::filter(class %in% "Actinopterygii") %>%
  dplyr::filter(!order %in% c("Anguilliformes", "Ophidiiformes", "Notacanthiformes","Syngnathiformes", 
                              "Synbranchiformes", "Stomiiformes", "Siluriformes", "Saccopharyngiformes", "Osmeriformes", 
                              "Osteoglossiformes", "Lophiiformes", "Lampriformes", "Beloniformes")) %>%
  # left_join(maturity_mean) %>%
  dplyr::mutate(fb_length_at_maturity_mm = fb_length_at_maturity_cm * 10) %>%
  dplyr::mutate(l50 = fb_length_at_maturity_mm) %>%
  dplyr::filter(!is.na(l50)) %>%
  dplyr::select(family, genus, species, l50, fb_a, fb_b, fb_a_ll, fb_b_ll) %>% #, wa_l50
  glimpse()

species_count <- bruv_count %>%
  dplyr::group_by(family, genus, species) %>%
  dplyr::summarise(total_count = sum(count))

nsw_lbc <- semi_join(large_bodied_carnivores, bruv_count) %>%
  left_join(species_count)

# 69 species in NSW data that have trophic level over 2.8 and max length above 400 mm
# only 20 of them have a size of maturity

genus_length <- CheckEM::australia_life_history %>%
  dplyr::group_by(family, genus) %>%
  summarise(fb_genus_a = mean(fb_a, na.rm = T),
            fb_genus_b = mean(fb_b, na.rm = T),
            fb_genus_a_ll = mean(fb_a_ll, na.rm = T),
            fb_genus_b_ll = mean(fb_b_ll, na.rm = T)) %>%
  glimpse()

length_mass_lbc <- bruv_length %>%
  left_join(large_bodied_carnivores) %>%
  dplyr::left_join(genus_length) %>%
  dplyr::mutate(fb_a = if_else(is.na(fb_a), fb_genus_a, fb_a),
                fb_b = if_else(is.na(fb_b), fb_genus_b, fb_b),
                fb_a_ll = if_else(is.na(fb_a_ll), fb_genus_a_ll, fb_a_ll),
                fb_b_ll = if_else(is.na(fb_b_ll), fb_genus_b_ll, fb_b_ll)) %>%
  dplyr::filter(!is.na(l50),
                !is.na(length_mm)) %>%
  dplyr::mutate(fb_b_ll = if_else(is.na(fb_b_ll), 1, fb_b_ll)) %>%
  dplyr::mutate(fb_a_ll = if_else(is.na(fb_a_ll), 0, fb_a_ll)) %>%
  dplyr::mutate(adjlength = (((length_mm/10) * fb_b_ll) + fb_a_ll)) %>% 
  dplyr::mutate(mass_g = (adjlength ^ fb_b) * fb_a * count) %>%
  glimpse()

# DIAGNOSITC BLT ----
lbc_species <- length_mass_lbc %>%
  dplyr::group_by(sample_url, family, genus, species) %>%
  dplyr::summarise(number = sum(count), mass_g =sum(mass_g)) %>%
  ungroup() %>%
  dplyr::mutate(scientific = paste(family, genus, species)) %>%
  dplyr::full_join(length_samples) %>%
  tidyr::complete(sample_url, nesting(scientific,family, genus, species)) %>%
  dplyr::select(sample_url, scientific, family, genus, species, number, mass_g) %>%
  replace_na(list(number = 0, mass_g = 0)) %>%
  glimpse()

nrow(length_samples)
length(unique(lbc_species$scientific))
18 * 2120

top_10_lbc_abundance_bioregion <- lbc_species %>%
  dplyr::full_join(length_samples) %>%
  dplyr::group_by(bioregion, year, scientific) %>%
  dplyr::summarise(avg_number = mean(number), 
                   avg_mass_g =mean(mass_g)) %>%
  ungroup() %>%
  dplyr::group_by(bioregion, year) %>%
  arrange(-avg_number) %>%
  slice(1:10) %>%
  distinct(bioregion, scientific, year)

top_10_lbc_biomass_bioregion <- lbc_species %>%
  dplyr::full_join(length_samples) %>%
  dplyr::group_by(bioregion, year, scientific) %>%
  dplyr::summarise(avg_number = mean(number), avg_mass_g =mean(mass_g)) %>%
  ungroup() %>%
  dplyr::group_by(bioregion, year) %>%
  arrange(-avg_mass_g) %>%
  slice(1:10) %>%
  distinct(bioregion, scientific, year)

lbc_status <- lbc_species %>%
  dplyr::full_join(length_samples) %>%
  dplyr::group_by(bioregion, year, status, scientific, family, genus, species) %>%
  dplyr::summarise(avg_number = mean(number), 
                   se_num = sd(number, na.rm = TRUE) / sqrt(sum(!is.na(number))),
                   avg_mass_g =mean(mass_g), 
                   se_mass = sd(mass_g, na.rm = TRUE) / sqrt(sum(!is.na(mass_g)))) %>%
  ungroup()

top_10_alt <- lbc_status %>%
  semi_join(top_10_lbc_abundance_bioregion) %>%
  dplyr::mutate(metric = "alt", value = avg_number, se = se_num)

top_10_blt <- lbc_status %>%
  semi_join(top_10_lbc_biomass_bioregion) %>%
  dplyr::mutate(metric = "blt", value = avg_mass_g / 1000, se = se_mass / 1000)

# OTHER SIZE METRICS ----
blt_samples <- length_mass_lbc %>%
  dplyr::filter(length_mm > l50) %>% # FOR BLT > Length of maturity
  dplyr::group_by(sample_url) %>%
  dplyr::summarise(biomass_kg = sum(mass_g, na.rm = T)/1000) %>%
  dplyr::right_join(length_samples) %>%
  dplyr::mutate(biomass_kg = if_else(is.na(biomass_kg), 0, biomass_kg)) %>%
  dplyr::mutate(metric = "blt") %>%
  dplyr::rename(value = biomass_kg) %>%
  dplyr::select(campaignid, sample, sample_url, metric, value) 

alt_samples <- length_mass_lbc %>%
  dplyr::filter(length_mm > l50) %>% # FOR BLT > Length of maturity
  dplyr::group_by(sample_url) %>%
  dplyr::summarise(number = sum(count)) %>%
  dplyr::right_join(length_samples) %>%
  dplyr::mutate(number = if_else(is.na(number), 0, number)) %>%
  dplyr::mutate(metric = "alt") %>%
  dplyr::rename(value = number) %>%
  dplyr::select(campaignid, sample, sample_url, metric, value) 

lh <- CheckEM::australia_life_history

# Teleosts (bony fish) only, for B20, B30, A20 and A30
teleosts <- CheckEM::australia_life_history %>%
  dplyr::filter(class %in% "Actinopterygii") %>%
  dplyr::distinct(family, genus, species)

length_for_size_biomass <- bruv_length %>%
  left_join(CheckEM::australia_life_history) %>%
  dplyr::left_join(genus_length) %>%
  dplyr::mutate(fb_a = if_else(is.na(fb_a), fb_genus_a, fb_a),
                fb_b = if_else(is.na(fb_b), fb_genus_b, fb_b),
                fb_a_ll = if_else(is.na(fb_a_ll), fb_genus_a_ll, fb_a_ll),
                fb_b_ll = if_else(is.na(fb_b_ll), fb_genus_b_ll, fb_b_ll)) %>%
  dplyr::filter(!is.na(length_mm)) %>%
  dplyr::mutate(fb_b_ll = if_else(is.na(fb_b_ll), 1, fb_b_ll)) %>%
  dplyr::mutate(fb_a_ll = if_else(is.na(fb_a_ll), 0, fb_a_ll)) %>%
  dplyr::select(sample_url, family, genus, species, length_mm, count, fb_a, fb_b, fb_a_ll, fb_b_ll) %>%
  dplyr::mutate(adjlength_cm = (((length_mm/10) * fb_b_ll) + fb_a_ll)) %>% 
  dplyr::mutate(mass_g = (adjlength_cm ^ fb_b) * fb_a * count) %>%
  glimpse()

b20_samples <- length_for_size_biomass %>%
  dplyr::semi_join(teleosts, by = c("family", "genus", "species")) %>% # teleosts only
  dplyr::filter(length_mm >= 200) %>%
  dplyr::group_by(sample_url) %>%
  dplyr::summarise(biomass_kg = sum(mass_g, na.rm = T)/1000) %>%
  dplyr::right_join(length_samples) %>%
  dplyr::mutate(biomass_kg = if_else(is.na(biomass_kg), 0, biomass_kg)) %>%
  dplyr::mutate(metric = "b20") %>%
  dplyr::rename(value = biomass_kg) %>%
  dplyr::select(campaignid, sample, sample_url, metric, value) 

a20_samples <- length_for_size_biomass %>%
  dplyr::semi_join(teleosts, by = c("family", "genus", "species")) %>% # teleosts only
  dplyr::filter(length_mm >= 200) %>%
  dplyr::group_by(sample_url) %>%
  dplyr::summarise(number = sum(count)) %>%
  dplyr::right_join(length_samples) %>%
  dplyr::mutate(number = if_else(is.na(number), 0, number)) %>%
  dplyr::mutate(metric = "a20") %>%
  dplyr::rename(value = number) %>%
  dplyr::select(campaignid, sample, sample_url, metric, value) 

b30_samples <- length_for_size_biomass %>%
  dplyr::semi_join(teleosts, by = c("family", "genus", "species")) %>% # teleosts only
  dplyr::filter(length_mm >= 300) %>%
  dplyr::group_by(sample_url) %>%
  dplyr::summarise(biomass_kg = sum(mass_g, na.rm = T)/1000) %>%
  dplyr::right_join(length_samples) %>%
  dplyr::mutate(biomass_kg = if_else(is.na(biomass_kg), 0, biomass_kg)) %>%
  dplyr::mutate(metric = "b30") %>%
  dplyr::rename(value = biomass_kg) %>%
  dplyr::select(campaignid, sample, sample_url, metric, value) 

a30_samples <- length_for_size_biomass %>%
  dplyr::semi_join(teleosts, by = c("family", "genus", "species")) %>% # teleosts only
  dplyr::filter(length_mm >= 300) %>%
  dplyr::group_by(sample_url) %>%
  dplyr::summarise(number = sum(count)) %>%
  dplyr::right_join(length_samples) %>%
  dplyr::mutate(number = if_else(is.na(number), 0, number)) %>%
  dplyr::mutate(metric = "a30") %>%
  dplyr::rename(value = number) %>%
  dplyr::select(campaignid, sample, sample_url, metric, value) 

fish_bigger_20 <- length_for_size_biomass %>%
  dplyr::filter(length_mm >= 200) %>%
  dplyr::group_by(sample_url, family, genus, species) %>%
  dplyr::summarise(number = sum(count), mass_g =sum(mass_g)) %>%
  ungroup() %>%
  dplyr::mutate(scientific = paste(family, genus, species)) %>%
  dplyr::full_join(length_samples) %>%
  tidyr::complete(sample_url, nesting(scientific,family, genus, species)) %>%
  dplyr::select(sample_url, scientific, family, genus, species, number, mass_g) %>%
  replace_na(list(number = 0, mass_g = 0)) %>%
  glimpse()

# nrow(length_samples)
# length(unique(fish_bigger_20$scientific))
# 152 * 2450

top_10_abundance_bioregion <- fish_bigger_20 %>%
  dplyr::semi_join(teleosts, by = c("family", "genus", "species")) %>% # teleosts only
  dplyr::full_join(length_samples) %>%
  dplyr::group_by(bioregion, year, scientific) %>%
  dplyr::summarise(avg_number = mean(number), 
                   avg_mass_g =mean(mass_g)) %>%
  ungroup() %>%
  dplyr::group_by(bioregion, year) %>%
  arrange(-avg_number) %>%
  slice(1:10) %>%
  distinct(bioregion, scientific, year)

top_10_biomass_bioregion <- fish_bigger_20 %>%
  dplyr::semi_join(teleosts, by = c("family", "genus", "species")) %>% # teleosts only for B20
  dplyr::full_join(length_samples) %>%
  dplyr::group_by(bioregion, year, scientific) %>%
  dplyr::summarise(avg_number = mean(number), avg_mass_g =mean(mass_g)) %>%
  ungroup() %>%
  dplyr::group_by(bioregion, year) %>%
  arrange(-avg_mass_g) %>%
  slice(1:10) %>%
  distinct(bioregion, scientific, year)

fish_bigger_200_status <- fish_bigger_20 %>%
  dplyr::full_join(length_samples) %>%
  dplyr::group_by(bioregion, year, status, scientific, family, genus, species) %>%
  dplyr::summarise(avg_number = mean(number), 
                   se_num = sd(number, na.rm = TRUE) / sqrt(sum(!is.na(number))),
                   avg_mass_g =mean(mass_g), 
                   se_mass = sd(mass_g, na.rm = TRUE) / sqrt(sum(!is.na(mass_g)))) %>%
  ungroup()

top_10_a20 <- fish_bigger_200_status %>%
  dplyr::semi_join(teleosts, by = c("family", "genus", "species")) %>% # teleosts only
  semi_join(top_10_abundance_bioregion) %>%
  dplyr::mutate(metric = "a20", value = avg_number, se = se_num)

top_10_b20 <- fish_bigger_200_status %>%
  dplyr::semi_join(teleosts, by = c("family", "genus", "species")) %>% # teleosts only
  semi_join(top_10_biomass_bioregion) %>%
  dplyr::mutate(metric = "b20", value = avg_mass_g / 1000, se = se_mass / 1000)

# Bigger than 30 cm ----
fish_bigger_30 <- length_for_size_biomass %>%
  dplyr::filter(length_mm >= 300) %>%
  dplyr::group_by(sample_url, family, genus, species) %>%
  dplyr::summarise(number = sum(count), mass_g =sum(mass_g)) %>%
  ungroup() %>%
  dplyr::mutate(scientific = paste(family, genus, species)) %>%
  dplyr::full_join(length_samples) %>%
  tidyr::complete(sample_url, nesting(scientific,family, genus, species)) %>%
  dplyr::select(sample_url, scientific, family, genus, species, number, mass_g) %>%
  replace_na(list(number = 0, mass_g = 0)) %>%
  glimpse()

nrow(length_samples)
length(unique(fish_bigger_30$scientific))
123 * 2450
nrow(fish_bigger_30)

top_10_abundance_bioregion_30 <- fish_bigger_30 %>%
  dplyr::semi_join(teleosts, by = c("family", "genus", "species")) %>% # teleosts only
  dplyr::full_join(length_samples) %>%
  dplyr::group_by(bioregion, year, scientific) %>%
  dplyr::summarise(avg_number = mean(number), avg_mass_g =mean(mass_g)) %>%
  ungroup() %>%
  dplyr::group_by(bioregion, year) %>%
  arrange(-avg_number) %>%
  slice(1:10) %>%
  distinct(bioregion, scientific, year)

top_10_biomass_bioregion_30 <- fish_bigger_30 %>%
  dplyr::semi_join(teleosts, by = c("family", "genus", "species")) %>% # teleosts only for B30
  dplyr::full_join(length_samples) %>%
  dplyr::group_by(bioregion, scientific, year) %>%
  dplyr::summarise(avg_number = mean(number), avg_mass_g =mean(mass_g)) %>%
  ungroup() %>%
  dplyr::group_by(bioregion, year) %>%
  arrange(-avg_mass_g) %>%
  slice(1:10) %>%
  distinct(bioregion, scientific, year)

fish_bigger_300_status <- fish_bigger_30 %>%
  dplyr::full_join(length_samples) %>%
  dplyr::group_by(bioregion, year, status, scientific, family, genus, species) %>%
  dplyr::summarise(avg_number = mean(number),
                   se_num = sd(number, na.rm = TRUE) / sqrt(sum(!is.na(number))),
                   avg_mass_g =mean(mass_g), 
                   se_mass = sd(mass_g, na.rm = TRUE) / sqrt(sum(!is.na(mass_g)))) %>%
  ungroup()

top_10_a30 <- fish_bigger_300_status %>%
  dplyr::semi_join(teleosts, by = c("family", "genus", "species")) %>% # teleosts only
  semi_join(top_10_abundance_bioregion_30) %>%
  dplyr::mutate(metric = "a30", value = avg_number, se = se_num)

top_10_b30 <- fish_bigger_300_status %>%
  dplyr::semi_join(teleosts, by = c("family", "genus", "species")) %>% # teleosts only
  semi_join(top_10_biomass_bioregion_30) %>%
  dplyr::mutate(metric = "b30", 
                value = avg_mass_g / 1000, se = se_mass / 1000)

# Group abundance metrics ----
# Sum of MaxN for all species in each group, per BRUV (zero where none seen)
#   - Elasmobranchs: class Elasmobranchii (sharks and rays)
#   - Wrasses: Labridae (and Odacidae, if listed separately)
#   - Sparids: Sparidae
#   - Morwongs: Cheilodactylidae, plus Latridae morwongs (not the trumpeters
#     Latris, Latridopsis and Mendosoma)
group_species <- CheckEM::australia_life_history %>%
  dplyr::mutate(
    group = dplyr::case_when(
      class %in% "Elasmobranchii" ~ "elasmobranch_abundance",
      family %in% c("Labridae", "Odacidae") ~ "wrasse_abundance",
      family %in% "Sparidae" ~ "sparid_abundance",
      family %in% "Cheilodactylidae" ~ "morwong_abundance",
      family %in% "Latridae" & !genus %in% c("Latris", "Latridopsis", "Mendosoma") ~ "morwong_abundance"
    )
  ) %>%
  dplyr::filter(!is.na(group)) %>%
  dplyr::distinct(family, genus, species, group)

group_metric_names <- c("elasmobranch_abundance", "wrasse_abundance", "sparid_abundance", "morwong_abundance")

count_samples_df <- sf::st_drop_geometry(count_samples)

group_abundance_samples <- dplyr::bind_rows(lapply(group_metric_names, function(metric_name) {
  bruv_count %>%
    dplyr::semi_join(dplyr::filter(group_species, group == metric_name), by = c("family", "genus", "species")) %>%
    dplyr::group_by(sample_url) %>%
    dplyr::summarise(value = sum(count), .groups = "drop") %>%
    dplyr::right_join(count_samples_df, by = "sample_url") %>%
    dplyr::mutate(value = tidyr::replace_na(value, 0), metric = metric_name) %>%
    dplyr::select(campaignid, sample, sample_url, metric, value)
}))

group_abundance_samples %>% dplyr::count(metric) # one row per successful count BRUV for each group

# Top 10 species in each group (average MaxN per BRUV, zeros included), by status
group_top_10 <- dplyr::bind_rows(lapply(group_metric_names, function(metric_name) {

  species_values <- bruv_count %>%
    dplyr::semi_join(dplyr::filter(group_species, group == metric_name), by = c("family", "genus", "species")) %>%
    dplyr::group_by(sample_url, family, genus, species) %>%
    dplyr::summarise(value = sum(count), .groups = "drop") %>%
    dplyr::mutate(scientific = paste(family, genus, species)) %>%
    tidyr::complete(sample_url = count_samples_df$sample_url,
                    tidyr::nesting(scientific, family, genus, species),
                    fill = list(value = 0)) %>%
    dplyr::inner_join(count_samples_df %>% dplyr::select(sample_url, bioregion, year, status), by = "sample_url")

  top_10 <- species_values %>%
    dplyr::group_by(bioregion, year, scientific) %>%
    dplyr::summarise(average = mean(value), .groups = "drop") %>%
    dplyr::group_by(bioregion, year) %>%
    dplyr::slice_max(average, n = 10, with_ties = FALSE) %>%
    dplyr::ungroup() %>%
    dplyr::distinct(bioregion, year, scientific)

  species_values %>%
    dplyr::semi_join(top_10, by = c("bioregion", "year", "scientific")) %>%
    dplyr::group_by(bioregion, year, status, scientific, family, genus, species) %>%
    dplyr::summarise(
      se    = sd(value, na.rm = TRUE) / sqrt(sum(!is.na(value))),
      value = mean(value),
      .groups = "drop"
    ) %>%
    dplyr::mutate(metric = metric_name)
}))

# Fishery, feeding, diversity and trophic level metrics ----
# Lookups and matching rules are in lookup_helpers.R (shared with the RLS script)
source("dev/01_Download and format data for app/lookup_helpers.R")

bruv_taxa_traits <- bruv_count %>%
  dplyr::distinct(family, genus, species) %>%
  add_taxon_traits()

bruv_count %>%
  dplyr::left_join(bruv_taxa_traits, by = c("family", "genus", "species")) %>%
  report_trait_coverage("count", "BRUVs")

## Fishery categories and feeding types (abundance) ----
# Sum of MaxN for all species in each category, per BRUV (zero where none seen)
category_species <- taxon_categories(bruv_taxa_traits)

category_abundance_samples <- dplyr::bind_rows(lapply(c(category_metric_names, target_split_metric_ids), function(metric_name) {
  bruv_count %>%
    dplyr::semi_join(dplyr::filter(category_species, metric == metric_name), by = c("family", "genus", "species")) %>%
    dplyr::group_by(sample_url) %>%
    dplyr::summarise(value = sum(count), .groups = "drop") %>%
    dplyr::right_join(count_samples_df, by = "sample_url") %>%
    dplyr::mutate(value = tidyr::replace_na(value, 0), metric = metric_name) %>%
    dplyr::select(campaignid, sample, sample_url, metric, value)
}))

# Top 10 species in each category (average MaxN per BRUV, zeros included), by status
category_top_10 <- dplyr::bind_rows(lapply(category_metric_names, function(metric_name) {

  species_values <- bruv_count %>%
    dplyr::semi_join(dplyr::filter(category_species, metric == metric_name), by = c("family", "genus", "species")) %>%
    dplyr::group_by(sample_url, family, genus, species) %>%
    dplyr::summarise(value = sum(count), .groups = "drop") %>%
    dplyr::mutate(scientific = paste(family, genus, species)) %>%
    tidyr::complete(sample_url = count_samples_df$sample_url,
                    tidyr::nesting(scientific, family, genus, species),
                    fill = list(value = 0)) %>%
    dplyr::inner_join(count_samples_df %>% dplyr::select(sample_url, bioregion, year, status), by = "sample_url")

  top_10 <- species_values %>%
    dplyr::group_by(bioregion, year, scientific) %>%
    dplyr::summarise(average = mean(value), .groups = "drop") %>%
    dplyr::group_by(bioregion, year) %>%
    dplyr::slice_max(average, n = 10, with_ties = FALSE) %>%
    dplyr::ungroup() %>%
    dplyr::distinct(bioregion, year, scientific)

  species_values %>%
    dplyr::semi_join(top_10, by = c("bioregion", "year", "scientific")) %>%
    dplyr::group_by(bioregion, year, status, scientific, family, genus, species) %>%
    dplyr::summarise(
      se    = sd(value, na.rm = TRUE) / sqrt(sum(!is.na(value))),
      value = mean(value),
      .groups = "drop"
    ) %>%
    dplyr::mutate(metric = metric_name)
}))

## Diversity (Shannon, Simpson and inverse Simpson) ----
# Per BRUV, from the MaxN of each species. A genus "spp" record is dropped when
# a named species of that genus is in the same BRUV (as for species richness).
# Simpson is 1 - D (Gini-Simpson). BRUVs with no fish score 0 for all three.
diversity_samples <- bruv_count %>%
  dplyr::filter(count > 0) %>%
  dplyr::group_by(sample_url, family, genus) %>%
  dplyr::filter(!(species == "spp" & any(species != "spp"))) %>%
  dplyr::group_by(sample_url) %>%
  dplyr::summarise(
    shannon         = vegan::diversity(count, index = "shannon"),
    simpson         = vegan::diversity(count, index = "simpson"),
    inverse_simpson = vegan::diversity(count, index = "invsimpson"),
    .groups = "drop"
  ) %>%
  dplyr::right_join(count_samples_df %>% dplyr::select(campaignid, sample, sample_url), by = "sample_url") %>%
  tidyr::pivot_longer(c(shannon, simpson, inverse_simpson), names_to = "metric", values_to = "value") %>%
  dplyr::mutate(value = tidyr::replace_na(value, 0)) %>%
  dplyr::select(campaignid, sample, sample_url, metric, value)

## Community-weighted mean trophic level ----
# Average trophic level of the fish on each BRUV, weighting each species by its
# MaxN: sum(MaxN x trophic level) / sum(MaxN). BRUVs with no fish have no value.
trophic_level_samples <- bruv_count %>%
  dplyr::left_join(bruv_taxa_traits %>% dplyr::select(family, genus, species, trophic_level),
                   by = c("family", "genus", "species")) %>%
  dplyr::filter(count > 0, !is.na(trophic_level)) %>%
  dplyr::group_by(sample_url) %>%
  dplyr::summarise(value = sum(count * trophic_level) / sum(count), .groups = "drop") %>%
  dplyr::inner_join(count_samples_df %>% dplyr::select(campaignid, sample, sample_url), by = "sample_url") %>%
  dplyr::mutate(metric = "trophic_level") %>%
  dplyr::select(campaignid, sample, sample_url, metric, value)

# Diagnostic plots for a20, b20, a30 and b30 ----
top_10_diagnostic_a_and_b <- bind_rows(top_10_a20, 
                                       top_10_b20, 
                                       top_10_a30, 
                                       top_10_b30,
                                       top_10_alt,
                                       top_10_blt,
                                       group_top_10,
                                       category_top_10) %>%
  dplyr::select(bioregion, year, status, scientific, family, genus, species, metric, value, se) %>%
  dplyr::left_join(
    common_names,
    by = c("family", "genus", "species")
  ) %>% glimpse()

# Combine all metrics ----
metrics <- bind_rows(total_abundance_samples, 
                     species_richness_samples, 
                     cti_samples,
                     blt_samples,
                     alt_samples,
                     b20_samples,
                     a20_samples,
                     b30_samples,
                     a30_samples,
                     group_abundance_samples,
                     category_abundance_samples,
                     diversity_samples,
                     trophic_level_samples) %>%
  left_join(bioregions) %>%
  left_join(count_samples %>% 
              select(sample_url, sample, date_time, date, status)) %>%
  left_join(campaign_lookup)

metrics_mean_se <- metrics %>%
  dplyr::group_by(metric, bioregion, year, status) %>%
  dplyr::summarise(
    n    = sum(!is.na(value)),
    mean = mean(value, na.rm = TRUE),
    se   = dplyr::if_else(
      n > 1,
      stats::sd(value, na.rm = TRUE) / sqrt(n),
      0
    ),
    .groups = "drop"
  ) %>%
  glimpse

readr::write_csv(metrics_mean_se, "outputs/metrics_mean_se.csv")

## Indicator Species and most abundant species -----
# TODO start with top 50 most abundant

number_of_species <- bruv_count %>%
  distinct(family, genus, species)

# 325 species

nrow(count_samples) * nrow(number_of_species) # should have 1,042,600 rows

complete_bruv_count <- bruv_count %>%
  full_join(count_samples) %>%
  complete(sample_url, nesting(family, genus, species)) %>%
  dplyr::filter(!is.na(family)) %>%
  replace_na(list(count = 0)) %>%
  dplyr::select(sample_url, family, genus, species, count) %>%
  left_join(bioregions) 

top_50_most_abundant_species_overall <- complete_bruv_count %>%
  dplyr::group_by(family, genus, species) %>% 
  dplyr::summarise(average_abundance = mean(count),
                   se = sd(count, na.rm = TRUE) / sqrt(sum(!is.na(count)))) %>%
  ungroup() %>%
  arrange(-average_abundance) %>%
  slice_head(n = 50) %>%
  dplyr::mutate(group = "overall") %>%
  dplyr::mutate(by_status = FALSE) %>%
  glimpse

top_50_most_abundant_species_bioregion <- complete_bruv_count %>%
  dplyr::group_by(bioregion, family, genus, species) %>% 
  dplyr::summarise(
    average_abundance = mean(count),
    se = sd(count, na.rm = TRUE) / sqrt(sum(!is.na(count)))) %>%
  dplyr::group_by(bioregion) %>%
  dplyr::arrange(dplyr::desc(average_abundance), .by_group = TRUE) %>%
  dplyr::slice_head(n = 50) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(group = "bioregion") %>%
  dplyr::mutate(by_status = FALSE) %>%
  glimpse

# Make a list of unique species to join once calculated by status
top_50_species_overall <- top_50_most_abundant_species_overall %>%
  distinct(family, genus, species)

top_50_most_abundant_species_overall_status <- complete_bruv_count %>%
  dplyr::group_by(status, family, genus, species) %>% 
  dplyr::summarise(average_abundance = mean(count),
                   se = sd(count, na.rm = TRUE) / sqrt(sum(!is.na(count)))) %>%
  ungroup() %>%
  semi_join(top_50_species_overall) %>%
  dplyr::mutate(group = "overall") %>%
  dplyr::mutate(by_status = TRUE) %>%
  glimpse

top_50_species_bioregions <- top_50_most_abundant_species_bioregion %>%
  distinct(bioregion, family, genus, species)

top_50_most_abundant_species_bioregion_status <- complete_bruv_count %>%
  dplyr::group_by(bioregion, status, family, genus, species) %>% 
  dplyr::summarise(
    average_abundance = mean(count),
    .groups = "drop",
    se = sd(count, na.rm = TRUE) / sqrt(sum(!is.na(count)))) %>%
  ungroup() %>%
  semi_join(top_50_species_bioregions) %>%
  dplyr::mutate(group = "bioregion") %>%
  dplyr::mutate(by_status = TRUE) %>%
  glimpse

top_50_most_abundant_species_bioregion_status_year <- complete_bruv_count %>%
  left_join(count_samples) %>%
  dplyr::group_by(bioregion, status, year, family, genus, species) %>% 
  dplyr::summarise(
    average_abundance = mean(count),
    .groups = "drop",
    se = sd(count, na.rm = TRUE) / sqrt(sum(!is.na(count)))) %>%
  ungroup() %>%
  semi_join(top_50_species_bioregions) %>%
  dplyr::mutate(group = "bioregion") %>%
  dplyr::mutate(by_status = TRUE) %>%
  glimpse %>%
  left_join(common_names) %>%
  mutate(display_name = paste0(genus, " ", species, " (", australian_common_name, ")"))  %>%
  tidyr::extract(
    display_name,
    into   = c("sci", "common"),
    regex  = "^(.*?)\\s*\\((.*?)\\)$",
    remove = FALSE
  ) |>
  dplyr::mutate(
    label = paste0("*", sci, "*<br>(", common, ")")
  ) %>%
  glimpse

names(top_50_most_abundant_species_bioregion_status_year)


# TODO add top_50_most_abundant_species_park
# TODO by year??

# Combine top species data frames ----


top_species <- bind_rows(top_50_most_abundant_species_overall,
                         top_50_most_abundant_species_bioregion,
                         top_50_most_abundant_species_overall_status,
                         top_50_most_abundant_species_bioregion_status,
) %>%
  left_join(common_names) %>%
  mutate(display_name = paste0(genus, " ", species, " (", australian_common_name, ")"))  %>%
  tidyr::extract(
    display_name,
    into   = c("sci", "common"),
    regex  = "^(.*?)\\s*\\((.*?)\\)$",
    remove = FALSE
  ) |>
  dplyr::mutate(
    label = paste0("*", sci, "*<br>(", common, ")")
  ) %>%
  glimpse

# Quick stats for overview page ----
overview_stats <- tibble::tibble(
  num_bruvs = nrow(count_samples),
  num_fish = sum(bruv_count$count, na.rm = TRUE),
  num_lengths = sum(bruv_length$count, na.rm = TRUE),
  biggest_fish = max(bruv_length$length_mm, na.rm = TRUE),
  min_year = min(count_samples$year, na.rm = TRUE),
  max_year = max(count_samples$year, na.rm = TRUE),
  min_depth = min(count_samples$depth_m, na.rm = TRUE),
  max_depth = max(count_samples$depth_m, na.rm = TRUE)
)

bioregion_metadata_stats <- count_samples %>%
  group_by(bioregion) %>%
  summarise(
    num_bruvs = n(),
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE),
    min_depth = min(depth_m, na.rm = TRUE),
    max_depth = max(depth_m, na.rm = TRUE)
  )

bioregion_count_stats <- complete_bruv_count %>%
  group_by(bioregion) %>%
  summarise(
    num_fish = sum(count, na.rm = TRUE)
  )

bioregion_length_stats <- bruv_length %>%
  group_by(bioregion) %>%
  summarise(
    num_lengths = sum(count, na.rm = TRUE),
    biggest_fish = max(length_mm, na.rm = TRUE)
  )

bioregion_stats <- list(
  bioregion_metadata_stats,
  bioregion_count_stats,
  bioregion_length_stats) %>%
  purrr::reduce(left_join, by = "bioregion")

# Species observed (for the "Species observed" value boxes) ----
# One row per taxon per bioregion. A genus-only record (e.g. "spp") only counts
# when no named species of that genus was seen in the bioregion.
species_observed <- complete_bruv_count
if (inherits(species_observed, "sf")) species_observed <- sf::st_drop_geometry(species_observed)

species_observed <- species_observed %>%
  dplyr::filter(count > 0) %>%
  dplyr::distinct(bioregion, family, genus, species) %>%
  dplyr::mutate(genus_only = is.na(species) | species %in% c("spp", "spp.", "sp", "sp.")) %>%
  dplyr::group_by(bioregion, family, genus) %>%
  dplyr::filter(!(genus_only & any(!genus_only))) %>%
  dplyr::ungroup() %>%
  dplyr::select(-genus_only)

species_observed %>% dplyr::count(bioregion) # species per bioregion

# Dataframes to use in app
bruv_metadata
overview_stats
bioregion_stats
top_species
metrics



# Diagnostic plots ----
# CTI -----
sti <- CheckEM::australia_life_history %>%
  clean_names() %>%
  dplyr::select(family, genus, species, rls_thermal_niche) %>%
  mutate(scientific = paste(family, genus, species, sep = " ")) %>%
  dplyr::distinct() %>%
  glimpse()

# Thermal Index stacked plot
cti_top_10 <- complete_bruv_count %>%
  left_join(count_samples) %>%
  mutate(scientific = paste(family, genus, species, sep = " ")) %>%
  mutate(label = paste(genus, species, sep = " ")) %>%
  group_by(bioregion, year, scientific, label) %>%
  summarise(
    n    = sum(!is.na(count)),
    maxn = mean(count, na.rm = TRUE),
    se   = stats::sd(count, na.rm = TRUE) / sqrt(n),#sd(count, na.rm = TRUE) / sqrt(dplyr::n()),
    .groups = "drop") %>%
  left_join(sti) %>%
  filter(!is.na(rls_thermal_niche)) %>%
  group_by(bioregion, year) %>%
  slice_max(order_by = maxn, n = 10, with_ties = FALSE) %>%
  ungroup() %>%
  # dplyr::filter(bioregion %in% "Tweed-Moreton") %>%
  left_join(common_names) %>%
  mutate(display_name = paste0(genus, " ", species, " (", australian_common_name, ")"))  %>%
  tidyr::extract(
    display_name,
    into   = c("sci", "common"),
    regex  = "^(.*?)\\s*\\((.*?)\\)$",
    remove = FALSE
  ) |>
  dplyr::mutate(
    label = paste0("*", sci, "*<br>(", common, ")"),
    niche_lab = scales::number(rls_thermal_niche, accuracy = 0.01)
  ) %>%
  glimpse

top_50_abundance <- complete_bruv_count %>%
  semi_join(top_50_species_bioregions) %>%
  left_join(bruv_metadata) %>%
  left_join(common_names) %>%
  mutate(display_name = paste0(genus, " ", species, " (", australian_common_name, ")"))

# Species accumulation curves ----

# Metadata for successful BRUV deployments
# st_drop_geometry() keeps this much lighter for the SAC calculation
sac_sample_info <- count_samples %>%
  sf::st_drop_geometry() %>%
  dplyr::select(
    sample_url,
    sample,
    campaignid,
    bioregion,
    status,
    year
  ) %>%
  dplyr::filter(
    !is.na(bioregion),
    !is.na(status),
    !is.na(year)
  ) %>%
  dplyr::distinct()


# Summarise fish observations to one row per deployment/species
sac_species_counts <- bruv_count %>%
  dplyr::semi_join(
    sac_sample_info,
    by = "sample_url"
  ) %>%
  dplyr::filter(
    !is.na(genus),
    !is.na(species)
  ) %>%
  dplyr::mutate(
    scientific_name = paste(family, genus, species)
  ) %>%
  dplyr::group_by(
    sample_url,
    scientific_name
  ) %>%
  dplyr::summarise(
    count = sum(count, na.rm = TRUE),
    .groups = "drop"
  )


# Convert to deployment x species matrix
sac_species_wide <- sac_species_counts %>%
  tidyr::pivot_wider(
    names_from = scientific_name,
    values_from = count,
    values_fill = 0
  )


# Keep a record of which columns are species columns
species_cols <- setdiff(
  names(sac_species_wide),
  "sample_url"
)


# Join back to ALL successful deployments.
#
# This is important because a successful BRUV deployment with zero fish
# should still contribute one deployment to the accumulation curve.
sac_wide <- sac_sample_info %>%
  dplyr::left_join(
    sac_species_wide,
    by = "sample_url"
  ) %>%
  dplyr::mutate(
    dplyr::across(
      dplyr::all_of(species_cols),
      ~ tidyr::replace_na(.x, 0)
    )
  ) %>%
  dplyr::arrange(
    bioregion,
    year,
    status,
    sample_url
  )


# Function to calculate a sample-based species accumulation curve
make_species_accumulation <- function(df, species_cols) {
  
  species_mat <- df %>%
    dplyr::select(
      dplyr::all_of(species_cols)
    ) %>%
    as.data.frame()
  
  # No curve can be calculated if there are no deployments/species
  if (nrow(species_mat) == 0 || ncol(species_mat) == 0) {
    return(
      tibble::tibble(
        deployments = numeric(),
        richness = numeric(),
        sd = numeric()
      )
    )
  }
  
  # Convert abundance to presence / absence
  species_pa <- vegan::decostand(
    species_mat,
    method = "pa"
  )
  
  # Random-order sample accumulation
  sac <- vegan::specaccum(
    species_pa,
    method = "random",
    permutations = 999
  )
  
  tibble::tibble(
    deployments = sac$sites,
    richness = sac$richness,
    sd = sac$sd
  )
}


# Set seed so curves are reproducible whenever the data file is rebuilt
set.seed(123)


# Calculate one SAC for every:
# bioregion x year x protection status
species_accumulation <- sac_wide %>%
  dplyr::group_by(
    bioregion,
    year,
    status
  ) %>%
  dplyr::group_modify(
    ~ make_species_accumulation(
      df = .x,
      species_cols = species_cols
    )
  ) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(
    year = as.character(year),
    lower = pmax(
      richness - tidyr::replace_na(sd, 0),
      0
    ),
    upper = richness + tidyr::replace_na(sd, 0)
  ) %>%
  glimpse()

maturity_mean <- maturity %>%
  dplyr::group_by(family, genus, species, sex) %>%
  dplyr::slice(which.min(l50_mm)) %>%
  ungroup() %>%
  dplyr::group_by(family, genus, species) %>%
  dplyr::summarise(wa_l50 = mean(l50_mm)) %>%
  ungroup() %>%
  glimpse()

# Species length data for dashboard ----
# Species length data for dashboard ----
species_length_data <- bruv_length %>%
  
  # Add year
  dplyr::left_join(
    bruv_metadata %>%
      sf::st_drop_geometry() %>%
      dplyr::select(
        sample_url,
        year
      ) %>%
      dplyr::distinct(),
    by = "sample_url"
  ) %>%
  
  # Keep measured fish only
  dplyr::filter(
    !is.na(length_mm),
    !is.na(year)
  ) %>%
  
  dplyr::select(
    sample_url,
    bioregion,
    year,
    status,
    family,
    genus,
    species,
    length_mm,
    count
  ) %>%
  
  # Add common name
  dplyr::left_join(
    common_names,
    by = c(
      "family",
      "genus",
      "species"
    )
  ) %>%
  
  # Same species label used elsewhere in dashboard
  dplyr::mutate(
    display_name = dplyr::if_else(
      is.na(australian_common_name),
      paste(genus, species),
      paste0(
        genus,
        " ",
        species,
        " (",
        australian_common_name,
        ")"
      )
    )
  ) %>%
  
  glimpse()


# Combined data
nsw_bruv_data <- structure(
  list(
    # Dataframes
    bruv_metadata = bruv_metadata,
    overview_stats = overview_stats,
    bioregion_stats = bioregion_stats,
    species_observed = species_observed,
    top_species = top_species,
    top_50_most_abundant_species_bioregion_status_year = top_50_most_abundant_species_bioregion_status_year,
    metrics = metrics,
    
    # Diagnostic data
    species_accumulation = species_accumulation,
    cti_top_10 = cti_top_10, 
    top_10_diagnostic_a_and_b = top_10_diagnostic_a_and_b,
    
    # TODO add shapefiles here
    bioregions_shp = bioregions_shp,
    
    top_50_abundance = top_50_abundance,
    
    species_length_data = species_length_data
    
  ), class = "data")

save(nsw_bruv_data, file = here::here("app_data/nsw_bruv_data.Rdata"))
