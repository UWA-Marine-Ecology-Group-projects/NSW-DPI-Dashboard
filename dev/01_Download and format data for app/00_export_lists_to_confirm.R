#################################################################
# Lists for DPIRD to confirm: thermal niches, sizes at maturity (BLT)
# and the species in each group
#
# Writes to outputs/to_confirm/:
#   nsw_thermal_niche.csv          species seen with no thermal niche (CTI leaves them out)
#   nsw_size_at_maturity.csv       BLT candidates (trophic level > 2.8, max length > 40 cm,
#                                  teleost): those without a size at maturity are left out of BLT
#   nsw_species_groups.csv         species in the elasmobranch, wrasse, sparid and morwong groups
#   names_not_in_checkem.csv       names in the data that aren't in the CheckEM table
#                                  (left out of every metric until the name is fixed)
#
# Collaborators fill in the empty columns. Save each returned file in
# data/lookups/ under the same name and re-run the metric scripts:
# confirm_lists.R reads them. Answers already in data/lookups/ are copied
# into a new export, so a second round keeps them.
#
# Run from the project folder (I:/NSW-DPI-Dashboard).
#################################################################

library(CheckEM)
library(dplyr)
library(tidyr)
library(readr)
library(stringr)

source("dev/01_Download and format data for app/confirm_lists.R")

out_dir <- "outputs/to_confirm"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
key <- c("family", "genus", "species")

# Data: BRUVs in the app's campaigns, and the RLS/ATRC dive data ----
campaigns <- read_csv("nsw_campaigns.csv", show_col_types = FALSE)$campaignid

bruv_metadata <- readRDS("data/raw/bruv_metadata_nsw.rds")
if (inherits(bruv_metadata, "sf")) bruv_metadata <- sf::st_drop_geometry(bruv_metadata)

bruv_samples <- bruv_metadata %>%
  filter(campaignid %in% campaigns) %>%
  distinct(sample_url)

fix_names <- function(x) mutate(x, species = if_else(genus %in% "Pseudocaranx", "georgianus", species))

bruv_count  <- readRDS("data/raw/bruv_count_nsw.rds") %>% semi_join(bruv_samples, by = "sample_url") %>% fix_names()
bruv_length <- readRDS("data/raw/bruv_length_nsw.rds") %>% semi_join(bruv_samples, by = "sample_url") %>% fix_names()
rls_fish    <- readRDS("data/tidy/rls_fish.rds")

# Every taxon seen, with how often ----
seen <- bruv_count %>%
  group_by(across(all_of(key))) %>%
  summarise(bruv_total_maxn = sum(count), bruv_n_deployments = n_distinct(sample_url[count > 0]), .groups = "drop") %>%
  full_join(
    rls_fish %>% group_by(across(all_of(key))) %>% summarise(dive_total_count = sum(total), .groups = "drop"),
    by = key
  ) %>%
  left_join(
    bruv_length %>% group_by(across(all_of(key))) %>% summarise(bruv_n_measured = sum(count), .groups = "drop"),
    by = key
  ) %>%
  mutate(across(c(bruv_total_maxn, bruv_n_deployments, dive_total_count, bruv_n_measured), ~ replace_na(.x, 0)))

lh <- CheckEM::australia_life_history %>%
  distinct(family, genus, species, .keep_all = TRUE) %>%
  select(class, order, all_of(key), australian_common_name, rls_thermal_niche,
         fb_length_at_maturity_cm, fb_length_at_maturity_source, length_max_cm, fb_trophic_level)

taxa <- seen %>%
  left_join(lh, by = key) %>%
  mutate(scientific_name = paste(genus, species)) %>%
  arrange(desc(bruv_total_maxn), desc(dive_total_count))

fish <- filter(taxa, class %in% c("Actinopterygii", "Elasmobranchii"))

# Copy in answers already returned (in data/lookups/), so they aren't lost
with_answers <- function(new, file_name, answer_cols) {
  old <- read_confirmed(file_name)
  if (is.null(old)) return(mutate(new, !!!setNames(rep(list(NA_character_), length(answer_cols)), answer_cols)))
  join_by_cols <- intersect(c(key, "group"), intersect(names(new), names(old)))
  old <- select(old, all_of(join_by_cols), any_of(answer_cols))
  old <- old[!duplicated(old[join_by_cols]), ]
  for (col in setdiff(answer_cols, names(old))) old[[col]] <- NA_character_
  left_join(new, old, by = join_by_cols)
}

# 1. Thermal niches missing ----
thermal <- fish %>%
  filter(is.na(rls_thermal_niche)) %>%
  mutate(why_missing = if_else(str_detect(species, "^spp?\\.?$"), "genus-level record (no species)",
                               "no RLS thermal niche for this species")) %>%
  select(all_of(key), scientific_name, australian_common_name, why_missing,
         bruv_total_maxn, bruv_n_deployments, dive_total_count) %>%
  with_answers("nsw_thermal_niche.csv", c("thermal_niche_c", "comment"))

# 2. Size at maturity for the BLT candidates ----
# Same species rule as BLT in both metric scripts
blt <- fish %>%
  filter(fb_trophic_level > 2.8, length_max_cm > 40, class %in% "Actinopterygii",
         !order %in% c("Anguilliformes", "Ophidiiformes", "Notacanthiformes", "Syngnathiformes",
                       "Synbranchiformes", "Stomiiformes", "Siluriformes", "Saccopharyngiformes", "Osmeriformes",
                       "Osteoglossiformes", "Lophiiformes", "Lampriformes", "Beloniformes")) %>%
  mutate(in_blt_now = !is.na(fb_length_at_maturity_cm)) %>%
  arrange(in_blt_now, desc(bruv_n_measured), desc(bruv_total_maxn)) %>%
  select(all_of(key), scientific_name, australian_common_name,
         trophic_level = fb_trophic_level, length_max_cm,
         checkem_size_at_maturity_cm = fb_length_at_maturity_cm,
         checkem_maturity_source = fb_length_at_maturity_source,
         in_blt_now, bruv_total_maxn, bruv_n_measured, dive_total_count) %>%
  with_answers("nsw_size_at_maturity.csv", c("include_in_blt", "size_at_maturity_cm", "comment"))

# 3. Species in each group ----
groups <- species_group_rule(fish) %>%
  arrange(group, desc(bruv_total_maxn), desc(dive_total_count)) %>%
  select(group, all_of(key), scientific_name, australian_common_name,
         bruv_total_maxn, bruv_n_deployments, dive_total_count) %>%
  with_answers("nsw_species_groups.csv", c("keep_in_group", "comment"))

# Species added to a group in an earlier round (not caught by the rule)
earlier <- read_confirmed("nsw_species_groups.csv")
if (!is.null(earlier)) {
  added_before <- earlier %>%
    filter(yes(keep_in_group)) %>%
    anti_join(groups, by = c(key, "group")) %>%
    select(any_of(c("group", key, "scientific_name", "australian_common_name", "keep_in_group", "comment")))
  groups <- bind_rows(groups, added_before)
}

# 4. Names not in the CheckEM table ----
not_in_checkem <- taxa %>%
  filter(is.na(class)) %>%
  select(all_of(key), scientific_name, bruv_total_maxn, dive_total_count) %>%
  mutate(correct_name = NA_character_, comment = NA_character_)

# Write ----
write_csv(thermal,        file.path(out_dir, "nsw_thermal_niche.csv"),     na = "")
write_csv(blt,            file.path(out_dir, "nsw_size_at_maturity.csv"),  na = "")
write_csv(groups,         file.path(out_dir, "nsw_species_groups.csv"),    na = "")
write_csv(not_in_checkem, file.path(out_dir, "names_not_in_checkem.csv"),  na = "")

message("Written to ", out_dir, ": ",
        nrow(thermal), " species without a thermal niche, ",
        nrow(blt), " BLT candidates (", sum(!blt$in_blt_now), " without a size at maturity), ",
        nrow(groups), " species in groups, ",
        nrow(not_in_checkem), " names not in CheckEM")
