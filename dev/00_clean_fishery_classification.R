#################################################################
# Clean the NSW reef species fishery classification (2026)
#
# Input:  data/lookups/NSW_reef_species_fishery_classification_2026.csv
#         (the original list, kept unchanged)
# Output: data/lookups/nsw_fishery_classification_2026_clean.csv
#         One row per taxon, named as in the CheckEM life history (the names
#         the BRUV data uses), with a note of every change from the original.
#
# What it does:
#   1. Merges synonym and spelling pairs to the CheckEM name
#   2. Fixes misspelt names and family typos
#   3. Writes genus-level records ("sp", "sp.", "na") as "spp", as in the data
#   4. Drops anything that isn't a fish (octopus, cuttlefish, squid, lobster,
#      dolphin)
#   5. Adds genus-level ("spp") rows for genera whose species all share one
#      category, so records like Pseudocaranx spp get a category
#
# Re-run whenever the original list changes. The metric scripts read the
# cleaned file.
#################################################################

library(dplyr)
library(stringr)
library(readr)

life_history <- CheckEM::australia_life_history

original <- read_csv(
  "data/lookups/NSW_reef_species_fishery_classification_2026.csv",
  show_col_types = FALSE
)

# 1-2. Synonyms and misspellings -> CheckEM name ----
name_fixes <- tribble(
  ~scientific_name,              ~new_name,                    ~reason,
  "Aetobatus occelatus",         "Aetobatus ocellatus",        "spelling",
  "Asymbolis analis",            "Asymbolus analis",           "spelling",
  "Coris sandageri",             "Coris sandeyeri",            "spelling",
  "Suezichthys arquartus",       "Suezichthys arquatus",       "spelling",
  "Meuschenia scaber",           "Meuschenia scabra",          "spelling (CheckEM name)",
  "Ophthalmolepis lineolata",    "Ophthalmolepis lineolatus",  "spelling (CheckEM name)",
  "Latropiscis purpurissata",    "Latropiscis purpurissatus",  "spelling (CheckEM name)",
  "Aulopus purpurissatus",       "Latropiscis purpurissatus",  "synonym",
  "Dasyatis brevicaudata",       "Bathytoshia brevicaudata",   "synonym",
  "Odax acroptilus",             "Heteroscarus acroptilus",    "synonym",
  "Odax cyanomelas",             "Olisthops cyanomelas",       "synonym",
  "Morwong fuscus",              "Cheilodactylus fuscus",      "synonym",
  "Tetricus octopus",            "Octopus tetricus",           "synonym"
)

not_fish_families <- c("Octopodidae", "Sepiidae", "Loliginidae", "Palinuridae", "Delphinidae")

classification_cols <- c("commercial_target", "recreational_target", "fishery_importance", "targeted")

# Add a note to the change log
add_note <- function(x, note) if_else(is.na(x), note, paste0(x, "; ", note))

renamed <- original %>%
  mutate(original_name = scientific_name) %>%
  left_join(name_fixes, by = "scientific_name") %>%
  mutate(
    scientific_name = coalesce(new_name, scientific_name),
    change = if_else(!is.na(reason), paste0(reason, ": ", original_name), NA_character_),

    # 3. Genus-level records written as "spp"
    genus   = word(scientific_name, 1),
    species = word(scientific_name, 2),
    change  = if_else(species %in% c("sp", "sp.", "na"),
                      add_note(change, paste0("genus-level name: ", original_name)),
                      change),
    species = if_else(species %in% c("sp", "sp.", "na"), "spp", species),
    scientific_name = paste(genus, species)
  ) %>%
  select(-new_name, -reason)

# Family and class from CheckEM where the taxon is there (fixes family typos)
lh_taxa <- life_history %>%
  distinct(genus, species, .keep_all = TRUE) %>%
  select(genus, species, lh_family = family, class)

lh_genera <- life_history %>%
  distinct(genus, .keep_all = TRUE) %>%
  select(genus, genus_family = family, genus_class = class)

renamed <- renamed %>%
  left_join(lh_taxa, by = c("genus", "species")) %>%
  left_join(lh_genera, by = "genus") %>%
  mutate(
    new_family = coalesce(lh_family, genus_family, family),
    change = if_else(new_family != family,
                     add_note(change, paste0("family: ", family, " -> ", new_family)),
                     change),
    family = new_family,
    class  = coalesce(class, genus_class)
  ) %>%
  select(-lh_family, -genus_family, -new_family, -genus_class)

# 4. Fish only ----
dropped_not_fish <- renamed %>%
  filter(family %in% not_fish_families | (!is.na(class) & !class %in% c("Actinopterygii", "Elasmobranchii")))

fish <- renamed %>%
  anti_join(dropped_not_fish, by = "original_name")

# 1. Merge rows that now share a name ----
# Check merged rows agree; if not, keep the row whose original name was the
# CheckEM name (else the one with the larger total MaxN)
conflicts <- fish %>%
  group_by(scientific_name) %>%
  filter(n() > 1) %>%
  summarise(across(all_of(classification_cols), n_distinct), .groups = "drop") %>%
  filter(if_any(all_of(classification_cols), ~ .x > 1))

clean <- fish %>%
  group_by(scientific_name) %>%
  arrange(desc(original_name == scientific_name), desc(total_maxn), .by_group = TRUE) %>%
  summarise(
    family  = first(family),
    genus   = first(genus),
    species = first(species),
    total_maxn = sum(total_maxn, na.rm = TRUE),
    across(all_of(classification_cols), first),
    original_names = paste(unique(original_name), collapse = "; "),
    change = paste(na.omit(unique(change)), collapse = "; "),
    .groups = "drop"
  ) %>%
  mutate(change = if_else(str_detect(original_names, ";"),
                          paste0("merged: ", original_names, if_else(change == "", "", paste0("; ", change))),
                          change))

# 5. Genus-level rows where every species in the genus agrees ----
genus_rows <- clean %>%
  filter(species != "spp") %>%
  group_by(family, genus) %>%
  filter(n_distinct(targeted) == 1, n_distinct(fishery_importance) == 1,
         n_distinct(commercial_target) == 1, n_distinct(recreational_target) == 1) %>%
  summarise(across(all_of(classification_cols), first), .groups = "drop") %>%
  mutate(
    species = "spp",
    scientific_name = paste(genus, species),
    total_maxn = NA_real_,
    original_names = NA_character_,
    change = "added: genus-level row (all species in the genus share this category)"
  ) %>%
  anti_join(clean, by = "scientific_name")

clean <- bind_rows(clean, genus_rows) %>%
  mutate(change = na_if(change, "")) %>%
  select(scientific_name, family, genus, species, all_of(classification_cols),
         total_maxn, original_names, change) %>%
  arrange(family, genus, species)

# Checks ----
message("Original rows: ", nrow(original), " -> clean rows: ", nrow(clean))
message("Dropped (not fish): ", paste(dropped_not_fish$original_name, collapse = ", "))
if (nrow(conflicts) > 0) {
  message("Merged names whose categories disagreed (kept the CheckEM-named row): ",
          paste(conflicts$scientific_name, collapse = ", "))
}
stopifnot(!any(duplicated(clean$scientific_name)))

write_csv(clean, "data/lookups/nsw_fishery_classification_2026_clean.csv", na = "")
