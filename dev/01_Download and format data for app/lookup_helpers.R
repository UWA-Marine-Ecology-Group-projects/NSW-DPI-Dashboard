#################################################################
# Fishery category, feeding type and trophic level for each taxon
#
# Sourced by 02_Create Metrics.R (BRUVs) and RLS/02_create_rls_metrics.R
# (Dive) so both methods classify taxa the same way.
#
# Lookups (in data/lookups/):
#   nsw_fishery_classification_2026_clean.csv  made by dev/00_clean_fishery_classification.R
#   nsw_feeding_type.csv                       made by dev/00_make_feeding_type_lookup.R,
#                                              then checked and edited by hand
#################################################################

# Fishery categories ----
fishery_lookup <- readr::read_csv(
  "data/lookups/nsw_fishery_classification_2026_clean.csv",
  show_col_types = FALSE
)

# Every name a taxon goes by in the list (its cleaned name and the original
# names), so data that uses an older or newer name still matches
# (e.g. RLS uses "Morwong fuscus", the list uses "Cheilodactylus fuscus")
fishery_aliases <- fishery_lookup %>%
  dplyr::mutate(alias = paste(scientific_name, dplyr::coalesce(original_names, ""), sep = "; ")) %>%
  tidyr::separate_rows(alias, sep = ";\\s*") %>%
  dplyr::filter(alias != "") %>%
  dplyr::mutate(alias = stringr::str_replace(alias, "\\s(sp|sp\\.|na)$", " spp")) %>%
  dplyr::distinct(alias, .keep_all = TRUE) %>%
  dplyr::select(alias, targeted, commercial_target, recreational_target)

# Feeding types ----
feeding_lookup <- readr::read_csv("data/lookups/nsw_feeding_type.csv", show_col_types = FALSE)

feeding_species <- feeding_lookup %>%
  dplyr::filter(!is.na(genus)) %>%
  dplyr::distinct(genus, species, .keep_all = TRUE) %>%
  dplyr::select(genus, species, feeding_type)

feeding_family <- feeding_lookup %>%
  dplyr::filter(is.na(genus)) %>%
  dplyr::distinct(family, .keep_all = TRUE) %>%
  dplyr::select(family, family_feeding_type = feeding_type)

# Trophic level (FishBase, from CheckEM) ----
trophic_species <- CheckEM::australia_life_history %>%
  dplyr::distinct(genus, species, .keep_all = TRUE) %>%
  dplyr::select(genus, species, fb_trophic_level)

trophic_genus <- CheckEM::australia_life_history %>%
  dplyr::filter(!is.na(fb_trophic_level)) %>%
  dplyr::group_by(genus) %>%
  dplyr::summarise(genus_trophic_level = mean(fb_trophic_level), .groups = "drop")

# Add traits to a table of taxa (needs family, genus, species columns) ----
# Fishery category: matched on the species name (or any of its other names),
#   then on a genus-level ("spp") row
# Feeding type: matched on genus + species, then the family default
# Trophic level: species value, then the genus average
add_taxon_traits <- function(taxa) {
  taxa %>%
    dplyr::mutate(
      .name       = paste(genus, species),
      .genus_name = paste(genus, "spp")
    ) %>%
    dplyr::left_join(fishery_aliases, by = c(".name" = "alias")) %>%
    dplyr::left_join(fishery_aliases %>% dplyr::rename(.genus_targeted = targeted,
                                                       .genus_commercial = commercial_target,
                                                       .genus_recreational = recreational_target),
                     by = c(".genus_name" = "alias")) %>%
    dplyr::mutate(
      .matched            = !is.na(targeted),
      targeted            = dplyr::if_else(.matched, targeted, .genus_targeted),
      commercial_target   = dplyr::if_else(.matched, commercial_target, .genus_commercial),
      recreational_target = dplyr::if_else(.matched, recreational_target, .genus_recreational)
    ) %>%
    dplyr::left_join(feeding_species, by = c("genus", "species")) %>%
    dplyr::left_join(feeding_family, by = "family") %>%
    dplyr::mutate(feeding_type = dplyr::coalesce(feeding_type, family_feeding_type)) %>%
    dplyr::left_join(trophic_species, by = c("genus", "species")) %>%
    dplyr::left_join(trophic_genus, by = "genus") %>%
    dplyr::mutate(trophic_level = dplyr::coalesce(fb_trophic_level, genus_trophic_level)) %>%
    dplyr::select(-.name, -.genus_name, -.genus_targeted, -.genus_commercial, -.genus_recreational,
                  -.matched, -family_feeding_type,
                  -fb_trophic_level, -genus_trophic_level)
}

# Metric ids for each category ----
fishery_metric_ids <- c(
  "Targeted"   = "targeted_abundance",
  "By-catch"   = "bycatch_abundance",
  "Non-target" = "nontarget_abundance"
)

feeding_metric_ids <- c(
  "herbivore"   = "herbivore_abundance",
  "planktivore" = "planktivore_abundance",
  "omnivore"    = "omnivore_abundance",
  "invertivore" = "invertivore_abundance",
  "piscivore"   = "piscivore_abundance"
)

# Snapper is left out of "targeted excluding snapper"
snapper_names <- c("Chrysophrys auratus", "Pagrus auratus")

# Targeted species split by who targets them (each fish counts in one group).
# The app shows these as panels of the targeted plots (not as metrics of their own).
# Targeted species with neither flag ticked are in no group.
target_groups <- c(both = "Recreational and commercial", rec_only = "Recreational only", comm_only = "Commercial only")

target_split_metric_id <- function(metric_id, group) {
  paste0(sub("_abundance$", "", metric_id), "_", group, "_abundance")
}

target_split_metric_ids <- c(
  target_split_metric_id("targeted_abundance", names(target_groups)),
  target_split_metric_id("targeted_no_snapper_abundance", names(target_groups))
)

# Metrics made from the species in each category: the abundance of each is
# calculated per sample; top-10 species plots are made for category_metric_names only
category_metric_names <- c(unname(fishery_metric_ids), "targeted_no_snapper_abundance", unname(feeding_metric_ids))

# Targeted taxa with the rec/commercial group metric they count towards
target_split_rows <- function(taxa_with_traits, metric_id) {
  taxa_with_traits %>%
    dplyr::filter(targeted %in% "Targeted") %>%
    dplyr::mutate(group = dplyr::case_when(
      recreational_target %in% "Yes" & commercial_target %in% "Yes" ~ "both",
      recreational_target %in% "Yes" ~ "rec_only",
      commercial_target %in% "Yes"   ~ "comm_only"
    )) %>%
    dplyr::filter(!is.na(group)) %>%
    dplyr::mutate(metric = target_split_metric_id(metric_id, group))
}

# Long table: which category metrics each taxon counts towards ----
taxon_categories <- function(taxa_with_traits) {
  dplyr::bind_rows(
    taxa_with_traits %>%
      dplyr::filter(!is.na(targeted)) %>%
      dplyr::mutate(metric = unname(fishery_metric_ids[targeted])),
    taxa_with_traits %>%
      dplyr::filter(targeted %in% "Targeted", !paste(genus, species) %in% snapper_names) %>%
      dplyr::mutate(metric = "targeted_no_snapper_abundance"),
    taxa_with_traits %>%
      dplyr::filter(!is.na(feeding_type)) %>%
      dplyr::mutate(metric = unname(feeding_metric_ids[feeding_type])),
    target_split_rows(taxa_with_traits, "targeted_abundance"),
    target_split_rows(dplyr::filter(taxa_with_traits, !paste(genus, species) %in% snapper_names),
                      "targeted_no_snapper_abundance")
  ) %>%
    dplyr::filter(!is.na(metric)) %>%
    dplyr::distinct(family, genus, species, metric)
}

# Print how much of the data each lookup covers ----
report_trait_coverage <- function(counts_with_traits, count_col, label) {
  n <- counts_with_traits[[count_col]]
  pct <- function(ok) round(100 * sum(n[ok], na.rm = TRUE) / sum(n, na.rm = TRUE), 1)
  message(label, ": share of fish with a fishery category ", pct(!is.na(counts_with_traits$targeted)),
          "%, feeding type ", pct(!is.na(counts_with_traits$feeding_type)),
          "%, trophic level ", pct(!is.na(counts_with_traits$trophic_level)), "%")
  missing <- counts_with_traits %>%
    dplyr::filter(is.na(targeted)) %>%
    dplyr::group_by(family, genus, species) %>%
    dplyr::summarise(n = sum(.data[[count_col]], na.rm = TRUE), .groups = "drop") %>%
    dplyr::arrange(dplyr::desc(n))
  message("Taxa with no fishery category (most abundant first):")
  print(utils::head(missing, 15))
}
