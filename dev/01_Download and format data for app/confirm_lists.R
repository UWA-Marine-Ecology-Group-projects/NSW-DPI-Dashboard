#################################################################
# Values confirmed by DPIRD: thermal niches, sizes at maturity and the
# species in each group
#
# Sourced by 02_Create Metrics.R (BRUVs) and RLS/02_create_rls_metrics.R
# (Dive) so both methods use the same values.
#
# Round trip:
#   1. 00_export_lists_to_confirm.R writes the lists to outputs/to_confirm/
#   2. Collaborators fill in the empty columns and send the files back
#   3. Save each returned file in data/lookups/ under the same name:
#        data/lookups/nsw_thermal_niche.csv
#        data/lookups/nsw_size_at_maturity.csv
#        data/lookups/nsw_species_groups.csv
#   4. Re-run the metric scripts: the values below are read from those files.
# A file that isn't in data/lookups/ yet is skipped, so the scripts run
# with CheckEM's values until it is returned.
#################################################################

confirm_dir <- "data/lookups"

# Read a returned list with every column as text, so an empty column
# doesn't change type
read_confirmed <- function(file_name) {
  path <- file.path(confirm_dir, file_name)
  if (!file.exists(path)) {
    message("No ", path, " yet: using CheckEM's values")
    return(NULL)
  }
  readr::read_csv(path, col_types = readr::cols(.default = "c"), na = c("", "NA")) %>%
    dplyr::mutate(dplyr::across(dplyr::everything(), stringr::str_trim))
}

yes <- function(x) toupper(dplyr::coalesce(x, "")) %in% c("Y", "YES", "TRUE")
no  <- function(x) toupper(dplyr::coalesce(x, "")) %in% c("N", "NO", "FALSE")

# Life-history table with the confirmed values filled in ----
# - thermal_niche_c fills rls_thermal_niche (used by CheckEM::create_cti())
# - size_at_maturity_cm fills fb_length_at_maturity_cm (used for BLT and ALT)
# - include_in_blt = N removes a species from BLT and ALT
nsw_life_history <- function(life_history = CheckEM::australia_life_history) {
  lh <- life_history
  key <- c("family", "genus", "species")

  niches <- read_confirmed("nsw_thermal_niche.csv")
  if (!is.null(niches)) {
    niches <- niches %>%
      dplyr::mutate(thermal_niche_c = suppressWarnings(as.numeric(thermal_niche_c))) %>%
      dplyr::filter(!is.na(thermal_niche_c)) %>%
      dplyr::distinct(family, genus, species, .keep_all = TRUE) %>%
      dplyr::select(dplyr::all_of(key), thermal_niche_c)

    lh <- lh %>%
      dplyr::left_join(niches, by = key) %>%
      dplyr::mutate(rls_thermal_niche = dplyr::coalesce(thermal_niche_c, rls_thermal_niche)) %>%
      dplyr::select(-thermal_niche_c)

    message(nrow(niches), " thermal niches filled from nsw_thermal_niche.csv")
    unmatched <- dplyr::anti_join(niches, life_history, by = key)
    if (nrow(unmatched) > 0) {
      message("Not in the CheckEM table, so not used: ",
              paste(unmatched$genus, unmatched$species, collapse = ", "))
    }
  }

  maturity <- read_confirmed("nsw_size_at_maturity.csv")
  if (!is.null(maturity)) {
    maturity <- maturity %>%
      dplyr::mutate(size_at_maturity_cm = suppressWarnings(as.numeric(size_at_maturity_cm))) %>%
      dplyr::distinct(family, genus, species, .keep_all = TRUE) %>%
      dplyr::select(dplyr::all_of(key), size_at_maturity_cm, include_in_blt)

    lh <- lh %>%
      dplyr::left_join(maturity, by = key) %>%
      dplyr::mutate(
        fb_length_at_maturity_cm = dplyr::coalesce(size_at_maturity_cm, fb_length_at_maturity_cm),
        fb_length_at_maturity_cm = dplyr::if_else(no(include_in_blt), NA_real_, fb_length_at_maturity_cm)
      ) %>%
      dplyr::select(-size_at_maturity_cm, -include_in_blt)

    message(sum(!is.na(maturity$size_at_maturity_cm)), " sizes at maturity filled and ",
            sum(no(maturity$include_in_blt)), " species left out of BLT, from nsw_size_at_maturity.csv")
  }

  lh
}

# Species groups ----
# Metric id for each group, as named in the confirm list
group_metric_ids <- c(
  "Elasmobranchs" = "elasmobranch_abundance",
  "Wrasses"       = "wrasse_abundance",
  "Sparids"       = "sparid_abundance",
  "Morwongs"      = "morwong_abundance"
)

# Starting rule, by class and family:
#   - Elasmobranchs: class Elasmobranchii (sharks and rays)
#   - Wrasses: Labridae (and Odacidae, if listed separately)
#   - Sparids: Sparidae
#   - Morwongs: Cheilodactylidae, plus Latridae morwongs (not the trumpeters
#     Latris, Latridopsis and Mendosoma)
species_group_rule <- function(taxa) {
  taxa %>%
    dplyr::mutate(group = dplyr::case_when(
      class %in% "Elasmobranchii" ~ "Elasmobranchs",
      family %in% c("Labridae", "Odacidae") ~ "Wrasses",
      family %in% "Sparidae" ~ "Sparids",
      family %in% "Cheilodactylidae" ~ "Morwongs",
      family %in% "Latridae" & !genus %in% c("Latris", "Latridopsis", "Mendosoma") ~ "Morwongs"
    )) %>%
    dplyr::filter(!is.na(group))
}

# Species in each group: the rule, then the confirmed list's changes
# (keep_in_group = N drops a species from its group; a row with a group and
# keep_in_group = Y adds one). Returns family, genus, species and the metric id.
# taxa needs class, family, genus and species (e.g. the life-history table,
# or the distinct taxa in the RLS data).
nsw_species_groups <- function(taxa) {
  key <- c("family", "genus", "species")
  groups <- species_group_rule(taxa) %>% dplyr::distinct(family, genus, species, group)

  edits <- read_confirmed("nsw_species_groups.csv")
  if (!is.null(edits)) {
    unknown <- setdiff(stats::na.omit(unique(edits$group)), names(group_metric_ids))
    if (length(unknown) > 0) message("Unknown group names in nsw_species_groups.csv, ignored: ", paste(unknown, collapse = ", "))

    dropped <- dplyr::filter(edits, no(keep_in_group))
    added   <- dplyr::filter(edits, yes(keep_in_group), group %in% names(group_metric_ids))

    groups <- groups %>%
      dplyr::anti_join(dropped, by = c(key, "group")) %>%
      dplyr::bind_rows(dplyr::select(added, dplyr::all_of(key), group)) %>%
      dplyr::distinct()

    message(nrow(dropped), " species dropped from and ",
            nrow(dplyr::anti_join(added, species_group_rule(taxa), by = c(key, "group"))),
            " added to the groups, from nsw_species_groups.csv")
  }

  groups %>%
    dplyr::mutate(group = unname(group_metric_ids[group])) %>%
    dplyr::select(dplyr::all_of(key), group)
}
