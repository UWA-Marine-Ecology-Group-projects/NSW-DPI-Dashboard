#################################################################
# Habitat around each NSW BRUV, for the Habitat map in the app
#
# Based on the CheckEM workflow "Format & visualise habitat data"
# (https://globalarchivemanual.github.io/CheckEM/articles/r-workflows/format-visualise-habitat.html)
# with these changes for this data:
#   - Points that aren't habitat (unscorable, fish, mobile invertebrates,
#     substrate without a level 3 class) are dropped before the totals, so
#     they don't count towards the proportions. In the workflow they become
#     an NA class that still counts in total_points_annotated.
#   - Ascidians and barnacles count as sessile invertebrates (the workflow
#     has no class for them).
#   - No "reef" column: it is the sum of other classes, so in a pie chart it
#     would count those points twice.
#
# Reads:  data/raw/benthos_raw.RDS, data/raw/relief_raw.RDS
#         (national BRUV synthesis from GlobalArchive, matched by sample_url)
#         app_data/nsw_bruv_data.Rdata (run 02_Create Metrics.R first)
# Writes: app_data/nsw_bruv_habitat.rds, one row per NSW BRUV with habitat
#################################################################

library(dplyr)
library(tidyr)

# NSW BRUVs in the app, with bioregion, status and location ----
load("app_data/nsw_bruv_data.Rdata")
bruvs <- sf::st_drop_geometry(nsw_bruv_data$bruv_metadata) %>%
  dplyr::distinct(sample_url, campaignid, sample, date, bioregion, status, longitude_dd, latitude_dd)

# Habitat classes in the app (pie order)
habitat_classes <- c(
  "Macroalgae",
  "Seagrasses",
  "Sessile invertebrates",
  "Consolidated (hard)",
  "Unconsolidated (soft)"
)

# Broad habitat classes ----
benthos <- readRDS("data/raw/benthos_raw.RDS") %>%
  dplyr::filter(sample_url %in% bruvs$sample_url) %>%
  dplyr::mutate(habitat = dplyr::case_when(
    level_2 %in% "Macroalgae" ~ "Macroalgae",
    level_2 %in% "Seagrasses" ~ "Seagrasses",
    level_2 %in% c("Sponges", "Cnidaria", "Bryozoa", "Ascidians", "Sessile invertebrates") ~ "Sessile invertebrates",
    level_2 %in% "Crustacea" & level_3 %in% "Barnacles" ~ "Sessile invertebrates",
    level_2 %in% "Substrate" & level_3 %in% "Consolidated (hard)" ~ "Consolidated (hard)",
    level_2 %in% "Substrate" & level_3 %in% "Unconsolidated (soft)" ~ "Unconsolidated (soft)"
    # anything else (unscorable, fish, mobile invertebrates, substrate
    # without a level 3 class) is not habitat: NA, dropped below
  ))

# What was left out, so it can be checked
dropped <- benthos %>%
  dplyr::filter(is.na(habitat)) %>%
  dplyr::count(level_2, level_3, wt = count, name = "points", sort = TRUE)
message("Points left out of the habitat classes: ", sum(dropped$points),
        " of ", sum(benthos$count))
print(dropped)

# Proportion of each class per BRUV ----
habitat <- benthos %>%
  dplyr::filter(!is.na(habitat)) %>%
  dplyr::group_by(sample_url, habitat) %>%
  dplyr::summarise(points = sum(count), .groups = "drop") %>%
  dplyr::group_by(sample_url) %>%
  dplyr::mutate(n_points = sum(points), proportion = points / n_points) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(habitat = factor(habitat, levels = habitat_classes)) %>%
  dplyr::select(sample_url, n_points, habitat, proportion) %>%
  tidyr::complete(tidyr::nesting(sample_url, n_points), habitat, fill = list(proportion = 0)) %>%
  tidyr::pivot_wider(names_from = habitat, values_from = proportion)

# Relief (0 = flat to 5 = exceptional): mean and SD of the points per BRUV ----
relief <- readRDS("data/raw/relief_raw.RDS") %>%
  dplyr::filter(sample_url %in% bruvs$sample_url, !is.na(level_5)) %>%
  tidyr::uncount(count) %>%
  dplyr::group_by(sample_url) %>%
  dplyr::summarise(
    mean_relief = mean(as.numeric(level_5)),
    sd_relief   = stats::sd(as.numeric(level_5)),
    n_relief    = dplyr::n(),
    .groups = "drop"
  )

# Join to the BRUVs ----
nsw_bruv_habitat <- bruvs %>%
  dplyr::inner_join(habitat, by = "sample_url") %>%
  dplyr::left_join(relief, by = "sample_url") %>%
  dplyr::arrange(bioregion, campaignid, sample)

# Checks ----
sums <- rowSums(nsw_bruv_habitat[habitat_classes])
stopifnot(all(abs(sums - 1) < 1e-9))

message("BRUVs with habitat: ", nrow(nsw_bruv_habitat), " of ", nrow(bruvs))
print(nsw_bruv_habitat %>%
        dplyr::count(bioregion, name = "with_habitat") %>%
        dplyr::left_join(dplyr::count(bruvs, bioregion, name = "bruvs"), by = "bioregion"))

saveRDS(nsw_bruv_habitat, "app_data/nsw_bruv_habitat.rds")
