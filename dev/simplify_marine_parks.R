#################################################################
# Simplify the marine park polygons used in the app maps
#
# Every Leaflet map in the app (overview, survey effort, species and one
# per metric tab) draws the NSW state and Commonwealth marine park
# polygons. The full-resolution files in data/spatial/ are large
# (nsw_state_mp.RDS is ~6.5 MB), so each map would send megabytes to the browser.
#
# This script crops both layers to the NSW coast (not Lord Howe Island), keeps
# only the columns the maps use, and simplifies the outlines. global.R
# loads the simplified files from app_data/spatial/.
#
# Run it once, and again whenever the source polygons change.
#################################################################

library(sf)
library(dplyr)

sf::sf_use_s2(FALSE) # planar cropping is fine at this scale

# Outlines are simplified to within this many metres of the original.
# Increase for smaller files, decrease if small reserves look wrong.
tolerance_m <- 30

# NSW coast (Lord Howe Island not included). The app's maps are locked to
# this same box (nsw_map_bounds in server.R).
nsw_bbox <- sf::st_bbox(
  c(xmin = 148.8, ymin = -38, xmax = 155, ymax = -27.6),
  crs = sf::st_crs(4326)
)

count_vertices <- function(x) {
  g <- sf::st_geometry(sf::st_as_sf(x))
  if (any(sf::st_is(g, "GEOMETRYCOLLECTION"))) g <- sf::st_collection_extract(g, "POLYGON")
  nrow(sf::st_coordinates(g))
}

simplify_parks <- function(x, keep_cols) {
  x %>%
    sf::st_as_sf() %>%
    sf::st_transform(4326) %>%
    sf::st_make_valid() %>%
    sf::st_crop(nsw_bbox) %>%
    dplyr::select(dplyr::all_of(keep_cols)) %>%
    sf::st_transform(3308) %>% # NSW Lambert (metres) for the tolerance
    sf::st_simplify(preserveTopology = TRUE, dTolerance = tolerance_m) %>%
    sf::st_make_valid() %>%
    sf::st_collection_extract("POLYGON") %>% # drop stray lines/points from cropping
    sf::st_cast("MULTIPOLYGON") %>%
    sf::st_transform(4326) %>%
    dplyr::filter(!sf::st_is_empty(.))
}

# State marine parks (NSW, from CAPAD) ----
state_mp <- readRDS("data/spatial/nsw_state_mp.RDS")
state_mp_simple <- simplify_parks(state_mp, keep_cols = c("zone_type", "comments"))

# Commonwealth marine parks ----
commonwealth_mp <- readRDS("data/spatial/commonwealth.mp.RDS")
commonwealth_mp_simple <- simplify_parks(commonwealth_mp, keep_cols = c("zone", "ZoneName"))

# Check the size reduction ----
message("State parks: ", count_vertices(sf::st_as_sf(state_mp)), " -> ",
        count_vertices(state_mp_simple), " vertices")
message("Commonwealth parks: ", count_vertices(sf::st_as_sf(commonwealth_mp)), " -> ",
        count_vertices(commonwealth_mp_simple), " vertices")

# Every zone type should still be there
setdiff(unique(state_mp$zone_type), unique(state_mp_simple$zone_type))
setdiff(unique(sf::st_as_sf(commonwealth_mp)$zone), unique(commonwealth_mp_simple$zone))

# Quick visual check
plot(sf::st_geometry(state_mp_simple), col = "lightblue", border = "grey40")

# Save for the app ----
saveRDS(state_mp_simple, "app_data/spatial/nsw_state_mp_simplified.RDS")
saveRDS(commonwealth_mp_simple, "app_data/spatial/commonwealth_mp_simplified.RDS")

file.size(c(
  "data/spatial/nsw_state_mp.RDS",
  "app_data/spatial/nsw_state_mp_simplified.RDS",
  "data/spatial/commonwealth.mp.RDS",
  "app_data/spatial/commonwealth_mp_simplified.RDS"
)) / 1e6 # MB
