#################################################################
# Make the feeding-type lookup (first draft for checking by hand)
#
# Output: data/lookups/nsw_feeding_type.csv
#   One row per taxon seen on NSW BRUVs or dive transects, plus one
#   "family default" row per family (species = NA), used for taxa that are not
#   listed (e.g. new species, or "Unknown spp").
#
# Feeding types: herbivore, planktivore, omnivore, invertivore, piscivore
#
# Where each type comes from (the `source` column), in this order:
#   1. "hand-filled": species without an RLS trophic group, filled from
#      family-level diet knowledge. CHECK THESE.
#   2. "RLS trophic group": the species' RLS group in the CheckEM life history,
#      mapped as below
#   3. "family default": the family's most common RLS group, or a hand-filled
#      family type where the family has no RLS groups
#
# RLS trophic group -> feeding type:
#   Browsing / scraping herbivore -> herbivore
#   planktivore                   -> planktivore
#   benthic invertivore           -> invertivore
#   higher carnivore              -> piscivore
#   generalist carnivore          -> omnivore
#
# The CSV is meant to be edited by hand. This script will NOT overwrite an
# existing CSV unless overwrite <- TRUE, so your edits are safe.
#################################################################

library(dplyr)
library(tidyr)
library(readr)
library(stringr)

overwrite <- FALSE
out_file <- "data/lookups/nsw_feeding_type.csv"

if (file.exists(out_file) && !overwrite) {
  stop(out_file, " already exists. Set overwrite <- TRUE to rebuild it (your edits would be lost).")
}

life_history <- CheckEM::australia_life_history

rls_to_feeding <- c(
  "Browsing herbivore"   = "herbivore",
  "Scraping herbivore"   = "herbivore",
  "planktivore"          = "planktivore",
  "benthic invertivore"  = "invertivore",
  "higher carnivore"     = "piscivore",
  "generalist carnivore" = "omnivore"
)

# Taxa seen in the NSW data ----
fishes <- life_history %>%
  filter(class %in% c("Actinopterygii", "Elasmobranchii")) %>%
  distinct(family, genus, species)

bruv_taxa <- readRDS("data/raw/bruv_count_nsw.rds") %>%
  semi_join(fishes, by = c("family", "genus", "species")) %>%
  group_by(family, genus, species) %>%
  summarise(bruv_maxn = sum(count, na.rm = TRUE), .groups = "drop")

dive_taxa <- readRDS("data/tidy/rls_fish.rds") %>%
  filter(class %in% c("Actinopterygii", "Elasmobranchii")) %>%
  group_by(family, genus, species) %>%
  summarise(dive_count = sum(total, na.rm = TRUE), .groups = "drop")

taxa <- full_join(bruv_taxa, dive_taxa, by = c("family", "genus", "species")) %>%
  mutate(across(c(bruv_maxn, dive_count), ~ replace_na(.x, 0)))

# Traits from CheckEM, matched on genus + species (families differ between
# the BRUV and RLS taxonomies for some species)
traits <- life_history %>%
  distinct(genus, species, .keep_all = TRUE) %>%
  select(genus, species, rls_trophic_group, fb_trophic_level)

# 1. Hand-filled species (no RLS trophic group) ----
hand_species <- tribble(
  ~genus,            ~species,          ~feeding_type,  ~note,
  # Large abundant species: these drive the feeding metrics, check first
  "Atypichthys",     "strigatus",       "omnivore",     "Mado: zooplankton, benthic invertebrates and algae (often classed planktivore)",
  "Atypichthys",     "latus",           "omnivore",     "as Mado",
  "Meuschenia",      "scabra",          "omnivore",     "velvet leatherjacket: invertebrates and algae",
  "Girella",         "tricuspidata",    "herbivore",    "luderick: algae",
  "Girella",         "elevata",         "herbivore",    "rock blackfish: algae",
  "Girella",         "zebra",           "herbivore",    "zebrafish: algae",
  "Olisthops",       "cyanomelas",      "herbivore",    "herring cale: algae",
  "Neoodax",         "balteatus",       "omnivore",     "little weed whiting: invertebrates and algae",
  "Microcanthus",    "joyceae",         "omnivore",     "stripey: algae and invertebrates",
  "Microcanthus",    "strigatus",       "omnivore",     "stripey: algae and invertebrates",
  "Hyporhamphus",    "australis",       "omnivore",     "garfish: seagrass and zooplankton",
  "Morwong",         "fuscus",          "invertivore",  "red morwong (as Cheilodactylus)",
  "Atractoscion",    "atelodus",        "piscivore",    "teraglin",
  "Carcharias",      "taurus",          "piscivore",    "grey nurse shark",
  "Trygonorrhina",   "fasciata",        "invertivore",  "fiddler ray",
  "Aptychotrema",    "rostrata",        "invertivore",  "shovelnose ray",
  "Choerodon",       "venustus",        "invertivore",  "venus tuskfish",
  "Bodianus",        "izuensis",        "invertivore",  "pigfish",
  # Planktivores
  "Pseudanthias",    "squamipinnis",    "planktivore",  "anthias",
  "Pseudanthias",    "fasciata",        "planktivore",  "anthias",
  "Pseudanthias",    "hypselosoma",     "planktivore",  "anthias",
  "Ambassis",        "jacksoniensis",   "planktivore",  "glassfish",
  "Limnichthys",     "fasciatus",       "planktivore",  "sand diver",
  "Ostorhinchus",    "properuptus",     "planktivore",  "cardinalfish",
  "Chromis",         "kennensis",       "planktivore",  "puller",
  "Pycnochromis",    "vanderbilti",     "planktivore",  "puller",
  "Herklotsichthys", "castelnaui",      "planktivore",  "herring",
  "Optivus",         "agastos",         "planktivore",  "roughy",
  "Parapriacanthus", "elongatus",       "planktivore",  "sweeper",
  "Heteropriacanthus", "carolinus",     "planktivore",  "bigeye: nocturnal zooplankton",
  "Leptatherina",    "presbyteroides",  "planktivore",  "hardyhead",
  "Lepidoperca",     "caesiopercula",   "planktivore",  "basslet",
  "Solegnathus",     "spinosissimus",   "planktivore",  "pipehorse: small crustaceans",
  # Invertivores
  "Enneapterygius",  "similis",         "invertivore",  "triplefin",
  "Enneapterygius",  "rufopileus",      "invertivore",  "triplefin",
  "Enneapterygius",  "atrogulare",      "invertivore",  "triplefin",
  "Trinorfolkia",    "clarkei",         "invertivore",  "triplefin",
  "Istigobius",      "hoesei",          "invertivore",  "goby",
  "Parupeneus",      "ciliatus",        "invertivore",  "goatfish",
  "Upeneus",         "australiae",      "invertivore",  "goatfish",
  "Scorpaenodes",    "evides",          "invertivore",  "scorpionfish",
  "Stethojulis",     "trilineata",      "invertivore",  "wrasse",
  "Cochleoceps",     "orientalis",      "invertivore",  "clingfish",
  "Thamnaconus",     "degeni",          "invertivore",  "leatherjacket",
  "Aetobatus",       "ocellatus",       "invertivore",  "eagle ray: molluscs",
  "Myliobatis",      "hamlyni",         "invertivore",  "eagle ray",
  "Rhinoptera",      "neglecta",        "invertivore",  "cownose ray",
  "Lactoria",        "fornasini",       "invertivore",  "cowfish",
  "Tetrosomus",      "reipublicae",     "invertivore",  "turretfish",
  "Parapercis",      "nebulosa",        "invertivore",  "grubfish",
  "Arothron",        "firmamentum",     "invertivore",  "toadfish",
  "Mustelus",        "antarcticus",     "invertivore",  "gummy shark: crustaceans and cephalopods",
  "Parascyllium",    "collare",         "invertivore",  "carpetshark",
  "Dentiraja",       "australis",       "invertivore",  "skate: crustaceans",
  # Omnivores
  "Parablennius",    "laticlavius",     "omnivore",     "blenny: invertebrates and algae",
  "Petroscirtes",    "lupus",           "omnivore",     "blenny",
  "Abudefduf",       "whitleyi",        "omnivore",     "sergeant",
  "Aluterus",        "monoceros",       "omnivore",     "leatherjacket",
  "Myxus",           "elongatus",       "omnivore",     "mullet: detritus, algae and invertebrates",
  # Herbivores
  "Scarus",          "ghobban",         "herbivore",    "parrotfish",
  "Scarus",          "chameleon",       "herbivore",    "parrotfish",
  # Piscivores
  "Ferdauia",        "ferdau",          "piscivore",    "trevally",
  "Ferdauia",        "orthogrammus",    "piscivore",    "trevally",
  "Platycaranx",     "chrysophrys",     "piscivore",    "trevally",
  "Carcharhinus",    "limbatus",        "piscivore",    "whaler shark",
  "Carcharodon",     "carcharias",      "piscivore",    "white shark",
  "Notorynchus",     "cepedianus",      "piscivore",    "sevengill shark",
  "Galeorhinus",     "galeus",          "piscivore",    "school shark",
  "Pristiophorus",   "cirratus",        "piscivore",    "sawshark",
  "Asymbolus",       "analis",          "piscivore",    "catshark (as RLS treats small sharks: higher carnivore)",
  "Asymbolus",       "rubiginosus",     "piscivore",    "catshark",
  "Figaro",          "boardmani",       "piscivore",    "catshark",
  "Anguilla",        "australis",       "piscivore",    "eel",
  "Lutjanus",        "adetii",          "piscivore",    "hussar",
  "Cyttus",          "australis",       "piscivore",    "dory",
  "Pseudorhombus",   "arsius",          "piscivore",    "flounder",
  "Platycephalus",   "caeruleopunctatus", "piscivore",  "flathead",
  "Platycephalus",   "grandispinis",    "piscivore",    "flathead",
  "Thysanophrys",    "cirronasus",      "piscivore",    "flathead"
)

# 3. Family defaults ----
# Most common RLS group in each family (Australia-wide), then hand-filled
# families that have no RLS groups
family_from_rls <- life_history %>%
  filter(!is.na(rls_trophic_group)) %>%
  count(family, rls_trophic_group) %>%
  group_by(family) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  transmute(family, feeding_type = unname(rls_to_feeding[rls_trophic_group]),
            source = "family default (most common RLS group)")

family_by_hand <- tribble(
  ~family,            ~feeding_type,
  "Girellidae",       "herbivore",
  "Microcanthidae",   "omnivore",
  "Hemiramphidae",    "omnivore",
  "Clupeidae",        "planktivore",
  "Tripterygiidae",   "invertivore",
  "Gobiidae",         "invertivore",
  "Ambassidae",       "planktivore",
  "Creediidae",       "planktivore",
  "Atherinidae",      "planktivore",
  "Priacanthidae",    "planktivore",
  "Gobiesocidae",     "invertivore",
  "Clinidae",         "invertivore",
  "Mugilidae",        "omnivore",
  "Odacidae",         "herbivore",
  "Scaridae",         "herbivore",
  "Cyttidae",         "piscivore",
  "Carchariidae",     "piscivore",
  "Lamnidae",         "piscivore",
  "Hexanchidae",      "piscivore",
  "Pentanchidae",     "piscivore",
  "Triakidae",        "piscivore",
  "Pristiophoridae",  "piscivore",
  "Anguillidae",      "piscivore",
  "Trygonorrhinidae", "invertivore",
  "Rhinopteridae",    "invertivore",
  "Aetobatidae",      "invertivore"
) %>%
  mutate(source = "family default (hand-filled)")

family_defaults <- bind_rows(
  family_by_hand,
  family_from_rls %>% anti_join(family_by_hand, by = "family")
)

# Put it together ----
species_rows <- taxa %>%
  left_join(traits, by = c("genus", "species")) %>%
  left_join(hand_species, by = c("genus", "species")) %>%
  left_join(family_defaults %>% rename(family_type = feeding_type, family_source = source), by = "family") %>%
  mutate(
    rls_type = unname(rls_to_feeding[rls_trophic_group]),
    source = case_when(
      !is.na(feeding_type) ~ "hand-filled",
      !is.na(rls_type)     ~ "RLS trophic group",
      !is.na(family_type)  ~ family_source,
      TRUE                 ~ NA_character_
    ),
    feeding_type = coalesce(feeding_type, rls_type, family_type),
    scientific_name = paste(genus, species)
  ) %>%
  select(family, genus, species, scientific_name, feeding_type, source,
         rls_trophic_group, fb_trophic_level, bruv_maxn, dive_count, note)

family_rows <- family_defaults %>%
  filter(family %in% taxa$family) %>%
  mutate(genus = NA_character_, species = NA_character_,
         scientific_name = paste(family, "(family default)"))

lookup <- bind_rows(species_rows, family_rows) %>%
  arrange(family, is.na(genus), genus, species)

# Checks ----
coverage <- species_rows %>%
  summarise(
    bruv = round(100 * sum(bruv_maxn[!is.na(feeding_type)]) / sum(bruv_maxn), 1),
    dive = round(100 * sum(dive_count[!is.na(feeding_type)]) / sum(dive_count), 1)
  )
message("Share of fish with a feeding type: BRUV ", coverage$bruv, "%, Dive ", coverage$dive, "%")
print(count(species_rows, source))
print(species_rows %>% filter(is.na(feeding_type)) %>% arrange(desc(bruv_maxn + dive_count)) %>%
        select(family, scientific_name, bruv_maxn, dive_count), n = 20)

write_csv(lookup, out_file, na = "")
