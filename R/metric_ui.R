# Metrics, output ids and the metric panel UI ----
# The metric is chosen from a grouped dropdown in the Bioregion sidebar.
# One panel (time plot, map and diagnostic plot) shows the chosen metric,
# so the page only holds one set of plots instead of one set per metric.

# ---- metric table -------------------------------------------------------------
# One row per metric. Adding a metric means adding a row here (and making it
# in the metric scripts in dev/).
#   group:       heading in the "Choose a metric" dropdown
#   label:       dropdown and plot title
#   y_lab:       axis label of the time plot
#   description: shown under the dropdown; HTML, so species names go in <em></em>
#   top10:       TRUE for metrics with a "Top 10 species by year" plot
metric_row <- function(id, group, label, y_lab, description, top10 = FALSE) {
  data.frame(id = id, group = group, label = label, y_lab = y_lab,
             description = description, top10 = top10)
}

n_fish <- "Average no. individuals"

metric_table <- rbind(
  metric_row("species_richness", "Community", "Species richness", "Average no. species",
             "Number of fish species recorded per sample."),
  metric_row("total_abundance", "Community", "Total abundance", n_fish,
             "Total number of fish per sample (MaxN on BRUVs, counts on dive transects)."),
  metric_row("cti", "Community", "Community temperature index (CTI)", "Community temperature index (°C)",
             "Community temperature index: the average thermal niche (°C) of the fish recorded, weighted by abundance."),
  metric_row("trophic_level", "Community", "Community-weighted trophic level", "Trophic level",
             "Average trophic level of the fish recorded, weighted by abundance (FishBase trophic levels: 2 = herbivore, 4+ = top predator)."),

  metric_row("shannon", "Diversity", "Shannon diversity (H′)", "Shannon index (H′)",
             "Shannon diversity index (H′): higher when there are more species and individuals are spread evenly among them."),
  metric_row("simpson", "Diversity", "Simpson diversity (1 − D)", "Simpson index (1 − D)",
             "Simpson diversity index (1 − D): the chance that two fish picked at random are different species (0 to 1)."),
  metric_row("inverse_simpson", "Diversity", "Inverse Simpson diversity", "Inverse Simpson index",
             "Inverse Simpson index (1/D): the effective number of equally common species."),

  metric_row("targeted_abundance", "Fisheries", "Abundance of targeted species", n_fish,
             "Number of fish of species targeted by commercial or recreational fishers in NSW.", top10 = TRUE),
  metric_row("targeted_no_snapper_abundance", "Fisheries", "Abundance of targeted species (excl. snapper)", n_fish,
             "Number of targeted fish, leaving out snapper (<em>Chrysophrys auratus</em>).", top10 = TRUE),
  metric_row("bycatch_abundance", "Fisheries", "Abundance of by-catch species", n_fish,
             "Number of fish of species caught as by-catch in NSW fisheries.", top10 = TRUE),
  metric_row("nontarget_abundance", "Fisheries", "Abundance of non-target species", n_fish,
             "Number of fish of species not targeted or caught as by-catch.", top10 = TRUE),

  metric_row("herbivore_abundance", "Feeding", "Abundance of herbivores", n_fish,
             "Number of herbivorous fish (browsers and grazers of algae).", top10 = TRUE),
  metric_row("planktivore_abundance", "Feeding", "Abundance of planktivores", n_fish,
             "Number of fish that feed mainly on plankton.", top10 = TRUE),
  metric_row("omnivore_abundance", "Feeding", "Abundance of omnivores", n_fish,
             "Number of fish with a mixed diet of algae and animals, or a broad carnivorous diet.", top10 = TRUE),
  metric_row("invertivore_abundance", "Feeding", "Abundance of invertivores", n_fish,
             "Number of fish that feed mainly on bottom-dwelling invertebrates.", top10 = TRUE),
  metric_row("piscivore_abundance", "Feeding", "Abundance of piscivores", n_fish,
             "Number of fish that feed mainly on other fish (higher carnivores).", top10 = TRUE),

  metric_row("alt", "Large fish", "Abundance of large teleosts", n_fish,
             "Number of large-bodied carnivorous teleosts longer than their length at maturity.", top10 = TRUE),
  metric_row("blt", "Large fish", "Biomass of large teleosts (BLT)", "Biomass (kg)",
             "Biomass (kg) of large-bodied carnivorous teleosts longer than their length at maturity.", top10 = TRUE),

  metric_row("a20", "Size", "Abundance of teleosts ≥ 20 cm", n_fish,
             "Number of teleosts (bony fish) 20 cm or longer.", top10 = TRUE),
  metric_row("a30", "Size", "Abundance of teleosts ≥ 30 cm", n_fish,
             "Number of teleosts (bony fish) 30 cm or longer.", top10 = TRUE),
  metric_row("b20", "Size", "Biomass of teleosts ≥ 20 cm", "Biomass (kg)",
             "Biomass (kg) of teleosts (bony fish) 20 cm or longer.", top10 = TRUE),
  metric_row("b30", "Size", "Biomass of teleosts ≥ 30 cm", "Biomass (kg)",
             "Biomass (kg) of teleosts (bony fish) 30 cm or longer.", top10 = TRUE),

  metric_row("elasmobranch_abundance", "Fish groups", "Abundance of elasmobranchs (sharks and rays)", n_fish,
             "Number of sharks and rays (Elasmobranchii).", top10 = TRUE),
  metric_row("wrasse_abundance", "Fish groups", "Abundance of wrasses", n_fish,
             "Number of wrasses (Labridae).", top10 = TRUE),
  metric_row("sparid_abundance", "Fish groups", "Abundance of sparids", n_fish,
             "Number of sparids (Sparidae): snapper, bream and tarwhine.", top10 = TRUE),
  metric_row("morwong_abundance", "Fish groups", "Abundance of morwongs", n_fish,
             "Number of morwongs (Cheilodactylidae and morwongs in Latridae).", top10 = TRUE),

  metric_row("species", "Species", "Choose a species", n_fish,
             "Abundance, distribution and lengths of one species. Only the 50 most abundant species in each bioregion are listed.")
)

# Lookups made from the table
metric_defs           <- stats::setNames(metric_table$label, metric_table$id)
metric_y_lab          <- stats::setNames(metric_table$y_lab, metric_table$id)
metric_descriptions   <- stats::setNames(metric_table$description, metric_table$id)
metric_groups         <- split(metric_table$id, factor(metric_table$group, levels = unique(metric_table$group)))
ab_diagnostic_metrics <- metric_table$id[metric_table$top10]

# Targeted metrics that can be split into panels by who targets the species.
# Each fish counts in one group; ids must match lookup_helpers.R in dev/
target_split_metrics <- c("targeted_abundance", "targeted_no_snapper_abundance")
target_groups <- c(both = "Recreational and commercial", rec_only = "Recreational only", comm_only = "Commercial only")

target_split_metric_id <- function(metric_id, group) {
  paste0(sub("_abundance$", "", metric_id), "_", group, "_abundance")
}

# ---- output and input ids -----------------------------------------------------
metric_plot_id <- function(prefix, metric_id, which) {
  paste0(prefix, "_", which, "_", metric_id)
}

metric_year_input_id <- function(prefix, metric_id, which) {
  paste0(prefix, "_", which, "_year_", metric_id)
}

metric_species_input_id <- function(prefix, metric_id) {
  paste0(prefix, "_", metric_id)
}

# Switch for year facets on the length plot
metric_species_length_facet_id <- function(prefix, metric_id) {
  paste0(prefix, "_", metric_id, "_length_facet_year")
}

# Length plot UI, sized in server.R
metric_species_length_ui_id <- function(prefix, metric_id) {
  paste0(prefix, "_", metric_id, "_length_ui")
}

# ---- outputs with a loading spinner -----------------------------------------------
metric_plotOutput <- function(prefix, metric_id, which, height = 600) {
  with_spinner(plotOutput(metric_plot_id(prefix, metric_id, which), height = height))
}

metric_plotlyOutput <- function(prefix, metric_id, which, height = 600) {
  with_spinner(plotly::plotlyOutput(metric_plot_id(prefix, metric_id, which), height = height))
}

metric_leafletOutput <- function(prefix, metric_id, which = "map", height = 500) {
  div(
    class = "map-full-wrapper",
    with_spinner(leafletOutput(metric_plot_id(prefix, metric_id, which), height = height))
  )
}

# JavaScript condition for conditionalPanel(): metric is one of `ids`
metric_condition <- function(ids) {
  paste0("['", paste(ids, collapse = "','"), "'].includes(input.metric)")
}

# ---- sidebar controls ----------------------------------------------------------
# Selectize rendering for species names: italic scientific name, then the
# common name in brackets
species_option_render_js <- "{
  option: function(item, escape) { return '<div>' + italicSpecies(item.label, escape) + '</div>'; },
  item:   function(item, escape) { return '<div>' + italicSpecies(item.label, escape) + '</div>'; }
}"

species_option_js <- tags$script(HTML("
  function italicSpecies(label, escape) {
    var m = /^(\\S+)\\s+(\\S+)(.*)$/.exec(label);
    if (!m) return escape(label);
    var genus = '<em>' + escape(m[1]) + '</em>';
    var sp = /^spp?\\.?$/.test(m[2]) ? escape(m[2]) : '<em>' + escape(m[2]) + '</em>';
    return genus + ' ' + sp + escape(m[3]);
  }
"))

metric_select_ui <- function(prefix = "bioregion") {
  choices <- lapply(metric_groups, function(ids) stats::setNames(ids, unname(metric_defs[ids])))

  tagList(
    species_option_js,
    selectInput(
      inputId = "metric",
      label = "Choose a metric:",
      choices = choices,
      selected = "species_richness",
      width = "100%"
    ),

    # Short description of the chosen metric
    div(class = "metric-description", uiOutput("metric_description")),

    # Split targeted species into recreational / commercial panels
    conditionalPanel(
      condition = metric_condition(target_split_metrics),
      input_switch("target_split", "Split by fishery (recreational / commercial)", value = FALSE)
    ),

    # Species picker (only for the "Choose a species" metric).
    # Names are "Genus species (Common name)"; the scientific name is shown
    # in italics (only the genus for "Genus spp").
    conditionalPanel(
      condition = metric_condition("species"),
      selectizeInput(
        inputId = metric_species_input_id(prefix, "species"),
        label = "Choose a species:",
        choices = NULL,
        width = "100%",
        options = list(render = I(species_option_render_js))
      )
    )
  )
}

# ---- metric panel (built once in ui.R) ------------------------------------------
# The time plot and map are open. The extra cards under them start minimised,
# so their (slower) plots are only drawn when someone opens them.
metric_panel_ui <- function(prefix = "bioregion") {

  tagList(

    # Time plot and map for the chosen metric
    layout_columns(
      col_widths = c(6, 6),

      card(
        full_screen = TRUE,
        collapsible_header(uiOutput("metric_panel_title", inline = TRUE)),
        metric_plotOutput(prefix, "metric", "year", height = 600)
      ),

      card(
        full_screen = TRUE,
        collapsible_header(uiOutput("metric_panel_spatial_title", inline = TRUE)),
        metric_leafletOutput(prefix, "metric", "map", height = 600)
      )
    ),

    # Total abundance: compare the most abundant species between two years
    conditionalPanel(
      condition = metric_condition("total_abundance"),
      card(
        class = "card-collapsed",
        full_screen = TRUE,
        collapsible_header("Compare most abundant species by year", collapsed = TRUE),
        layout_columns(
          col_widths = c(6, 6),
          div(
            selectInput(
              inputId = metric_year_input_id(prefix, "total_abundance", "left"),
              label = "Choose a year", choices = NULL, width = "100%"
            ),
            metric_plotOutput(prefix, "total_abundance", "left_year_status", height = 500)
          ),
          div(
            selectInput(
              inputId = metric_year_input_id(prefix, "total_abundance", "right"),
              label = "Choose a year", choices = NULL, width = "100%"
            ),
            metric_plotOutput(prefix, "total_abundance", "right_year_status", height = 500)
          )
        )
      )
    ),

    # CTI and the top-10 metrics: diagnostic plot of the last 9 years, or all
    # years with the switch. Height grows with the number of years.
    conditionalPanel(
      condition = metric_condition(c("cti", ab_diagnostic_metrics)),
      card(
        class = "card-collapsed",
        full_screen = TRUE,
        collapsible_header(textOutput("metric_diagnostic_title", inline = TRUE), collapsed = TRUE),
        card_body(
          fillable = FALSE,
          input_switch("diagnostic_all_years", "Show all years (default: last 9 years sampled)", value = FALSE),
          uiOutput(paste0(prefix, "_diagnostic_metric_ui")) # height set in server.R
        )
      )
    ),

    # Species richness: species accumulation
    conditionalPanel(
      condition = metric_condition("species_richness"),
      card(
        class = "card-collapsed",
        full_screen = TRUE,
        collapsible_header("Species accumulation", collapsed = TRUE),
        metric_plotlyOutput(prefix, "species_richness", "diagnostic", height = 700)
      )
    ),

    # Species: length distribution
    conditionalPanel(
      condition = metric_condition("species"),
      card(
        class = "card-collapsed",
        full_screen = TRUE,
        collapsible_header("Length distribution", collapsed = TRUE),
        card_body(
          fillable = FALSE,
          input_switch(
            id = metric_species_length_facet_id(prefix, "species"),
            label = "Facet by year",
            value = FALSE
          ),
          br(),
          uiOutput(metric_species_length_ui_id(prefix, "species"))
        )
      )
    )
  )
}
