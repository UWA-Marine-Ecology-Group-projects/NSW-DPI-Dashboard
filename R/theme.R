# NSW DPIRD palette (from dpird.nsw.gov.au) ----
dpird_cols <- c(
  navy      = "#063F5C", # header, headings, links, section boxes
  navy_dark = "#002E45", # footer / hover
  teal      = "#68C7BB", # selected item highlight
  grey      = "#E6EBEE", # panels and side menus
  line      = "#DEE2E6", # thin borders
  ink       = "#212529"  # body text
)

# Fished / No-Take colours, used in every plot
status_cols <- c("Fished" = "#A9173A", "No-Take" = "#67C7BB")

scale_colour_status <- function(...) scale_colour_manual(values = status_cols, ...)
scale_fill_status   <- function(...) scale_fill_manual(values = status_cols, ...)

# BRUV and dive transect colours on the maps
method_cols <- c("BRUVs" = dpird_cols[["navy"]], "Dive transects" = "#C600FF")

# Habitat classes on the Habitat map (order of the pie slices), coloured
# like what they are
habitat_cols <- c(
  "Macroalgae"            = "#7A8B2E",
  "Seagrasses"            = "#2E8B57",
  "Sessile invertebrates" = "#E07B39",
  "Consolidated (hard)"   = "#5C5B57",
  "Unconsolidated (soft)" = "#E3CF9A"
)

# Theme of the time plots
theme_dashboard <- function(base_size = 16) {
  theme_minimal(base_size = base_size) +
    theme(
      panel.grid.minor = element_blank(),
      strip.text = element_text(hjust = 0, face = "bold"),
      axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
    )
}

# Roboto is loaded from Google Fonts in ui.R (no download at app start-up)
dpird_font <- font_collection(
  "Roboto", "system-ui", "-apple-system", "'Segoe UI'", "Arial", "sans-serif"
)

client_theme <- bs_theme(
  version = 5,

  bg = "#FFFFFF",
  fg = dpird_cols[["ink"]],

  primary   = dpird_cols[["navy"]],
  secondary = dpird_cols[["teal"]],
  success   = dpird_cols[["teal"]],
  info      = dpird_cols[["navy"]],
  warning   = status_cols[["Fished"]],
  danger    = status_cols[["Fished"]],

  base_font    = dpird_font,
  heading_font = dpird_font,

  # Typography (as on dpird.nsw.gov.au: light 15px body, bold navy headings)
  "font-size-base"       = "0.9375rem",
  "font-weight-base"     = 300,
  "headings-font-weight" = 700,
  "headings-color"       = dpird_cols[["navy"]],

  "link-color"       = dpird_cols[["navy"]],
  "link-hover-color" = dpird_cols[["navy_dark"]],

  "component-active-bg"    = dpird_cols[["navy"]],
  "component-active-color" = "#FFFFFF",

  # Cards: white, thin light border, 4px corners, soft shadow (DPIRD home page)
  "border-color"     = dpird_cols[["line"]],
  "border-radius"    = "4px",
  "border-radius-sm" = "3px",
  "border-radius-lg" = "4px",
  "box-shadow"       = "0 0.5rem 1rem rgba(0, 0, 0, 0.15)",
  "box-shadow-sm"    = "0 0.125rem 0.25rem rgba(0, 0, 0, 0.075)",

  "input-border-color"       = "#CED4DA",
  "input-focus-border-color" = dpird_cols[["navy"]],
  "input-focus-box-shadow"   = "0 0 0 0.2rem rgba(6, 63, 92, 0.18)",

  "navbar-dark-color"        = "#FFFFFF",
  "navbar-dark-hover-color"  = "#FFFFFF",
  "navbar-dark-active-color" = "#FFFFFF"
)
