ui <- page_navbar(
  id = "main_nav",
  title = div(
    style = "display:flex; flex-direction:column; line-height:1.15; padding-right:15px;",
    div("New South Wales DPIRD Dashboard", class = "app-title"),
    div("Reef fish monitoring", class = "app-subtitle")
  ),

  # Navy header bar, like dpird.nsw.gov.au
  navbar_options = navbar_options(bg = "#063F5C", theme = "dark"),

  theme = client_theme,

  # Roboto (the DPIRD website font) and all app styles (www/dpird.css)
  header = tags$head(
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(
      rel = "stylesheet",
      href = "https://fonts.googleapis.com/css2?family=Roboto:wght@300;400;500;700&display=swap"
    ),
    tags$link(rel = "stylesheet", href = "dpird.css"),
    tags$script(src = "dpird.js"), # minimising cards
    tags$link(rel = "icon", type = "image/png", href = "favicon-32x32.png")
  ),

nav_panel(
  "Overview",

  layout_columns(
    col_widths = c(7, 5),

    div(

      div(class = "page-header",
          h3("Overview"),
      ),

      div(
        class = "overview-kpis",

        layout_columns(
          col_widths = c(6, 6),

          value_box(
            title = "BRUV deployments",
            value = scales::comma(ov_bruv$num_bruvs),
            showcase = vb_icon(method_icon(dive = FALSE)),
            p(class = "vb-sub", "Baited remote underwater video"),
            class = "overview-value-box"
          ),

          value_box(
            title = "Dive transects",
            value = scales::comma(ov_dive$num_bruvs),
            showcase = vb_icon(method_icon(dive = TRUE)),
            p(class = "vb-sub", "Reef Life Survey and ATRC"),
            class = "overview-value-box"
          ),

          value_box(
            title = "Fish recorded",
            value = scales::comma(ov_bruv$num_fish + ov_dive$num_fish),
            showcase = vb_icon(fish_icon()),
            p(class = "vb-sub", paste0(
              "BRUVS ", scales::comma(ov_bruv$num_fish),
              " \u00B7 Dive ", scales::comma(ov_dive$num_fish)
            )),
            class = "overview-value-box"
          ),

          value_box(
            title = "Species observed",
            value = fmt_count(ov_species_all),
            showcase = vb_icon(species_icon()),
            p(class = "vb-sub", paste0(
              "BRUVS ", fmt_count(ov_species_bruv),
              " \u00B7 Dive ", fmt_count(ov_species_dive)
            )),
            class = "overview-value-box"
          ),

        )
      ),

      card(
        collapsible_header("Overview"),
        card_body(
          p(HTML("Subtidal rocky reefs support many of NSW’s most ecologically, culturally and economically important fish species. Effective monitoring of these fish communities is essential for understanding ecosystem condition, detecting environmental change, and providing evidence to support the sustainable management of marine resources. This includes fisheries stock assessments, harvest strategies and broader marine estate management by providing independent information on the abundance, distribution and population structure of reef-associated fish species.")),
          p("This dashboard presents data collected through the NSW Statewide Baited Remote Underwater Video (BRUV) program, part of the NSW Marine Estate Management Strategy (MEMS) Subtidal Reef Monitoring Program, and the NSW Australian Temperate Reef Collaboration (NSW DPIRD and University of Tasmania) and the citizen science program Reef Life Survey. The program provides a consistent, long-term assessment of fish assemblages across NSW coastal waters, generating information on species diversity, relative abundance and spatial patterns. These data support the evaluation of environmental outcomes and help inform fisheries management, marine park management and evidence-based decision making across the NSW marine estate.")
        )
      ),
    ),


    card(
      full_screen = TRUE,
      collapsible_header("Map of sampling locations"),
      div(
        class = "map-full-wrapper",
        with_spinner(leafletOutput("map", height = "100%"))
      )
    )

  )
),

nav_panel(
  "Bioregion Summary",
  layout_sidebar(
    sidebar = sidebar(
      width = "350px",

      h5("Select data:"),

      # Method switch: off = BRUVS, on = Dive (RLS and ATRC)
      tags$label("Choose a method:", class = "form-label"),
      div(
        class = "method-switch",
        span("BRUVS"),
        bslib::input_switch(id = "method", label = "Dive transects", value = FALSE)
      ),

      selectizeInput(
        "bioregion",
        "Choose a bioregion:",
        choices = NULL, multiple = FALSE,
        options = list(placeholder = "Choose a region...")
      ),

      # Metric dropdown, description and species picker (R/metric_ui.R)
      metric_select_ui(prefix = "bioregion"),

      hr(),

      # Every year sampled in the chosen bioregion (and method)
      div(
        class = "sidebar-years",
        h6(bs_icon("calendar3"), "Years sampled"),
        uiOutput("years_for_bioregion")
      ),
      br(),

      # Summary written from the data for the chosen bioregion and method
      div(
        class = "sidebar-summary",
        h6(bs_icon("card-text"), "Summary"),
        uiOutput("bioregion_summary_text")
      ),
      br(),

      helpText("")
    ),

    div(
      class = "container-fluid",

      # Name of the chosen bioregion
      uiOutput("bioregion_title"),

      layout_columns(
        col_widths = c(7, 5),


        card(
          min_height = 600,
          max_height = 800,
          full_screen = TRUE,
          collapsible_header("Survey Effort"),
          div(
            class = "map-full-wrapper",
            with_spinner(leafletOutput("bioregion_survey_effort", height = "100%"))
          )
        ),

        div(

          # Photo of the chosen bioregion, with credit
          uiOutput("bioregion_image"),

          h3("Bioregion overview"),

            layout_columns(
              col_widths = c(6, 6),

            value_box(
              title = textOutput("bioregion_num_bruvs_title", inline = TRUE), # Deployments or Transects
              value = textOutput("bioregion_num_bruvs"),
              showcase = vb_icon(uiOutput("bioregion_method_icon")), # BRUV or diver, set in server.R
              class = "bioregion-value-box",
              height = "200px",
            ),

            value_box(
              title = "Fish counted",
              value = textOutput("bioregion_num_fish"),
              showcase = vb_icon(fish_icon()),
              class = "bioregion-value-box",
              height = "200px",
            ),

            value_box(
              title = textOutput("bioregion_num_lengths_title", inline = TRUE), # Fish measured or Fish sized
              value = textOutput("bioregion_num_lengths"),
              showcase = vb_icon(bs_icon("rulers")),
              class = "bioregion-value-box",
              height = "200px",
            ),

            value_box(
              title = "Species observed",
              value = textOutput("bioregion_num_species"),
              showcase = vb_icon(species_icon()),
              class = "bioregion-value-box",
              height = "200px",
            ),
          ))
      ),

      # Habitat around each BRUV in the bioregion (BRUV imagery only, so the
      # same for BRUVs and Dive). Starts minimised: the map has hundreds of pie
      # charts, so it is only drawn when someone opens the card.
      card(
        class = "card-collapsed",
        full_screen = TRUE,
        collapsible_header("Habitat (from BRUV imagery)", collapsed = TRUE),
        div(
          class = "habitat-year",
          selectInput("habitat_year", "Year sampled", choices = "All years", width = "200px")
        ),
        with_spinner(leafletOutput("bioregion_habitat_map", height = 560)),
        card_footer(uiOutput("bioregion_habitat_summary"))
      ),

      card(
        min_height = 500,
        collapsible_header("Most abundant species"),
        full_screen = TRUE,

        layout_sidebar(
          sidebar = div(
            h6(strong("Plot inputs:")),
            numericInput(
              "bioregion_number_species",
              "Choose number of species to plot",
              value = 10,
              min   = 1,
              max   = 20
            ),
          ),

          layout_columns(
            col_widths = c(6, 6),

            div(
              class = "plot-full-wrapper",
              with_spinner(plotOutput("bioregion_top", height = "100%"))
            ),

            div(
              class = "plot-full-wrapper",
              with_spinner(plotOutput("bioregion_top_status", height = "100%"))
            )
          )
        )
      ),
      # One panel for the metric chosen in the sidebar (R/metric_ui.R)
      metric_panel_ui(prefix = "bioregion")
    )
  )
),

nav_spacer(),

nav_item(
  tags$div(
    style = "display:flex; align-items:center; padding:6px 15px 6px 0;",
    tags$img(
      src = "dpird_logo_cropped.png",
      class = "navbar-logo",
      alt = "NSW Department of Primary Industries and Regional Development"
    )
  )
)
)
