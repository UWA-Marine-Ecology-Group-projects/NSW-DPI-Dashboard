# Shared map pieces ----
# Maps are locked to NSW waters (the NSW coast, not Lord Howe Island), so
# people can't pan or zoom out past the area the marine park layers cover.
# Same box as dev/simplify_marine_parks.R.
nsw_map_bounds <- list(lng1 = 148.8, lat1 = -38.0, lng2 = 155.0, lat2 = -27.6)
nsw_min_zoom <- 5

# Text from the data is escaped before it goes into map pop-ups (HTML)
esc <- htmltools::htmlEscape

base_map <- function(max_zoom = 20, current_zoom = 9) {
  leaflet(options = leafletOptions(minZoom = nsw_min_zoom, maxBoundsViscosity = 1)) |>
    addTiles(
      group = "OpenStreetMap",
      options = tileOptions(minZoom = nsw_min_zoom, maxZoom = max_zoom)
    ) |>
    addProviderTiles(
      providers$Esri.WorldImagery,
      group = "Satellite",
      options = providerTileOptions(minZoom = nsw_min_zoom, maxZoom = max_zoom)
    ) |>
    setMaxBounds(
      lng1 = nsw_map_bounds$lng1, lat1 = nsw_map_bounds$lat1,
      lng2 = nsw_map_bounds$lng2, lat2 = nsw_map_bounds$lat2
    ) |>
    setView(lng = mean(nsw_bruv_data$bruv_metadata$longitude_dd), lat = mean_lat, current_zoom) |>
    # Marine park zones get their own layer below everything else (Leaflet's
    # overlays are at 400), so turning a park layer back on can't draw it over
    # the sampling points or habitat pies
    addMapPane("zones", zIndex = 350) |>
    addPolygons(
      data = state_mp,
      color = "black", weight = 1,
      fillColor = ~state_pal(zone_type), fillOpacity = 0.8,
      group = "NSW Marine Parks",
      popup = ~esc(comments),
      label = ~comments,
      options = pathOptions(pane = "zones")
    ) |>
    addPolygons(
      data = commonwealth.mp,
      color = "black", weight = 1,
      fillColor = ~commonwealth.pal(zone), fillOpacity = 0.8,
      popup = ~esc(ZoneName),
      group = "Commonwealth Marine Parks",
      options = pathOptions(pane = "zones")
    ) |>
    addLegend(
      pal = commonwealth.pal, values = commonwealth.mp$zone, opacity = 1,
      title = "Commonwealth Marine Parks", position = "bottomright",
      group = "Commonwealth Marine Parks"
    ) |>
    addLegend(
      pal = state_pal, values = state_mp$zone_type, opacity = 1,
      title = "NSW Marine Parks", position = "bottomright",
      group = "NSW Marine Parks"
    )
}

# Layer control: tile choice plus the overlays named
add_layers_control <- function(map, overlay_groups) {
  addLayersControl(
    map,
    baseGroups = c("OpenStreetMap", "Satellite"),
    overlayGroups = c(overlay_groups, "NSW Marine Parks", "Commonwealth Marine Parks"),
    options = layersControlOptions(collapsed = FALSE),
    position = "topright"
  )
}

# Site name for map pop-ups.
# BRUVS: sample = deployment, campaignid = campaign
# Dive:  sample = site name,  campaignid = program (RLS or ATRC)
site_popup <- function(df) {
  paste0(
    "<strong>", esc(df$sample), "</strong><br>",
    esc(df$campaignid), "<br>",
    "Date: ", format(as.Date(df$date)), "<br>"
  )
}

# Clustered sampling points in one method's colour. Clusters take the same
# colour, so BRUVs and dive transects can be told apart at any zoom.
cluster_icon_js <- function(colour) {
  JS(sprintf(
    "function(cluster) {
       var n = cluster.getChildCount();
       var size = n < 10 ? 28 : (n < 100 ? 34 : 40);
       return new L.DivIcon({
         html: '<div style=\"background:%s;\"><span>' + n + '</span></div>',
         className: 'method-cluster',
         iconSize: new L.Point(size, size)
       });
     }", colour
  ))
}

add_sample_points <- function(map, pts, method, group, disable_clustering_at = 8) {
  colour <- unname(method_cols[[method]])
  addCircleMarkers(
    map,
    data = pts,
    lng = ~longitude_dd,
    lat = ~latitude_dd,
    radius = 4,
    fillColor = colour,
    fillOpacity = 1,
    color = "#FFFFFF",
    weight = 1,
    opacity = 1,
    popup = site_popup(pts),
    label = ~sample,
    group = group,
    options = pathOptions(pane = "points"),
    clusterOptions = markerClusterOptions(
      maxClusterRadius = 40,
      showCoverageOnHover = TRUE,
      disableClusteringAtZoom = disable_clustering_at,
      iconCreateFunction = cluster_icon_js(colour)
    )
  )
}

# ------------------------------ server ---------------------------------------

server <- function(input, output, session) {

  # BRUVS or Dive data ----
  # The switch on the Bioregion Summary page: off = BRUVS, on = Dive (RLS and ATRC).
  # Both lists have the same names, so the Bioregion page just uses dat().
  dat <- reactive({
    if (isTRUE(input$method)) nsw_rls_data else nsw_bruv_data
  })

  # Method name, as in method_cols
  method_name <- reactive({
    if (isTRUE(input$method)) "Dive transects" else "BRUVs"
  })

  # What one sample is called in labels
  sample_unit <- reactive({
    if (isTRUE(input$method)) "transect" else "BRUV"
  })

  # Overview Map ----
  # BRUVs and dive transects as separate layers, each with its own colour
  output$map <- renderLeaflet({
    base_map(current_zoom = 6) |>
      addMapPane("points", zIndex = 430) |>
      add_sample_points(nsw_bruv_data$bruv_metadata, "BRUVs", group = "BRUVs") |>
      add_sample_points(nsw_rls_data$bruv_metadata, "Dive transects", group = "Dive transects") |>
      addLegend(
        colors = unname(method_cols), labels = names(method_cols),
        title = "Sampling method", position = "bottomleft", opacity = 1
      ) |>
      add_layers_control(c("BRUVs", "Dive transects"))
  }) |>
    bindCache("overview_map")

  # ===== EXPLORE BIOREGION =====

  # Populate bioregion dropdown ----
  # Runs again when the BRUVS/Dive switch changes. Keeps the chosen
  # bioregion if the other method has it, otherwise picks the first one.
  observe({
    bioregion_choices <- sort(unique(dat()$bioregion_stats$bioregion))
    current_bioregion <- isolate(input$bioregion)

    updateSelectizeInput(
      session, "bioregion",
      choices = bioregion_choices,
      selected = if (isTruthy(current_bioregion) && current_bioregion %in% bioregion_choices) current_bioregion else bioregion_choices[1],
      server = TRUE
    )
  })

  # Bioregion map ----
  bioregion_deployments <- reactive({
    req(input$bioregion)
    dplyr::filter(dat()$bruv_metadata, bioregion %in% input$bioregion)
  })

  # Zoom a map to the points given
  fit_to_points <- function(map, pts) {
    fitBounds(
      map,
      lng1 = min(pts$longitude_dd, na.rm = TRUE), lat1 = min(pts$latitude_dd, na.rm = TRUE),
      lng2 = max(pts$longitude_dd, na.rm = TRUE), lat2 = max(pts$latitude_dd, na.rm = TRUE)
    )
  }

  output$bioregion_survey_effort <- renderLeaflet({
    pts <- bioregion_deployments()

    base_map(current_zoom = 6) |>
      fit_to_points(pts) |>
      addMapPane("points", zIndex = 430) |>
      add_sample_points(pts, method_name(), group = "Sampling locations", disable_clustering_at = 11) |>
      add_layers_control("Sampling locations") |>
      hideGroup("Commonwealth Marine Parks")
  }) |>
    bindCache(input$method, input$bioregion, "survey_effort")

  # Bioregion Value Boxes ----
  bioregion_stats <- reactive({
    req(input$bioregion)
    dplyr::filter(dat()$bioregion_stats, bioregion %in% input$bioregion)
  })

  # Metadata for the chosen bioregion, without the map geometry
  bioregion_metadata <- reactive({
    req(input$bioregion)
    md <- dat()$bruv_metadata
    if (inherits(md, "sf")) md <- sf::st_drop_geometry(md)
    dplyr::filter(md, bioregion == input$bioregion)
  })

  # Number of species in the chosen bioregion (NA until the metric scripts
  # make species_observed)
  bioregion_n_species <- reactive({
    req(input$bioregion)
    so <- dat()$species_observed
    if (is.null(so)) NA else count_species(dplyr::filter(so, bioregion == input$bioregion))
  })

  # Sidebar summary ----
  # Written from the data, so it updates with the bioregion, the method and
  # any new data.
  output$bioregion_summary_text <- renderUI({
    dive  <- isTRUE(input$method)
    stats <- bioregion_stats()
    req(nrow(stats) > 0)

    n_years   <- dplyr::n_distinct(bioregion_metadata()$year)
    n_species <- bioregion_n_species()

    # Three most abundant species
    top3 <- dat()$top_species %>%
      dplyr::filter(group == "bioregion", by_status == FALSE, bioregion == input$bioregion) %>%
      dplyr::slice_max(average_abundance, n = 3, with_ties = FALSE)
    top_names <- esc(dplyr::coalesce(top3$australian_common_name, paste(top3$genus, top3$species)))
    top_text <- if (length(top_names) >= 3) {
      paste0(top_names[1], ", followed by ", top_names[2], " and ", top_names[3])
    } else {
      paste(top_names, collapse = " and ")
    }

    method_text <- if (dive) "dive transects (Reef Life Survey and ATRC)" else "stereo-BRUV deployments"
    fish_text   <- if (dive) "fish were counted" else "fish were recorded (sum of MaxN)"
    b <- function(x) paste0("<strong>", x, "</strong>")

    para1 <- paste0(
      "Between ", stats$min_year, " and ", stats$max_year, ", ",
      b(scales::comma(stats$num_bruvs)), " ", method_text, " were surveyed in the ", esc(input$bioregion),
      " bioregion across ", n_years, if (n_years == 1) " year. " else " years. ",
      b(scales::comma(stats$num_fish)), " ", fish_text,
      if (!is.na(n_species)) paste0(" from ", b(scales::comma(n_species)), " species") else "",
      "."
    )
    para2 <- paste0("On average, the most abundant species per ", sample_unit(), " was ", top_text, ".")

    tagList(p(HTML(para1)), p(HTML(para2)))
  })

  # Value box titles and icon change with the BRUVS/Dive switch
  output$bioregion_method_icon <- renderUI(method_icon(dive = isTRUE(input$method)))
  output$bioregion_num_bruvs_title <- renderText(if (isTRUE(input$method)) "Transects" else "Deployments")
  output$bioregion_num_lengths_title <- renderText(if (isTRUE(input$method)) "Fish sized" else "Fish measured")

  output$bioregion_num_bruvs   <- renderText(comma(bioregion_stats()$num_bruvs))
  output$bioregion_num_fish    <- renderText(comma(bioregion_stats()$num_fish))
  output$bioregion_num_lengths <- renderText(comma(bioregion_stats()$num_lengths))
  output$bioregion_num_species <- renderText(fmt_count(bioregion_n_species()))

  # Every year sampled in the chosen bioregion, shown as small tags
  output$years_for_bioregion <- renderUI({
    years <- sort(unique(bioregion_metadata()$year))
    div(class = "year-chips", lapply(years, function(y) span(class = "year-chip", y)))
  })

  # Bioregion title and photo ----
  output$bioregion_title <- renderUI({
    req(input$bioregion)
    h2(class = "bioregion-title", input$bioregion)
  })

  output$bioregion_image <- renderUI({
    req(input$bioregion)
    img_info <- bioregion_images[[input$bioregion]]
    if (is.null(img_info)) return(NULL)
    div(
      class = "bioregion-image",
      tags$img(src = img_info$src, alt = img_info$alt),
      span(class = "photo-credit", paste("Photo:", img_info$credit))
    )
  })

  # Habitat ----
  # One pie per BRUV with habitat annotations: the proportion of points in
  # each habitat class. Habitat comes from BRUV imagery only, so it is the
  # same whichever method is chosen.
  # Year of each BRUV, from its date (as in 02_Create Metrics.R)
  habitat_years <- function(hab) substr(as.character(hab$date), 1, 4)

  # Year menu: the years with habitat in the chosen bioregion
  observeEvent(input$bioregion, {
    yrs <- if (is.null(nsw_bruv_habitat)) {
      character(0)
    } else {
      sort(unique(habitat_years(nsw_bruv_habitat[nsw_bruv_habitat$bioregion == input$bioregion, ])))
    }
    updateSelectInput(session, "habitat_year", choices = c("All years", yrs), selected = "All years")
  })

  # BRUVs with habitat in the chosen bioregion and year
  bioregion_habitat <- reactive({
    req(input$bioregion, input$habitat_year)
    validate(need(!is.null(nsw_bruv_habitat),
                  "No habitat data yet: run 03_format_habitat.R in dev/01_Download and format data for app/."))
    hab <- dplyr::filter(nsw_bruv_habitat, bioregion == input$bioregion)
    if (input$habitat_year != "All years") hab <- hab[habitat_years(hab) == input$habitat_year, ]
    hab
  })

  output$bioregion_habitat_map <- renderLeaflet({
    hab <- bioregion_habitat()
    validate(need(nrow(hab) > 0, if (identical(input$habitat_year, "All years")) {
      "No BRUVs with habitat annotations in this bioregion."
    } else {
      paste("No BRUVs with habitat annotations in", input$habitat_year)
    }))

    # Only the classes found in this bioregion, in the order of habitat_cols
    classes <- names(habitat_cols)[colSums(hab[names(habitat_cols)]) > 0]

    pct <- function(x) paste0(round(100 * x), "%")
    popups <- vapply(seq_len(nrow(hab)), function(i) {
      rows <- vapply(classes, function(cl) {
        if (hab[[cl]][i] > 0) paste0(esc(cl), ": ", pct(hab[[cl]][i]), "<br>") else ""
      }, character(1))
      paste0(
        site_popup(hab[i, ]),
        paste(rows, collapse = ""),
        "Points annotated: ", hab$n_points[i], "<br>",
        if (!is.na(hab$mean_relief[i])) paste0("Mean relief (0\u20135): ", round(hab$mean_relief[i], 1)) else ""
      )
    }, character(1))

    base_map(current_zoom = 6) |>
      fit_to_points(hab) |>
      leaflet.minicharts::addMinicharts(
        lng = hab$longitude_dd,
        lat = hab$latitude_dd,
        type = "pie",
        chartdata = as.matrix(hab[classes]),
        colorPalette = unname(habitat_cols[classes]),
        width = 20,
        transitionTime = 0,
        popup = leaflet.minicharts::popupArgs(html = popups),
        legendPosition = "bottomleft"
      ) |>
      add_layers_control(character(0)) |>
      hideGroup("Commonwealth Marine Parks")
  }) |>
    bindCache(input$bioregion, input$habitat_year, "habitat_map")

  # Line under the map: how many BRUVs have habitat, and the average mix
  output$bioregion_habitat_summary <- renderUI({
    hab <- bioregion_habitat()
    req(nrow(hab) > 0)
    stats <- nsw_bruv_data$bioregion_stats
    n_bruvs <- sum(stats$num_bruvs[stats$bioregion == input$bioregion])
    where <- "this bioregion"
    if (input$habitat_year != "All years") {
      # All BRUVs deployed in the bioregion that year, with or without habitat
      md <- nsw_bruv_data$bruv_metadata
      if (inherits(md, "sf")) md <- sf::st_drop_geometry(md)
      md <- md[md$bioregion == input$bioregion & as.character(md$year) == input$habitat_year, ]
      n_bruvs <- if ("sample_url" %in% names(md)) dplyr::n_distinct(md$sample_url) else nrow(md)
      where <- paste("this bioregion in", input$habitat_year)
    }

    mix <- sort(colMeans(hab[names(habitat_cols)]), decreasing = TRUE)
    mix <- mix[mix > 0]
    mix_text <- paste0(round(100 * mix), "% ", tolower(names(mix)), collapse = ", ")

    p(
      class = "habitat-summary",
      HTML(paste0(
        "Habitat annotated for <strong>", scales::comma(nrow(hab)), "</strong> of ",
        scales::comma(n_bruvs), " BRUVs in ", where, ". Average cover: ", esc(mix_text), "."
      ))
    )
  }) |>
    bindCache(input$bioregion, input$habitat_year, "habitat_summary")

  # Most abundant species ----
  # Number of species to plot, kept to 1-20 whatever is typed in the box
  number_species <- reactive({
    n <- input$bioregion_number_species
    req(is.numeric(n), is.finite(n))
    as.integer(min(max(round(n), 1), 20))
  })

  make_top_species_plot <- function(bioregion_name, number_species, include_status = FALSE) {
    df_raw <- dat()$top_species %>%
      dplyr::filter(group == "bioregion", bioregion == bioregion_name)

    # Top N species overall, ordered with the most abundant at the top
    overall <- df_raw %>%
      dplyr::filter(by_status == FALSE) %>%
      dplyr::slice_max(order_by = average_abundance, n = number_species, with_ties = FALSE)
    species_order <- unique(dplyr::arrange(overall, average_abundance)$label)

    plot_df <- df_raw %>%
      dplyr::filter(by_status == include_status, display_name %in% overall$display_name) %>%
      dplyr::mutate(label = factor(label, levels = species_order))

    error_bars <- function(...) {
      geom_errorbar(
        aes(xmin = average_abundance - se, xmax = average_abundance + se),
        orientation = "y", width = 0.3, ...
      )
    }

    p <- ggplot(plot_df, aes(x = average_abundance, y = label, fill = status)) +
      labs(x = paste("Average abundance per", sample_unit()), y = NULL, fill = NULL) +
      scale_x_continuous(expand = expansion(mult = c(0, 0.05))) +
      theme_classic_dashboard() +
      theme(legend.position = "bottom", axis.text.y = ggtext::element_markdown(size = 14))

    if (include_status) {
      dodge <- position_dodge(width = 0.75)
      p + geom_col(position = dodge) + error_bars(position = dodge) + scale_fill_status()
    } else {
      p + geom_col(fill = dpird_cols[["navy"]]) + error_bars() + guides(fill = "none")
    }
  }

  output$bioregion_top <- renderPlot({
    req(input$bioregion)
    make_top_species_plot(input$bioregion, number_species())
  }) |>
    bindCache(input$method, input$bioregion, number_species(), "top")

  output$bioregion_top_status <- renderPlot({
    req(input$bioregion)
    make_top_species_plot(input$bioregion, number_species(), include_status = TRUE)
  }) |>
    bindCache(input$method, input$bioregion, number_species(), "top_status")

  # Year and species choices ----
  # Only these choices change with the bioregion and method; the metric
  # panel itself is built once in ui.R.
  bioregion_years <- reactive({
    req(input$bioregion)
    dat()$top_50_most_abundant_species_bioregion_status_year %>%
      dplyr::filter(bioregion == input$bioregion) %>%
      dplyr::pull(year) %>%
      unique() %>%
      sort()
  })

  observe({
    year_choices <- bioregion_years()
    has_years <- length(year_choices) > 0

    species_choices <- dat()$top_species %>%
      dplyr::filter(group == "bioregion", by_status == FALSE, bioregion == input$bioregion) %>%
      dplyr::arrange(dplyr::desc(average_abundance)) %>%
      dplyr::pull(display_name) %>%
      unique()

    updateSelectInput(
      session, metric_year_input_id("bioregion", "total_abundance", "left"),
      choices = year_choices,
      selected = if (has_years) min(year_choices) else character(0)
    )
    updateSelectInput(
      session, metric_year_input_id("bioregion", "total_abundance", "right"),
      choices = year_choices,
      selected = if (has_years) max(year_choices) else character(0)
    )
    updateSelectInput(
      session, metric_species_input_id("bioregion", "species"),
      choices = species_choices,
      selected = if (length(species_choices) > 0) species_choices[1] else character(0)
    )
  })

  # Diagnostic plots show the last 9 years unless "Show all years" is on
  diagnostic_years <- reactive({
    years <- bioregion_years()
    if (isTRUE(input$diagnostic_all_years)) years else utils::tail(years, 9)
  })

  # Height of the "Top 10 species by year" and CTI diagnostic plots:
  # 450 px for each row of three years
  diagnostic_plot_height <- reactive({
    450 * max(1, ceiling(length(diagnostic_years()) / 3))
  })

  # Generic metric plots ----
  get_metric_label <- function(metric_id) {
    if (metric_id %in% names(metric_y_lab)) metric_y_lab[[metric_id]] else metric_defs[[metric_id]]
  }

  bioregion_metric_data <- function(metric_id) {
    req(input$bioregion)
    dplyr::filter(dat()$metrics, bioregion %in% input$bioregion, metric == metric_id)
  }

  # Mean and SE of `value` for each year and status (plus any extra groups)
  year_mean_se <- function(df, ...) {
    df %>%
      dplyr::mutate(year = as.Date(paste0(year, "-01-01"))) %>%
      dplyr::group_by(..., year, status) %>%
      dplyr::summarise(
        n    = sum(!is.na(value)),
        mean = mean(value, na.rm = TRUE),
        se   = dplyr::if_else(n > 1, stats::sd(value, na.rm = TRUE) / sqrt(n), 0),
        .groups = "drop"
      )
  }

  # Mean +/- SE by year, Fished vs No-Take
  year_pointrange_plot <- function(mean_se, y_lab) {
    ggplot(mean_se, aes(x = year, y = mean, ymin = mean - se, ymax = mean + se, colour = status)) +
      geom_pointrange(position = position_dodge(width = 3), linewidth = 0.6) +
      labs(x = NULL, y = y_lab, colour = "status") +
      scale_x_date(date_labels = "%Y", date_breaks = "1 year", expand = expansion(mult = c(0.02, 0.02))) +
      scale_colour_status() +
      theme_dashboard()
  }

  make_metric_year_plot <- function(metric_id) {
    df <- bioregion_metric_data(metric_id)
    validate(need(nrow(df) > 0, paste("No data available for", metric_defs[[metric_id]])))
    year_pointrange_plot(year_mean_se(df), get_metric_label(metric_id))
  }

  # Targeted species split into three panels by who targets them
  # (recreational and commercial / recreational only / commercial only).
  # Each panel has its own y axis, as the groups differ a lot in size.
  make_metric_split_year_plot <- function(metric_id) {
    df <- dplyr::bind_rows(lapply(names(target_groups), function(group) {
      bioregion_metric_data(target_split_metric_id(metric_id, group)) %>%
        dplyr::mutate(group = target_groups[[group]])
    }))
    validate(need(nrow(df) > 0,
                  "No recreational / commercial split for this metric yet: re-run the metric scripts."))

    df %>%
      dplyr::mutate(group = factor(group, levels = unname(target_groups))) %>%
      year_mean_se(group) %>%
      year_pointrange_plot(get_metric_label(metric_id)) +
      facet_wrap(~ group, ncol = 1, scales = "free_y")
  }

  # Time plot for the metric chosen in the sidebar ----
  output$bioregion_year_metric <- renderPlot({
    req(input$bioregion, input$metric)

    if (identical(input$metric, "species")) {
      req(input[[metric_species_input_id("bioregion", "species")]])
      make_species_year_plot(
        bioregion_name = input$bioregion,
        selected_species = input[[metric_species_input_id("bioregion", "species")]]
      )
    } else if (input$metric %in% target_split_metrics && isTRUE(input$target_split)) {
      make_metric_split_year_plot(input$metric)
    } else {
      make_metric_year_plot(input$metric)
    }
  }) |>
    bindCache(
      input$method, input$bioregion, input$metric,
      if (identical(input$metric, "species")) input[[metric_species_input_id("bioregion", "species")]] else NA,
      if (input$metric %in% target_split_metrics) isTRUE(input$target_split) else NA,
      "metric_year"
    )

  # Latitude and longitude of each sample, to put values on a map
  sample_locations <- reactive({
    md <- dat()$bruv_metadata
    if (inherits(md, "sf")) md <- sf::st_drop_geometry(md)
    dplyr::distinct(md, campaignid, sample, sample_url, latitude_dd, longitude_dd)
  })

  bioregion_metric_map_data <- function(metric_id) {
    bioregion_metric_data(metric_id) %>%
      dplyr::left_join(sample_locations(), by = c("campaignid", "sample", "sample_url"))
  }

  # Map for the metric chosen in the sidebar ----
  # The base map (tiles, marine parks, zoom to the bioregion) is drawn once per
  # bioregion and method. Changing metric only swaps the points and legend
  # with leafletProxy(), so the map doesn't reload.
  output$bioregion_map_metric <- renderLeaflet({
    base_map(current_zoom = 6) |>
      fit_to_points(bioregion_deployments()) |>
      addMapPane("metric_points", zIndex = 430) |>
      add_layers_control("Metric values")
  }) |>
    bindCache(input$method, input$bioregion, "metric_base_map")

  # Draw the map even before the Bioregion page is opened, so the points
  # added by leafletProxy() below always have a map to go on
  outputOptions(output, "bioregion_map_metric", suspendWhenHidden = FALSE)

  # Points to show for the chosen metric (or species)
  metric_map_layer <- reactive({
    req(input$bioregion, input$metric)

    if (identical(input$metric, "species")) {
      selected_species <- input[[metric_species_input_id("bioregion", "species")]]
      req(selected_species)
      pts <- bioregion_species_map_data(selected_species, input$bioregion) %>%
        dplyr::mutate(value = count)
      label <- if (isTRUE(input$method)) "Abundance per transect" else "MaxN"
    } else {
      pts <- bioregion_metric_map_data(input$metric)
      label <- get_metric_label(input$metric)
    }

    list(pts = dplyr::filter(pts, !is.na(longitude_dd), !is.na(latitude_dd)), label = label)
  })

  observe({
    layer <- metric_map_layer()
    pts <- layer$pts

    proxy <- leafletProxy("bioregion_map_metric") |>
      clearGroup("Metric values") |>
      removeControl("metric_legend")

    if (nrow(pts) == 0) return()

    pal <- leaflet::colorNumeric(palette = "viridis", domain = pts$value, na.color = "#BDBDBD")

    # Point size from the value (one size if all values are the same)
    pts$radius <- if (length(unique(stats::na.omit(pts$value))) <= 1) {
      8
    } else {
      scales::rescale(pts$value, to = c(4, 14), from = range(pts$value, na.rm = TRUE))
    }

    pts$popup_text <- paste0(
      site_popup(pts),
      "<br><strong>", esc(layer$label), "</strong><br>",
      "Value: ", round(pts$value, 2), "<br>",
      "Status: ", esc(pts$status), "<br>"
    )

    legend_title <- gsub("\n", "<br>", stringr::str_wrap(esc(layer$label), width = 15))

    proxy |>
      addCircleMarkers(
        data = pts,
        lng = ~longitude_dd,
        lat = ~latitude_dd,
        radius = ~radius,
        fillColor = ~pal(value),
        fillOpacity = 0.8,
        color = "#FFFFFF",
        weight = 1,
        opacity = 1,
        popup = ~popup_text,
        label = ~sample,
        group = "Metric values",
        options = pathOptions(pane = "metric_points")
      ) |>
      addLegend(
        pal = pal,
        values = pts$value,
        title = htmltools::HTML(legend_title),
        position = "topleft",
        opacity = 1,
        layerId = "metric_legend"
      )
  })

  # Species label for plots: italic scientific name, common name below, and
  # bold where `bold` is TRUE (e.g. species in the top 10 in only one year)
  species_md_label <- function(sci, common, bold = FALSE) {
    name <- ifelse(bold, paste0("***", sci, "***"), paste0("*", sci, "*"))
    ifelse(is.na(common), name, paste0(name, "<br>(", common, ")"))
  }

  # TOTAL ABUNDANCE DIAGNOSTIC PLOTS ----
  # Most abundant species in one year, with the species that aren't in the
  # other chosen year's top N in bold
  make_top_abundance_year_plot <- function(bioregion_name, selected_year, comparison_year, number_species) {
    df_compare <- dat()$top_50_most_abundant_species_bioregion_status_year %>%
      dplyr::filter(
        bioregion == bioregion_name,
        as.character(year) %in% as.character(c(selected_year, comparison_year))
      )

    # Top N species in each of the two years
    top_by_year <- df_compare %>%
      dplyr::group_by(year, display_name) %>%
      dplyr::summarise(total = sum(average_abundance, na.rm = TRUE), .groups = "drop") %>%
      dplyr::group_by(year) %>%
      dplyr::slice_max(order_by = total, n = number_species, with_ties = FALSE) %>%
      dplyr::ungroup()
    top_in <- function(y) top_by_year$display_name[as.character(top_by_year$year) == as.character(y)]
    selected_top <- top_in(selected_year)
    unique_species <- setdiff(selected_top, top_in(comparison_year))

    plot_df <- df_compare %>%
      dplyr::filter(as.character(year) == as.character(selected_year), display_name %in% selected_top)

    validate(need(nrow(plot_df) > 0, paste("No species data available for", bioregion_name, "in", selected_year)))

    # Most abundant at the top; bold labels keep that order
    species_order <- plot_df %>%
      dplyr::group_by(display_name, label) %>%
      dplyr::summarise(total = sum(average_abundance, na.rm = TRUE), .groups = "drop") %>%
      dplyr::arrange(total) %>%
      dplyr::mutate(plot_label = dplyr::if_else(display_name %in% unique_species, paste0("<b>", label, "</b>"), label))

    plot_df <- plot_df %>%
      dplyr::left_join(dplyr::select(species_order, display_name, plot_label), by = "display_name") %>%
      dplyr::mutate(plot_label = factor(plot_label, levels = species_order$plot_label))

    dodge <- position_dodge(width = 0.75)

    ggplot(plot_df, aes(x = average_abundance, y = plot_label, fill = status)) +
      geom_col(position = dodge) +
      geom_errorbar(
        aes(xmin = average_abundance - se, xmax = average_abundance + se),
        orientation = "y", position = dodge, width = 0.3
      ) +
      scale_fill_status() +
      scale_x_continuous(expand = expansion(mult = c(0, 0.05))) +
      labs(x = paste("Average abundance per", sample_unit()), y = NULL, title = selected_year, fill = NULL) +
      theme_classic_dashboard() +
      theme(legend.position = "bottom", axis.text.y = ggtext::element_markdown(size = 14))
  }

  # Left and right plots: each year compared with the other
  year_input <- function(side) input[[metric_year_input_id("bioregion", "total_abundance", side)]]

  for (side in c("left", "right")) local({
    this_side  <- side
    other_side <- if (side == "left") "right" else "left"

    output[[metric_plot_id("bioregion", "total_abundance", paste0(this_side, "_year_status"))]] <- renderPlot({
      req(input$bioregion, year_input(this_side))
      make_top_abundance_year_plot(input$bioregion, year_input(this_side), year_input(other_side), number_species())
    }) |>
      bindCache(input$method, input$bioregion, year_input("left"), year_input("right"), number_species(),
                paste0("ta_", this_side))
  })

  # CTI DIAGNOSTIC PLOTS ----
  make_top_cti_year_plot <- function(bioregion_name) {
    df <- dat()$cti_top_10 %>%
      dplyr::filter(bioregion == bioregion_name, year %in% diagnostic_years())

    validate(need(nrow(df) > 0, paste("No CTI data available for", bioregion_name)))

    # Species in the top 10 for only one year are in bold
    unique_species <- df %>%
      dplyr::distinct(year, scientific) %>%
      dplyr::count(scientific, name = "n_years") %>%
      dplyr::filter(n_years == 1) %>%
      dplyr::pull(scientific)

    df <- dplyr::mutate(df, label = species_md_label(sci, common, scientific %in% unique_species))

    max_maxn     <- max(df$maxn) + max(df$se)
    mid_niche    <- median(df$rls_thermal_niche, na.rm = TRUE)  # grey at the median thermal niche
    niche_limits <- range(df$rls_thermal_niche, na.rm = TRUE)   # same colours across years

    ggplot(df, aes(x = tidytext::reorder_within(label, rls_thermal_niche, year), y = maxn, fill = rls_thermal_niche)) +
      geom_col(colour = "black", linewidth = 0.25) +
      geom_errorbar(aes(ymin = pmax(maxn - se, 0), ymax = maxn + se), width = 0.2) +
      geom_text(aes(y = max_maxn + 1, label = paste0(niche_lab, "°C")), hjust = 0, size = 5) +
      coord_flip(clip = "off") +
      facet_wrap(~year, scales = "free_y") +
      tidytext::scale_x_reordered() +
      scale_y_continuous(
        transform = log1p10_trans,
        expand = expansion(mult = c(0, 0.15)),
        breaks = c(0, 5, 10, 20, 30),
        labels = scales::label_number()
      ) +
      scale_fill_gradientn(
        colours = c("#2166ac", "#67a9cf", "#d1e5f0", "#fddbc7", "#ef8a62", "#b2182b"),
        values  = scales::rescale(c(niche_limits[1], mid_niche, niche_limits[2])),
        limits  = niche_limits,
        na.value = "grey80"
      ) +
      guides(fill = "none") +
      labs(x = "Species", y = expression(Log[10]~(Average~abundance~+~1))) +
      theme_classic_dashboard() +
      theme(
        axis.text.y = ggtext::element_markdown(size = 14),
        axis.text.x = element_text(size = 15),
        strip.text  = element_text(size = 16, face = "bold")
      )
  }

  # SPECIES RICHNESS DIAGNOSTIC PLOTS ----
  make_species_accumulation_plot <- function(
    bioregion_name,
    title_lab = NULL
  ) {

    req(bioregion_name)

    # -----------------------------
    # Filter data
    # -----------------------------

    df <- dat()$species_accumulation %>%
      dplyr::filter(
        bioregion == bioregion_name
      ) %>%
      dplyr::mutate(
        year = as.character(year),

        # Protect against NA SD values
        sd = tidyr::replace_na(sd, 0),

        lower = pmax(
          richness - sd,
          0
        ),

        upper = richness + sd
      )

    validate(
      need(
        nrow(df) > 0,
        paste(
          "No species accumulation data available for",
          bioregion_name
        )
      )
    )

    # Status colours

    status_colours <- status_cols

    # Give any unexpected status a neutral colour
    unknown_status <- setdiff(
      unique(df$status),
      names(status_colours)
    )

    if (length(unknown_status) > 0) {

      status_colours <- c(
        status_colours,
        stats::setNames(
          rep(
            "#6C757D",
            length(unknown_status)
          ),
          unknown_status
        )
      )
    }

    # -----------------------------
    # Year line types
    # -----------------------------

    year_levels <- sort(
      unique(df$year)
    )

    plotly_dash_types <- c(
      "solid",
      "dash",
      "dot",
      "dashdot",
      "longdash",
      "longdashdot"
    )

    year_dashes <- stats::setNames(
      rep(
        plotly_dash_types,
        length.out = length(year_levels)
      ),
      year_levels
    )

    # -----------------------------
    # Helper: hex -> rgba
    # Used to make transparent
    # uncertainty ribbons
    # -----------------------------

    hex_to_rgba <- function(
    hex_colour,
    alpha = 0.15
    ) {

      rgb <- grDevices::col2rgb(
        hex_colour
      )

      sprintf(
        "rgba(%s,%s,%s,%.2f)",
        rgb[1],
        rgb[2],
        rgb[3],
        alpha
      )
    }

    # -----------------------------
    # Order groups
    # -----------------------------

    status_order <- c(
      intersect(
        c("Fished", "No-Take"),
        unique(df$status)
      ),
      setdiff(
        sort(unique(df$status)),
        c("Fished", "No-Take")
      )
    )

    curve_keys <- df %>%
      dplyr::distinct(
        status,
        year
      ) %>%
      dplyr::mutate(
        status = factor(
          status,
          levels = status_order
        ),
        year = factor(
          year,
          levels = year_levels
        )
      ) %>%
      dplyr::arrange(
        status,
        year
      )

    # -----------------------------
    # Start Plotly figure
    # -----------------------------

    fig <- plotly::plot_ly()

    # -----------------------------
    # Add one ribbon + one line
    # for every status/year
    # -----------------------------

    for (i in seq_len(nrow(curve_keys))) {

      status_i <- as.character(
        curve_keys$status[i]
      )

      year_i <- as.character(
        curve_keys$year[i]
      )

      curve_df <- df %>%
        dplyr::filter(
          status == status_i,
          year == year_i
        ) %>%
        dplyr::arrange(
          deployments
        )

      # Unique ID used to link the line
      # and its uncertainty ribbon
      curve_id <- paste(
        status_i,
        year_i,
        sep = "__"
      )

      colour_i <- status_colours[[status_i]]
      dash_i <- year_dashes[[year_i]]

      legend_name <- paste0(
        year_i,
        " \u2014 ",
        status_i
      )

      # -------------------------
      # Hover text
      # -------------------------

      curve_df <- curve_df %>%
        dplyr::mutate(

          hover_text = paste0(
            "<b>", year_i, " \u2014 ", status_i, "</b>",
            "<br>",
            "Number of ", sample_unit(), "s: ",
            deployments,
            "<br>",
            "Species richness: ",
            round(richness, 1),
            "<br>",
            "SD: ",
            round(sd, 1)
          )
        )

      # -------------------------
      # Uncertainty ribbon
      # -------------------------

      ribbon_x <- c(
        curve_df$deployments,
        rev(curve_df$deployments)
      )

      ribbon_y <- c(
        curve_df$upper,
        rev(curve_df$lower)
      )

      fig <- fig %>%
        plotly::add_trace(

          x = ribbon_x,
          y = ribbon_y,

          type = "scatter",
          mode = "lines",

          fill = "toself",

          fillcolor = hex_to_rgba(
            colour_i,
            alpha = 0.15
          ),

          line = list(
            color = "rgba(0,0,0,0)",
            width = 0
          ),

          hoverinfo = "skip",

          showlegend = FALSE,

          legendgroup = curve_id,

          meta = "ribbon"
        )

      # -------------------------
      # Accumulation line
      # -------------------------

      fig <- fig %>%
        plotly::add_trace(

          x = curve_df$deployments,
          y = curve_df$richness,

          type = "scatter",
          mode = "lines",

          name = legend_name,

          legendgroup = curve_id,

          line = list(
            color = colour_i,
            dash = dash_i,
            width = 3
          ),

          text = curve_df$hover_text,

          hovertemplate = paste0(
            "%{text}",
            "<extra></extra>"
          ),

          showlegend = TRUE,

          meta = "line"
        )
    }

    # -----------------------------
    # Plot layout
    # -----------------------------

    fig <- fig %>%
      plotly::layout(

        title = list(
          text = if (
            is.null(title_lab)
          ) {
            ""
          } else {
            title_lab
          },

          x = 0.02,
          xanchor = "left"
        ),

        xaxis = list(
          title = list(
            text = paste0("Number of ", sample_unit(), "s")
          ),

          rangemode = "tozero",

          showgrid = TRUE,

          zeroline = FALSE
        ),

        yaxis = list(
          title = list(
            text = "Species richness"
          ),

          rangemode = "tozero",

          showgrid = TRUE,

          zeroline = FALSE
        ),

        legend = list(

          title = list(
            text = "<b>Year \u2014 Status</b>"
          ),

          orientation = "v",

          # Single click:
          # hide/show this curve
          itemclick = "toggle",

          # Double click:
          # isolate this curve
          itemdoubleclick = "toggleothers",

          # Makes ribbon + line respond together
          groupclick = "togglegroup"
        ),

        hovermode = "closest",

        hoverlabel = list(
          align = "left"
        ),

        font = plotly_font,

        margin = list(
          l = 80,
          r = 160,
          b = 70,
          t = 40
        )
      )

    # -----------------------------
    # Clean Plotly toolbar
    # -----------------------------

    fig <- fig %>%
      plotly::config(

        displaylogo = FALSE,

        responsive = TRUE,

        scrollZoom = FALSE,

        modeBarButtonsToRemove = c(
          "select2d",
          "lasso2d",
          "toggleSpikelines"
        )
      )

    # -----------------------------
    # Hover highlighting
    # Hover a line:
    #   - selected curve gets thicker
    #   - selected ribbon remains visible
    #   - all other curves dim
    # Move away:
    #   - reset opacity and line width
    # -----------------------------

    fig <- htmlwidgets::onRender(
      fig,

      "
    function(el, x) {

      function focusCurve(group) {

        el.data.forEach(function(trace, i) {

          var sameGroup =
            trace.legendgroup === group;

          var newOpacity =
            sameGroup ? 1 : 0.12;

          Plotly.restyle(
            el,
            {
              opacity: newOpacity
            },
            [i]
          );

          if (trace.meta === 'line') {

            Plotly.restyle(
              el,
              {
                'line.width':
                  sameGroup ? 5 : 2
              },
              [i]
            );

          }

        });

      }

      function resetCurves() {

        el.data.forEach(function(trace, i) {

          Plotly.restyle(
            el,
            {
              opacity: 1
            },
            [i]
          );

          if (trace.meta === 'line') {

            Plotly.restyle(
              el,
              {
                'line.width': 3
              },
              [i]
            );

          }

        });

      }

      el.on(
        'plotly_hover',
        function(eventData) {

          if (
            !eventData.points ||
            !eventData.points.length
          ) {
            return;
          }

          var curveNumber =
            eventData.points[0].curveNumber;

          var trace =
            el.data[curveNumber];

          // Only trigger when hovering
          // an accumulation line, not
          // the uncertainty ribbon
          if (trace.meta !== 'line') {
            return;
          }

          focusCurve(
            trace.legendgroup
          );

        }
      );

      el.on(
        'plotly_unhover',
        function() {

          resetCurves();

        }
      );

    }
    "
    )

    fig
  }

  output[[
    metric_plot_id(
      "bioregion",
      "species_richness",
      "diagnostic"
    )
  ]] <- plotly::renderPlotly({

    req(input$bioregion)

    make_species_accumulation_plot(
      bioregion_name = input$bioregion
    )

  }) %>%
    bindCache(input$method, input$bioregion, "species_accumulation")

  # SPECIES SPECIFIC PLOTS ----
  # Species data include zero counts, so means are per sample
  bioregion_species_data <- function(selected_species, bioregion_name) {
    dplyr::filter(dat()$top_50_abundance, bioregion == bioregion_name, display_name %in% selected_species)
  }

  make_species_year_plot <- function(bioregion_name, selected_species) {
    df <- bioregion_species_data(selected_species, bioregion_name) %>%
      dplyr::mutate(value = count)
    validate(need(nrow(df) > 0, paste("No data available for", selected_species)))
    year_pointrange_plot(
      year_mean_se(df),
      if (isTRUE(input$method)) "Average abundance per transect" else "Average MaxN"
    )
  }

  bioregion_species_map_data <- function(selected_species, bioregion_name) {
    df <- bioregion_species_data(selected_species, bioregion_name)
    # BRUV species data already carry latitude and longitude; dive data don't
    if (!all(c("latitude_dd", "longitude_dd") %in% names(df))) {
      df <- dplyr::left_join(df, sample_locations(), by = c("campaignid", "sample", "sample_url"))
    }
    df
  }

  # Length frequency: proportion of the fish measured in each status that
  # fall in each 25 mm size class, so Fished and No-Take can be compared
  # even though they have different numbers of samples
  species_length_facet <- reactive({
    isTRUE(input[[metric_species_length_facet_id("bioregion", "species")]])
  })

  selected_species <- reactive({
    req(input[[metric_species_input_id("bioregion", "species")]])
  })

  species_length_df <- reactive({
    req(input$bioregion)
    dat()$species_length_data %>%
      dplyr::filter(
        bioregion == input$bioregion,
        display_name == selected_species(),
        !is.na(length_mm),
        !is.na(status)
      ) %>%
      dplyr::mutate(year = factor(year, levels = sort(unique(year))))
  })

  make_species_length_plot <- function(df, facet_by_year = FALSE) {
    validate(need(nrow(df) > 0, paste("No length measurements available for", selected_species())))

    # Longest fish measured: one dashed line for each year panel, or one line
    # for all years when the plot isn't split by year
    max_df <- dplyr::filter(df, count > 0)
    max_df <- if (facet_by_year) {
      dplyr::summarise(dplyr::group_by(max_df, year), max_length = max(length_mm), .groups = "drop")
    } else {
      dplyr::summarise(max_df, max_length = max(length_mm))
    }
    max_df$label <- paste0("Max ", scales::comma(max_df$max_length), " mm")

    p <- ggplot(df, aes(x = length_mm, fill = status, weight = count)) +
      geom_histogram(
        aes(y = after_stat(density * width)),
        binwidth = 25,
        boundary = 0,
        position = "identity",
        alpha = 0.65,
        colour = "white",
        linewidth = 0.2
      ) +
      geom_vline(
        data = max_df, aes(xintercept = max_length), inherit.aes = FALSE,
        linetype = "dashed", linewidth = 0.6, colour = dpird_cols[["navy"]]
      ) +
      geom_text(
        data = max_df, aes(x = max_length, y = Inf, label = label), inherit.aes = FALSE,
        hjust = 1.05, vjust = 1.6, size = 4.5, family = plot_font, colour = dpird_cols[["navy"]]
      ) +
      scale_fill_status(drop = FALSE) +
      scale_x_continuous(expand = expansion(mult = c(0.01, 0.02))) +
      scale_y_continuous(labels = scales::label_percent()) +
      labs(x = "Fish length (mm)", y = "Proportion of fish measured", fill = NULL) +
      theme_minimal(base_size = 18, base_family = plot_font) +
      dashboard_text() +
      theme(legend.position = "bottom", panel.grid.minor = element_blank())

    if (facet_by_year) {
      p <- p +
        facet_wrap(~ year, ncol = 3) +
        theme(strip.text = element_text(size = 16, face = "bold"))
    }
    p
  }

  # Height grows with the number of year panels: 375 px per row of three
  output[[metric_species_length_ui_id("bioregion", "species")]] <- renderUI({
    plot_height <- if (species_length_facet()) {
      375 * max(1, ceiling(dplyr::n_distinct(species_length_df()$year) / 3))
    } else {
      500
    }
    metric_plotOutput(prefix = "bioregion", metric_id = "species", which = "length", height = plot_height)
  })

  output[[metric_plot_id("bioregion", "species", "length")]] <- renderPlot({
    make_species_length_plot(species_length_df(), facet_by_year = species_length_facet())
  }) |>
    bindCache(input$method, input$bioregion, selected_species(), species_length_facet(), "species_length")

  # ABUNDANCE AND BIOMASS DIAGNOSTIC PLOTS ----
  # Top 10 species in each year, Fished vs No-Take
  make_ab_diagnostic_plot <- function(metric_id, bioregion_name) {
    df <- dat()$top_10_diagnostic_a_and_b %>%
      dplyr::filter(bioregion == bioregion_name, metric == metric_id, year %in% diagnostic_years())

    validate(need(nrow(df) > 0, paste("No diagnostic data available for", bioregion_name)))

    # Species in the top 10 for only one year are in bold
    unique_species <- df %>%
      dplyr::distinct(year, scientific) %>%
      dplyr::count(scientific, name = "n_years") %>%
      dplyr::filter(n_years == 1) %>%
      dplyr::pull(scientific)

    # Order species within each year by their mean across Fished and No-Take
    plot_df <- df %>%
      dplyr::group_by(year, scientific) %>%
      dplyr::mutate(order_value = mean(value, na.rm = TRUE)) %>%
      dplyr::ungroup() %>%
      dplyr::mutate(
        species_label = species_md_label(paste(genus, species), australian_common_name, scientific %in% unique_species),
        species_label = tidytext::reorder_within(species_label, order_value, year)
      )

    # e.g. "Biomass of teleosts >= 20 cm" -> "Average biomass of teleosts >= 20 cm per BRUV (kg)"
    metric_label <- metric_defs[[metric_id]]
    x_lab <- paste(
      "Average", sub("^(.)", "\\L\\1", metric_label, perl = TRUE), "per", sample_unit(),
      if (startsWith(metric_label, "Biomass")) "(kg)" else ""
    )

    dodge <- position_dodge(width = 0.75)

    ggplot(plot_df, aes(x = value, y = species_label, fill = status)) +
      geom_col(position = dodge) +
      geom_errorbar(
        aes(xmin = pmax(value - se, 0), xmax = value + se),
        orientation = "y", position = dodge, width = 0.3
      ) +
      facet_wrap(~year, scales = "free_y") +
      tidytext::scale_y_reordered() +
      scale_fill_status() +
      scale_x_continuous(
        transform = scales::pseudo_log_trans(base = 10),
        expand = expansion(mult = c(0, 0.08))
      ) +
      labs(x = trimws(x_lab), y = NULL, fill = NULL) +
      theme_classic_dashboard() +
      theme(
        legend.position = "bottom",
        axis.text.y = ggtext::element_markdown(size = 14),
        strip.background = element_blank(),
        strip.text = element_text(size = 16, face = "bold")
      )
  }

  # Diagnostic plot for the chosen metric ----
  # CTI: thermal niche plots; size, large fish, fish group, fishery and feeding
  # metrics: top 10 species by year. Height grows with the number of years.
  # The plot's height is set here, in the page, because cached plots take
  # their size from the page rather than from renderPlot(height = ...)
  output$bioregion_diagnostic_metric_ui <- renderUI({
    metric_plotOutput(
      prefix = "bioregion",
      metric_id = "metric",
      which = "diagnostic",
      height = diagnostic_plot_height()
    )
  })

  output$bioregion_diagnostic_metric <- renderPlot({
    req(input$bioregion, input$metric %in% c("cti", ab_diagnostic_metrics))

    if (identical(input$metric, "cti")) {
      make_top_cti_year_plot(input$bioregion)
    } else {
      make_ab_diagnostic_plot(input$metric, input$bioregion)
    }
  }) |>
    bindCache(input$method, input$bioregion, input$metric, isTRUE(input$diagnostic_all_years), "metric_diagnostic")

  # Text for the chosen metric ----
  # Descriptions are written in R/metric_ui.R and may hold <em> for species names
  output$metric_description <- renderUI({
    req(input$metric)
    HTML(metric_descriptions[[input$metric]])
  })

  # Card titles: "<metric> - Temporal trends" and "<metric> - Spatial trends".
  # For a single species, its name (scientific name in italics) is the metric.
  metric_title <- reactive({
    req(input$metric)
    if (identical(input$metric, "species")) {
      sp <- input[[metric_species_input_id("bioregion", "species")]]
      req(sp)
      parts <- regmatches(sp, regexec("^(\\S+) (\\S+)(.*)$", sp))[[1]]
      if (length(parts) == 4) {
        sci <- if (parts[3] %in% c("spp", "sp", "spp.", "sp.")) paste0("<em>", esc(parts[2]), "</em> ", esc(parts[3]))
               else paste0("<em>", esc(parts[2]), " ", esc(parts[3]), "</em>")
        paste0(sci, esc(parts[4]))
      } else {
        esc(sp)
      }
    } else {
      esc(metric_defs[[input$metric]])
    }
  })

  output$metric_panel_title <- renderUI(HTML(paste(metric_title(), "\u2013 Temporal trends")))
  output$metric_panel_spatial_title <- renderUI(HTML(paste(metric_title(), "\u2013 Spatial trends")))

  output$metric_diagnostic_title <- renderText({
    req(input$metric)
    if (identical(input$metric, "cti")) "Diagnostic plots" else "Top 10 species by year"
  })
}
