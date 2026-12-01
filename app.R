library(shiny)
library(bslib)
library(terra)
library(leaflet)
library(sf)

ui <- page_navbar(
  title = "Chicago Park District Scorecard",
  
  # Biodiversity Tab
  nav_panel(
    "Biodiversity",
    page_sidebar(
      sidebar = sidebar(
        h4("Biodiversity Metrics"),
        selectInput(
          "metric_category",
          "Metric Category:",
          choices = c(
            "Species Presence & Richness" = "species_richness",
            "Habitat Quality" = "habitat_quality",
            "Invasive Species Presence & Control" = "invasive_species",
            "Connectivity of Habitats" = "connectivity",
            "Management Level" = "management",
            "Rare, Threatened, & Endangered Species" = "rte_species",
            "Protection Status" = "protection"
          ),
          selected = "habitat_quality"
        ),
        hr(),
        # Dynamic UI based on selected category
        uiOutput("metric_controls"),
        hr(),
        uiOutput("metric_description")
      ),
      card(
        card_header(textOutput("map_title")),
        leafletOutput("map", height = 600)
      )
    )
  ),
  
  # Ecosystem Services Tab
  nav_panel(
    "Ecosystem Services",
    card(
      card_header("Ecosystem Services"),
      p("Ecosystem services content will go here.")
    )
  ),
  
  # People Tab
  nav_panel(
    "People",
    card(
      card_header("People"),
      p("People-related content will go here.")
    )
  )
)

server <- function(input, output, session) {
  # Read in your pre-calculated stopover rasters
  spring_raster <- rast("data/stopover_16264_spring_eta_masked.tif")
  fall_raster   <- rast("data/stopover_16264_fall_eta_masked.tif")
  
  # Read in connectivity rasters for both seasons
  connectivity_rasters <- list(
    spring = list(
      permeability = rast("data/stopover_KLOT_spring_continuity.tif"),
      core         = rast("data/stopover_KLOT_spring_core_habitat.tif"),
      potential    = rast("data/stopover_KLOT_spring_connection_corridors.tif")
    ),
    fall = list(
      permeability = rast("data/stopover_KLOT_fall_continuity.tif"),
      core         = rast("data/stopover_KLOT_fall_core_habitat.tif"),
      potential    = rast("data/stopover_KLOT_fall_connection_corridors.tif")
    )
  )
  
  # Core habitat statistics per season
  core_stats <- list(
    spring = list(patches = 19, area_km2 = 1157.706),
    fall   = list(patches = 20, area_km2 = 1168.686)
  )
  
  # Dynamic controls based on selected metric category
  output$metric_controls <- renderUI({
    if (input$metric_category == "habitat_quality") {
      tagList(
        h5("Migratory Bird Stopover"),
        radioButtons(
          "season",
          "Migration Season:",
          choices = c("Spring" = "spring", "Fall" = "fall"),
          selected = "spring"
        ),
        checkboxInput("show_stopover", "Show Stopover Density Layer", value = TRUE)
      )
    } else if (input$metric_category == "connectivity") {
      tagList(
        h5("Connectivity Layers"),
        radioButtons(
          "conn_season",
          "Migration Season:",
          choices = c("Spring" = "spring", "Fall" = "fall"),
          selected = "fall"
        ),
        checkboxInput("show_permeability", "Landscape Permeability", value = TRUE),
        checkboxInput("show_core", "Core Habitat", value = FALSE),
        checkboxInput("show_potential", "Connectivity Potential", value = FALSE)
      )
    } else {
      p("Additional layer controls will appear here when data is available.")
    }
  })
  
  # Dynamic description based on selected metric category
  output$metric_description <- renderUI({
    descriptions <- list(
      species_richness = "Species presence and richness metrics quantify the number and diversity of species in an area.",
      habitat_quality = "Habitat quality metrics assess the suitability of areas for wildlife. Migratory bird stopover density indicates important rest and refueling sites during migration.",
      invasive_species = "Invasive species metrics track the presence and management of non-native species that threaten ecosystem health.",
      connectivity = "Connectivity metrics measure how well habitats are connected, allowing species movement and gene flow.",
      management = "Management level metrics indicate the intensity and type of land management practices.",
      rte_species = "Tracks the presence of rare, threatened, endangered species and species of conservation concern.",
      protection = "Protection status indicates the legal designation and level of conservation protection for areas."
    )
    
    p(descriptions[[input$metric_category]])
  })
  
  # Map title
  output$map_title <- renderText({
    titles <- list(
      species_richness = "Species Presence & Richness",
      habitat_quality = "Habitat Quality - Bird Stopover Density",
      invasive_species = "Invasive Species Presence & Control",
      connectivity = "Habitat Connectivity",
      management = "Management Level",
      rte_species = "Rare, Threatened, & Endangered Species",
      protection = "Protection Status"
    )
    titles[[input$metric_category]]
  })
  
  # Reactive raster based on selected metric and season
  current_raster <- reactive({
    if (input$metric_category == "habitat_quality" && !is.null(input$season)) {
      if (input$season == "spring") spring_raster else fall_raster
    } else {
      NULL
    }
  })
  
  output$map <- renderLeaflet({
    # Base map using OpenStreetMap (no API key required)
    leaflet() %>%
      addTiles() %>%
      setView(lng = -87.6298, lat = 41.8781, zoom = 10)
  })
  
  # Update raster layer for non-connectivity categories
  observe({
    if (input$metric_category != "connectivity") {
      r <- current_raster()
      
      show_layer <- input$show_stopover
      if (is.null(show_layer)) show_layer <- TRUE  # checkbox not rendered yet
      
      if (!is.null(r) && isTRUE(show_layer)) {
        pal <- colorNumeric(
          palette = c("#fff7ec", "#fee8c8", "#fdd49e", "#fdbb84",
                      "#fc8d59", "#ef6548", "#d7301f", "#b30000", "#7f0000"),
          domain = c(0, max(values(r), na.rm = TRUE)),
          na.color = "transparent"
        )
        
        legend_title <- paste(tools::toTitleCase(input$season), "Stopover<br>Density")
        
        leafletProxy("map") %>%
          clearImages() %>%
          clearControls() %>%
          addRasterImage(r, colors = pal, opacity = 0.7, project = FALSE) %>%
          addLegend(
            position = "bottomright",
            pal = pal,
            values = values(r),
            title = legend_title
          )
      } else {
        leafletProxy("map") %>%
          clearImages() %>%
          clearControls()
      }
    }
  })
  
  # Update connectivity layers (season-aware, with overlay capability)
  observe({
    if (input$metric_category != "connectivity") return()
    
    season <- input$conn_season
    if (is.null(season)) return()  # radio button not rendered yet
    
    rasters <- connectivity_rasters[[season]]
    stats   <- core_stats[[season]]
    
    leafletProxy("map") %>%
      clearImages() %>%
      clearControls()
    
    # Landscape Permeability (shades of gray)
    if (isTRUE(input$show_permeability)) {
      r <- rasters$permeability
      pal_perm <- colorNumeric(
        palette = gray.colors(256, start = 0.85, end = 0.1),  # light gray -> near black, no white
        domain = c(0, max(values(r), na.rm = TRUE)),
        na.color = "transparent"
      )
      leafletProxy("map") %>%
        addRasterImage(r, colors = pal_perm, opacity = 0.6, project = FALSE,
                       group = "Landscape Permeability") %>%
        addLegend(position = "bottomright", pal = pal_perm, values = values(r),
                  title = "Landscape<br>Permeability", layerId = "legend_perm")
    }
    
    # Core Habitat (viridis)
    if (isTRUE(input$show_core)) {
      # Core habitat is a single class: treat any non-NA, non-zero cell as core
      # and draw it as one solid yellow polygon layer
      r <- rasters$core
      r_core <- ifel(is.na(r) | r == 0, NA, 1)
      pal_core <- colorNumeric(
        palette = c("#FFD700", "#FFD700"),
        domain = c(0, 1),
        na.color = "transparent"
      )
      leafletProxy("map") %>%
        addRasterImage(r_core, colors = pal_core, opacity = 0.6, project = FALSE,
                       group = "Core Habitat") %>%
        addLegend(position = "bottomleft",
                  colors = "#FFD700",
                  labels = "Core habitat",
                  opacity = 0.6,
                  title = "Core<br>Habitat", layerId = "legend_core")
    }
    
    # Connectivity Potential (viridis)
    if (isTRUE(input$show_potential)) {
      r <- rasters$potential
      pal_potential <- colorNumeric(
        palette = viridis::viridis(256),
        domain = c(0, max(values(r), na.rm = TRUE)),
        na.color = "transparent"
      )
      leafletProxy("map") %>%
        addRasterImage(r, colors = pal_potential, opacity = 0.6, project = FALSE,
                       group = "Connectivity Potential") %>%
        addLegend(position = "topright", pal = pal_potential, values = values(r),
                  title = "Connectivity<br>Potential", layerId = "legend_potential")
    }
    
    # Season-specific core habitat statistics (always shown in connectivity mode)
    fmt <- function(x) if (is.na(x)) "N/A" else format(x, big.mark = ",")
    leafletProxy("map") %>%
      addControl(
        html = paste0(
          '<div style="background: white; padding: 10px; border-radius: 5px; box-shadow: 0 0 15px rgba(0,0,0,0.2);">',
          '<h5 style="margin-top: 0; margin-bottom: 10px;"><strong>Core Habitat Statistics (',
          tools::toTitleCase(season), ')</strong></h5>',
          '<p style="margin: 5px 0;"><strong>Number of core patches:</strong> ', fmt(stats$patches), '</p>',
          '<p style="margin: 5px 0;"><strong>Total core area (km²):</strong> ', fmt(stats$area_km2), '</p>',
          '</div>'
        ),
        position = "topleft"
      )
  })
}

shinyApp(ui, server)