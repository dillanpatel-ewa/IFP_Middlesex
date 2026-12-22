#shiny version
#thanks to https://towardsdatascience.com/eye-catching-animated-maps-in-r-a-simple-introduction-3559d8c33be1/
#and https://programminghistorian.org/en/lessons/shiny-leaflet-newspaper-map-tutorial
#and https://rstudio.github.io/leaflet/articles/shiny.html
#actual code from ChatGPT
#for the tutorials
#most of the prep work is in GIS.R

#initialize
library(sf)
library(dplyr)
library(stringr)
library(leaflet)
library(shiny)
library(shinyWidgets)
library(purrr)
library(rsconnect)
library(RCurl)

#save packages
writeManifest()

hex_obs_fells <- readRDS("hex_obs_fells.rds")

species_list <- unique(hex_obs_fells$Species)

color_pal <- colorFactor(
  palette = c("red", "orange", "gold", "green", "blue", "violet"),
  domain = species_list,
  na.color = NA
)


#now set up Shiny
ui <- fluidPage(
  titlePanel("Invasive Flora in Middlesex Fells, 2022-2026"),
  sidebarLayout(
    sidebarPanel(
      sliderInput(
        "date_range",
        "Select Observation Date Range:",
        min = min(hex_obs_fells$Date, na.rm = TRUE), 
        max = max(hex_obs_fells$Date, na.rm = TRUE),
        value = c(min(hex_obs_fells$Date), 
                  max(hex_obs_fells$Date)),
        timeFormat = "%Y-%m-%d"
      )
    ),
    mainPanel(
      actionButton("select_all", "Select All"),
      actionButton("deselect_all", "Deselect All"),
      leafletOutput("hex_map", height = 700)
    )
  )
)

server <- function(input, output, session) {
  filtered_hex <- reactive({
    
    ## First filter by date
    filtered_obs <-
      hex_obs_fells %>%
      st_drop_geometry() %>%
      filter(
        Date >= input$date_range[1],
        Date <= input$date_range[2]
      )
    
    ## Stage 1: Combine observations within each species
    species_popup <-
      filtered_obs %>%
      arrange(index, Species, desc(Date)) %>%
      group_by(index, Species) %>%
      summarise(
        species_block = paste0(
          paste0(
            "<h4>",
            first(Species),
            " (", n(), " observation",
            ifelse(n() == 1, "", "s"),
            ")</h4>"),
          paste(
            paste0(
              "<b>Observation Date:</b> ", Date, "<br>",
              "<b>User:</b> ", User, "<br>",
              "<b>Phenology:</b> ", Plant.phenology, "<br>",
              "<b>Density:</b> ", Invasive.canopy.coverage..1.m.2.sample., "<br>",
              "<b>Area:</b> ", Count.of.square.units.at.location,
              " m<sup>2</sup><br>",
              "<b>Distribution:</b> ", Distribution, "<br>",
              "<b>Invasion characteristics:</b> ", Invasion.characteristics, "<br>",
              "<b>Removal:</b> ", Remediation.action., "<br>",
              "<b>Link:</b> <a href='", Observation.URL,
              "' target='_blank'>View observation</a>"
            ),
            collapse = "<hr>"
          )
        ),
        n_obs = n(),
        .groups = "drop"
      )
    
    ## Stage 2: Combine species within each hexagon
    popup_table <-
      species_popup %>%
      group_by(index) %>%
      summarise(
        popup_info = paste0(
          "<div style='max-height:500px; overflow-y:auto;'>",
          paste(
            species_block,
            collapse = "<hr style='border:2px solid #666;'>"
          ),
          "</div>"
        ),
        n_obs = sum(n_obs),
        .groups = "drop"
      )
    
    ## Join back to the hexagons
      hex_obs_fells %>%
      filter(
        Date >= input$date_range[1],
        Date <= input$date_range[2]
      ) %>%
      left_join(
        popup_table,
        by = "index"
      )

    
  })

# Initial empty map
output$hex_map <- renderLeaflet({
  leaflet() %>%
    setView(-71.1, 42.45, 13.5) %>%
    addProviderTiles(providers$OpenStreetMap) 
  
})

#update hexagons by species
observe({
  df <- filtered_hex()
  req(nrow(df) > 0)
  
  if (nrow(df) == 0) {
    leafletProxy("hex_map") %>% clearShapes()
    return()
  }

# Split data by species for one call per species
species_split <- split(df, df$Species)

# Use leafletProxy to update map
map_proxy <- leafletProxy("hex_map", data = df) %>%
  clearShapes() %>%
  clearControls()

# Add polygons per species efficiently
walk(names(species_split), function(sp) {
  sp_df <- species_split[[sp]]
  if(nrow(sp_df) > 0){
    map_proxy <<- map_proxy %>%
      addPolygons(
        data = sp_df,
        fillColor = ~color_pal(Species),
        color = "black",
        weight = 1,
        fillOpacity = 0.4,
        popup = ~popup_info,
        group = sp,
              ) 
  }
})
  
# Add legend (only species currently present)
map_proxy <- map_proxy %>%
  addLegend(
    position = "bottomright",
    pal = color_pal,
    values = df$Species,
    title = "Invasive Species",
    opacity = 1
  )
  
# Add layers control
map_proxy %>%
  addLayersControl(
    overlayGroups = names(species_split),
    options = layersControlOptions(collapsed = FALSE)
  ) })

# Select All species
observeEvent(input$select_all, {
  leafletProxy("hex_map") %>%
    showGroup(species_list)
})

# Deselect All species
observeEvent(input$deselect_all, {
  leafletProxy("hex_map") %>%
    hideGroup(species_list)
})
}

shinyApp(ui, server)
