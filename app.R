# Shiny web application to display Penguin Movements from the Danger Islands Expedition 2025

library(shiny)
library(shinythemes)
library(shinydashboard)
library(shinyWidgets)
library(htmlwidgets)
library(viridisLite)

library(dplyr)

library(sf)
sf_use_s2()

library(leaflet)
library(leafem)

{
  url <- "https://raw.githubusercontent.com/slisovski/PDat/main/data/druid/latest/tracks_sf.rds"
  tracks_sf <- readRDS(url(url))
  
  pal <- colorFactor(
    palette = turbo(length(unique(tracks_sf$uuid))),
    domain = unique(tracks_sf$uuid)
  )
  
  bb <- st_bbox(tracks_sf)
}


ui <- bootstrapPage(
  
  tags$head(
    tags$link(href = "https://fonts.googleapis.com/css?family=Oswald", rel = "stylesheet"),
    tags$style(type = "text/css", "html, body {width:100%;height:100%; font-family: Oswald, sans-serif;}"),
    tags$script(src="https://cdnjs.cloudflare.com/ajax/libs/iframe-resizer/3.5.16/iframeResizer.contentWindow.min.js",
                type="text/javascript")
  ),
  
  leafletOutput("Map", width = "100%", height = "100%"),
  
  absolutePanel(
    top = 2, right = 20, style = "z-index:500; text-align: right;",
    tags$h2("Danger Islands Penguin Tracking Project"),
  ),
  
  absolutePanel(
    top = 140, left = 10, draggable = TRUE, width = "10%", style = "z-index:500; min-width: 200px;",
    selectInput(
      inputId = "ids",
      label = "",
      choices = "Loading…",   # placeholder
      selected = "Loading…"
    )
  ),
                
  absolutePanel(
    top = 100, left = 10, draggable = TRUE, width = "10%", style = "z-index:500; min-width: 200px;",
    selectInput(
      inputId = "species",
      label = "",
      selected = "All species",
      choices = c("All species", unique(tracks_sf$species)),
    )
  )
  
)

# Define server logic required to draw a histogram
server <- function(input, output, session) {

  tracksDat <- reactive({
    if(input$species!="All species") {
      out <- tracks_sf %>%
        filter(species == input$species)
      if(input$ids!="All IDs") {
        out <- out %>% filter(uuid == input$ids)
      }
    } else {
      out <- tracks_sf
      if(input$ids!="All IDs") {
        out <- out %>% filter(uuid == input$ids)
      }
    }
    out
  })
  
  observeEvent(tracksDat(), {
    
    df <- isolate(tracksDat())
    
    updateSelectInput(
      session,
      "ids",
      choices = c("All IDs", unique(df$uuid)),
      selected = "All IDs"
    )
  })
  
  ## Map
  {
      output$Map <- renderLeaflet({
        leaflet(options = leafletOptions(zoomControl = TRUE)) %>%
          fitBounds(
            lng1 = unname(bb["xmin"]),
            lat1 = unname(bb["ymin"]),
            lng2 = unname(bb["xmax"]),
            lat2 = unname(bb["ymax"])
          ) %>%
          addProviderTiles("OpenStreetMap.France", group = "OpenStreetMap")
        })
    
    
      observe({
        
        proxy <- leafletProxy("Map", data = tracksDat())
        proxy %>% clearControls() %>% clearGroup(group = "tracks")
        
        for(id in unique(tracksDat()$uuid)) {
        
          sub_track <- tracksDat() %>% filter(uuid == id) %>%
            arrange(timestamp) %>%
            group_by(uuid, species) %>%
            summarise(do_union = FALSE) %>%
            st_cast("LINESTRING")

          sub_points <- tracksDat() %>% filter(uuid == id) %>%
            arrange(timestamp)
        
          proxy <- proxy %>%
            addPolylines(
              data = sub_track,
              color = pal(sub_track$uuid),
              weight = 2,
              opacity = 0.8,
              group = "tracks",
              label = ~paste0("ID: ", uuid, "   Species: ", species),
              highlightOptions = highlightOptions(weight = 4, color = "yellow", bringToFront = TRUE)
            )  %>%

            addCircleMarkers(
              data = sub_points,
              radius = 2,
              color = pal(sub_points$uuid),
              fillOpacity = 0.7,
              stroke = FALSE,
              group = "tracks",
              label = ~paste0("ID: ", uuid,
                              "<br>Species: ", species,
                              "<br>Time: ", timestamp)
            )
        }
        
        proxy
        
      })
  }
  

}

# Run the application 
shinyApp(ui = ui, server = server)
