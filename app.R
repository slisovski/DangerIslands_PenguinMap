# Shiny web application to display Penguin Movements from the Danger Islands Expedition 2025

library(shiny)
library(shinythemes)
library(shinydashboard)
library(shinyWidgets)
library(htmlwidgets)

library(dplyr)

library(sf)
sf_use_s2()

library(leaflet)
library(leafem)

{
  druid_ids <- tibble(
    argos_id = c(
      "69098ff3448200353a4c028f",
      "69098ff2448200353a4c028d",
      "69098ff1448200353a4c028b",
      "69098ff1448200353a4c028a",
      "69098ff0448200353a4c0289",
      "69098ff0448200353a4c0288",
      "69098ff3448200353a4c028e",
      "69098fef448200353a4c0287",
      "69098ff2448200353a4c028c"
    ),
    uuid = c(
      "06e6",
      "06e8",
      "06e9",
      "06ee",
      "06e3",
      "06eb",
      "06ed",
      "06e0",
      "06e5"
    ),
    species = c(
      "Gentoo penguin",
      "Gentoo penguin",
      "Adélie penguin",
      "Adélie penguin",
      "Adélie penguin",
      "Adélie penguin",
      "Adélie penguin",
      "Adélie penguin",
      "Gentoo penguin"
    )
  )
  
  
  dat <- readr::read_csv("https://raw.githubusercontent.com/slisovski/PDat/main/data/druid/latest/druid_tracks.csv") %>%
    mutate(timestamp = as.POSIXct(timestamp)) %>%
    filter(timestamp >= as.POSIXct("2025-11-27 23:00:58", tz = "UTC")) %>%
    left_join(druid_ids) %>% st_as_sf(coords = c("longitude", "latitude"), crs = 4326)
  
  pal <- colorFactor(
    palette = rainbow(length(unique(dat$uuid))),
    domain = unique(dat$uuid)
  )
  
  bb <- st_bbox(dat)
}


# Define UI for application that draws a histogram
ui <- fluidPage(
  
  div(class = "nav",
      
      tags$style(HTML(".navbar .navbar-header {float: left; }.navbar .navbar-nav {float: right;}.container {min-width: 950px}")),
      
      tags$head(
        tags$link(rel = "stylesheet", type = "text/css", href = "styles.css")
      ),

      navbarPage(theme = shinytheme("flatly"), 
                 collapsible = TRUE, fluid = TRUE,
                 id = "navbar",
                 windowTitle = "Danger Islands Expedition 2025",
                 title = HTML("<a style='text-decoration:none;cursor:default;color:#FFFFFF;' class='active' href='#'>Danger Islands: Adelie penguin movements</a>"), 
                 
                 {
                   tabPanel("Map",
                            div(class="outer",
                                tags$head(includeCSS("styles.css")),
                                
                                leafletOutput("OutbreakMap", width="100%", height="100%")
                            ))
                 })
  )
)


# Define server logic required to draw a histogram
server <- function(input, output) {

  output$OutbreakMap <- renderLeaflet({
    
    map <- leaflet(options = leafletOptions(zoomControl = TRUE)) %>%
      fitBounds(
        lng1 = unname(bb["xmin"]),
        lat1 = unname(bb["ymin"]),
        lng2 = unname(bb["xmax"]),
        lat2 = unname(bb["ymax"])
      ) %>%
      addProviderTiles("Esri.WorldImagery", group = "ESRI Sattelite") %>%
      addProviderTiles("OpenStreetMap.France", group = "OpenStreetMap") %>%
      addLayersControl(
        baseGroups = c("OpenStreetMap", "Sattelite"),
        options = layersControlOptions(collapsed = FALSE)
      )


    for(id in unique(dat$uuid)) {

      sub_track <- dat %>% filter(uuid == id) %>%
        arrange(timestamp) %>%
        group_by(uuid, species) %>%
        summarise(do_union = FALSE) %>%
        st_cast("LINESTRING")

      sub_points <- dat %>% filter(uuid == id) %>%
        arrange(timestamp)

      map <- map %>%
        addPolylines(
          data = sub_track,
          color = pal(sub_track$uuid),
          weight = 2,
          opacity = 0.8,
          group = id,
          label = ~paste0("ID: ", uuid, "   Species: ", species),
          highlightOptions = highlightOptions(weight = 4, color = "yellow", bringToFront = TRUE)
        ) %>%

        addCircleMarkers(
          data = sub_points,
          radius = 2,            # small points
          color = pal(sub_points$uuid),
          fillOpacity = 0.7,
          stroke = FALSE,
          group = id,            # belongs to same toggle group
          label = ~paste0("ID: ", uuid,
                          "<br>Species: ", species,
                          "<br>Time: ", timestamp)
        )
    }
    
    return(map)

  })
  
}

# Run the application 
shinyApp(ui = ui, server = server)
