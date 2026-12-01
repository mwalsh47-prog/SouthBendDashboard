library(shiny)
library(leaflet)
library(sf)
library(dplyr)
library(ggplot2)


parks <- read.csv(
  "DashboardData/Parks_Locations_and_Features.csv"
)

facilities <- read.csv(
  "DashboardData/Public_Facilities.csv"
)

census <- st_read(
  "DashboardData/2020_CensusData/2020_CensusData.shp",
  quiet = TRUE
)


pal <- colorNumeric(
  palette = "YlOrRd",
  domain = census$A00002_2
)


ui <- fluidPage(
  
  titlePanel("South Bend Community Resources Dashboard"),
  
  tabsetPanel(
    
    
    tabPanel(
      "Population Density Map",
      
      leafletOutput(
        "map",
        height = 700
      )
    ),
    
    
    tabPanel(
      
      "Parks Analysis",
      
      br(),
      
      h3("Number of Parks by Type"),
      
      plotOutput(
        "parks_plot",
        height = "600px"
      )
      
    ),
    
    
    tabPanel(
      
      "Facilities Analysis",
      
      br(),
      
      h3("Public Facilities by Type"),
      
      plotOutput(
        "facility_plot",
        height = "600px"
      )
      
    )
    
  )
  
)


server <- function(input, output) {

  
  output$map <- renderLeaflet({
    
    leaflet() %>%
      
      setView(
        lng = -86.25,
        lat = 41.68,
        zoom = 11
      ) %>%
      
      addTiles() %>%
      
      addPolygons(
        data = census,
        fillColor = ~pal(A00002_2),
        fillOpacity = 0.7,
        weight = 1,
        color = "black",
        popup = ~paste(
          "<b>Population Density:</b>",
          round(A00002_2, 0),
          "people per square mile"
        ),
        group = "Population Density"
      ) %>%
      
      addCircleMarkers(
        data = facilities,
        lng = ~Lon,
        lat = ~Lat,
        color = "blue",
        radius = 5,
        fillOpacity = 0.8,
        popup = ~paste(
          "<b>",
          POPL_NAME,
          "</b><br>",
          POPL_TYPE
        ),
        group = "Public Facilities"
      ) %>%
      
      addCircleMarkers(
        data = parks,
        lng = ~Lon,
        lat = ~Lat,
        color = "green",
        radius = 5,
        fillOpacity = 0.8,
        popup = ~paste(
          "<b>",
          Park_Name,
          "</b><br>",
          Park_Type
        ),
        group = "Parks"
      ) %>%
      
      addLegend(
        pal = pal,
        values = census$A00002_2,
        title = "Population Density"
      ) %>%
      
      addLayersControl(
        overlayGroups = c(
          "Population Density",
          "Public Facilities",
          "Parks"
        ),
        options = layersControlOptions(
          collapsed = FALSE
        )
      )
    
  })
  
  
  output$parks_plot <- renderPlot({
    
    parks %>%
      
      count(Park_Type) %>%
      
      arrange(desc(n)) %>%
      
      ggplot(
        aes(
          x = reorder(Park_Type, n),
          y = n
        )
      ) +
      
      geom_col(
        fill = "forestgreen"
      ) +
      
      coord_flip() +
      
      labs(
        title = "South Bend Parks by Type",
        x = "Park Type",
        y = "Number of Parks"
      ) +
      
      theme_minimal()
    
  })
  
  
  output$facility_plot <- renderPlot({
    
    facilities %>%
      
      count(POPL_TYPE) %>%
      
      arrange(desc(n)) %>%
      
      ggplot(
        aes(
          x = reorder(POPL_TYPE, n),
          y = n
        )
      ) +
      
      geom_col(
        fill = "steelblue"
      ) +
      
      coord_flip() +
      
      labs(
        title = "Public Facilities by Type",
        x = "Facility Type",
        y = "Number of Facilities"
      ) +
      
      theme_minimal()
    
  })
  
}


shinyApp(
  ui = ui,
  server = server
)