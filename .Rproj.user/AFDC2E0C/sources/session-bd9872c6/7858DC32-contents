# app.R (top header)
library(shiny)
library(shinydashboard)
library(tidyverse)
library(sf)
library(leaflet)
library(plotly)

# source pre-processing and helper functions (project-local)
source("data_prep.R")
source("helpers.R")

# UI and server should follow below
#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/



# Header
header <- dashboardHeader(
  title = "AirBnB Listings"
)

# Sidebar
sidebar <- dashboardSidebar(width = 200,
                            sidebarMenu(id = "pages",
                                        menuItem("Charts", tabName = "Box_plot",
                                                 icon = icon("chart-line")),
                                        menuItem("Map", tabName= "map", icon=icon("map-marker-alt"))
                            )
)

# Body
body <- dashboardBody(
  tabItems(
    tabItem("Box_plot",
            fluidRow(
              valueBoxOutput(outputId = "count"), valueBoxOutput(outputId = "prop"),
              valueBoxOutput(outputId = "med") ),
            fluidRow(
              tabBox(side = "left", id = "tabset", height = "500px",
                     tabPanel("charts",
                              fluidRow(box(plotlyOutput("plots", height = 500,
                                                        width = 600)))),
                     tabPanel("Data table", height = "500px",
                              dataTableOutput("table"))),
              box(side = "right", height = "200px", title = "Welcome to London!"),
              box(side = "right", height = "385px", title = "Controls",
                  sliderInput(inputId = "range", label = "Select price range:",
                              min = min(listings_2$price, na.rm = TRUE), 
                              max = max(listings_2$price, na.rm = TRUE),
                              value = c(min(listings_2$price, na.rm = TRUE), 
                                        quantile(listings_2$price, 0.95, na.rm = TRUE))),  # Initial value up to 95th percentile to avoid extreme outliers
                  selectInput(inputId = "select", label = "Select group:", 
                              choices = c("Box plots", "Violin plots"))))),
    tabItem("map",
            fluidRow(box(title = "Map of listings in London", 
                         leafletOutput("map", height = 600, width = 700))) ) ) )

# Use dashboardPage() to get ui
ui <- dashboardPage(header, sidebar, body)  


# Build Server
server <- function(input, output) {
  output$count <- renderValueBox(valueBox("Number of listings", 
                                          num_listings(input$range),
                                          icon = icon("house-user") ))
  
  output$prop <- renderValueBox(valueBox("Private rooms", 
                                         paste0(num_private_rooms(input$range),
                                                "% of listings in range"),
                                         icon = icon("eye"), color = "orange") )
  
  output$med <- renderValueBox(valueBox("Median price", 
                                        paste0(median_price(input$range), "£"), 
                                        icon = icon("money-bill-alt"), color = "olive") )
  
  
  output$plots <- renderPlotly(ggplotly(make_plots(input$range, input$select)))
  
  output$table <- renderDataTable(filter(listings_2, price >= input$range[1], 
                                         price <= input$range[2]) %>% 
                                    select(c(name, room_type, price)), 
                                  options = list(lengthMenu = c(5, 30, 50)))
  
  output$map <- renderLeaflet(map_london)
}

shinyApp(ui, server)


