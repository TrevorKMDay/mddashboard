#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(tidyverse)

library(tigris)
library(canadianmaps)

library(sf)
library(janitor)
library(readr)
library(ggrepel)
library(patchwork)



# Define UI for application that draws a histogram
ui <- fluidPage(

    # Application title
    titlePanel("Manifest Destiny"),


    plotOutput("us_plot")

)

# Define server logic required to draw a histogram
server <- function(input, output) {

  output$us_plot <- renderPlot(

    ggplot() +
      geom_sf(data = us_states_shift,
              fill = NA,
              color = "darkgray") +
      theme_void() +
      scale_fill_viridis_d()

  )

  output$can_bc <- renderPlot(

    ggplot() +
      geom_sf(data = filter(canada, name == "BC"),
              fill = NA,
              color = "darkgray",
              aes(geometry = poly)) +
      theme_void() +
      scale_fill_viridis_d()

  )

  output$can_mid <- renderPlot(

    ggplot() +
      geom_sf(data = filter(canada, name == "Mid. Can."),
              fill = NA,
              color = "darkgray",
              aes(geometry = poly)) +
      theme_void() +
      scale_fill_viridis_d()

  )

  output$can_plains <- renderPlot(

    ggplot() +
      geom_sf(data = filter(canada, name == "Plains Can."),
              fill = NA,
              color = "darkgray",
              aes(geometry = poly)) +
      theme_void() +
      scale_fill_viridis_d()

  )

}

# Run the application
shinyApp(ui = ui, server = server)
