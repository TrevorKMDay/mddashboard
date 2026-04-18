library(shiny)
library(tidyverse)

library(sf)
library(janitor)
library(readr)
library(ggrepel)
library(patchwork)

us_states_shift <- readRDS("USA.rds")
canada <- readRDS("Canada.rds")
other_na <- readRDS("other_NA.rds")
IRR <- readRDS("IRR.rds")

# Define UI for application that draws a histogram
ui <- fluidPage(
    # Application title
    titlePanel("Manifest Destiny"),

    sidebarLayout(

      sidebarPanel(
        radioButtons("fill", "Fill", choices = c("Regions"))
      ),

      mainPanel(

        fluidRow(
          column(8, plotOutput("us_plot")),
          column(2, plotOutput("canada_col")),
          column(2, plotOutput("irr_plot")),
        ),
        # fluidRow(
        #   column(12, plotOutput("canada_row")),
        # ),

      )

    )


)

my_theme <- theme_void() +
  theme(legend.position = "none")

color_mapping <- c(
  "MAR" = "pink",
  "NER" = "darkred",
  "GLR" = "lightblue",
  "MPR" = "goldenrod",
  "FRR" = "purple",
  "SWR" = "darkgreen",
  "SER" = "burlywood2",
  "IRR" = "blue"
)

darkcolors <- scales::col_darker(color_mapping, amount = 45)

# Define server logic required to draw a histogram
server <- function(input, output) {

  output$us_plot <- renderPlot(

    ggplot() +
      geom_sf(data = us_states_shift,
              aes(fill = region, color = region)) +
      my_theme +
      scale_fill_manual(values = color_mapping) +
      scale_color_manual(values = darkcolors)

  )

  bc_plot <- ggplot() +
    geom_sf(data = filter(canada, name == "BC"),
            aes(geometry = poly, fill = region, color = region),
            ,) +
    my_theme +
    scale_fill_manual(values = color_mapping) +
    scale_color_manual(values = darkcolors)

  mc_plot <- ggplot() +
    geom_sf(data = filter(canada, name == "Mid. Can."),
            aes(geometry = poly, fill = region, color = region),
            ) +
    my_theme +
    scale_fill_manual(values = color_mapping)+
    scale_color_manual(values = darkcolors)

  pc_plot <- ggplot() +
    geom_sf(data = filter(canada, name == "Plains Can."),
            aes(geometry = poly, fill = region, color = region),
            ) +
    my_theme +
    scale_fill_manual(values = color_mapping)+
    scale_color_manual(values = darkcolors)

  qc_plot <- ggplot() +
      geom_sf(data = filter(canada, name == "Quebec"),
              aes(geometry = poly, fill = region, color = region),
              )+
    my_theme +
    scale_fill_manual(values = color_mapping)+
    scale_color_manual(values = darkcolors)

  ac_plot <- ggplot() +
      geom_sf(data = filter(canada, name == "Atl. Can."),
              aes(geometry = poly, fill = region, color = region),
              ) +
    my_theme +
    scale_fill_manual(values = color_mapping)+
    scale_color_manual(values = darkcolors)

  tc_plot <- ggplot() +
      geom_sf(data = filter(canada, name == "Can. Terr."),
              aes(geometry = poly, fill = region, color = region),
              ) +
    my_theme +
    scale_fill_manual(values = color_mapping)+
    scale_color_manual(values = darkcolors)



  mx_plot <- ggplot() +
    geom_sf(data = filter(other_na, name == "MxCA"),
            aes(geometry = geometry, fill = region, color = region),
    ) +
    my_theme +
    scale_fill_manual(values = color_mapping)+
    scale_color_manual(values = darkcolors)

  caribb_plot <- ggplot() +
    geom_sf(data = filter(other_na, name == "Caribb"),
            aes(geometry = geometry, fill = region, color = region),
    ) +
    my_theme +
    scale_fill_manual(values = color_mapping) +
    scale_color_manual(values = darkcolors)

  europe_plot <- ggplot() +
    geom_sf(data = filter(IRR, name == "Europe"),
            aes(geometry = geometry, fill = region, color = region),
    ) +
    my_theme +
    scale_fill_manual(values = color_mapping) +
    scale_color_manual(values = darkcolors)

  africa_plot <- ggplot() +
    geom_sf(data = filter(IRR, name == "Africa"),
            aes(geometry = geometry, fill = region, color = region),
    ) +
    my_theme +
    scale_fill_manual(values = color_mapping) +
    scale_color_manual(values = darkcolors)

  sa_plot <- ggplot() +
    geom_sf(data = filter(IRR, name == "South America"),
            aes(geometry = geometry, fill = region, color = region),
    ) +
    my_theme +
    scale_fill_manual(values = color_mapping) +
    scale_color_manual(values = darkcolors)

  asia_plot <- ggplot() +
    geom_sf(data = filter(IRR, name == "Asia"),
            aes(geometry = geometry, fill = region, color = region),
    ) +
    my_theme +
    scale_fill_manual(values = color_mapping) +
    scale_color_manual(values = darkcolors)

  australia_plot <- ggplot() +
    geom_sf(data = filter(IRR, name == "Oceania"),
            aes(geometry = geometry, fill = region, color = region),
    ) +
    my_theme +
    scale_fill_manual(values = color_mapping) +
    scale_color_manual(values = darkcolors)

  output$canada_row <- renderPlot(

    tc_plot + bc_plot + pc_plot + mc_plot + qc_plot + ac_plot +
      mx_plot + caribb_plot + # tc_plot +
      plot_layout(nrow = 1, widths = 1)

  )

  output$canada_col <- renderPlot(

    tc_plot / bc_plot / pc_plot / mc_plot / qc_plot / ac_plot +
      plot_layout(ncol = 1, widths = 1)

  )

  output$tc_mx_cb_plot <- renderPlot(

    mx_plot / caribb_plot

  )

  output$irr_plot <- renderPlot(

    europe_plot / africa_plot / sa_plot / asia_plot / australia_plot / mx_plot / caribb_plot +
      plot_layout(heights = 1)

  )


}

# Run the application
shinyApp(ui = ui, server = server)
