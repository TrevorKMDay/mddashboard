library(shiny)
library(tidyverse)

library(sf)
library(janitor)
library(readr)
library(ggrepel)
library(patchwork)
library(viridis)

source("read_ss.R")

us_states_shift <- readRDS("USA.rds") %>%
  left_join(state_owners, by = join_by("abbv" == "name", "region"))

canada <- readRDS("Canada.rds") %>%
  left_join(state_owners)

other_na <- readRDS("other_NA.rds") %>%
  left_join(state_owners)

IRR <- readRDS("IRR.rds") %>%
  left_join(state_owners)

# Define UI for application that draws a histogram
ui <- fluidPage(
    # Application title
    titlePanel("Manifest Destiny"),

    tabsetPanel(

      tabPanel("Maps",
        sidebarLayout(

          sidebarPanel(
            radioButtons("fill", "Fill",
                         choices = c("Regions", "Owner", "Points")),

            selectInput("view_as", "View as:",
                        choices = c("Dan", "Eli", "John", "Trevor", "Tim",
                                    "Rohin"))

          ),

          mainPanel(

            fluidRow(
              column(8, plotOutput("us_plot")),
              column(2, plotOutput("canada_col")),
              column(2, plotOutput("irr_plot")),
            ),

          )

        )

      ),

      tabPanel("Area",

         fluidRow(
           column(4,  plotOutput("area_plot"))
        )

      )

    )
)

my_theme <- theme_void() +
  theme(legend.position = "none")

color_mapping_regions <- c(
  "MAR" = "pink",
  "NER" = "darkred",
  "GLR" = "lightblue",
  "MPR" = "goldenrod",
  "FRR" = "purple",
  "SWR" = "darkgreen",
  "SER" = "burlywood2",
  "IRR" = "blue"
)

dark_colors_regions <- scales::col_darker(color_mapping_regions, amount = 45)

color_mapping_owners <- c(
  "Eli" = "lightgreen",
  "Trevor" = "orange",
  "John" = "purple",
  "Dan" = "goldenrod1",
  "Tim" = "grey20"
)

quickcode::mix.color(color_mapping_owners[c(1, 4, 5)])


# Define server logic required to draw a histogram
server <- function(input, output) {

  # Potential points ====

  # Who is the current player?
  pp <- reactive({ input$view_as })

  # What regions do they have?
  pp_reg <- reactive({
    players_table$regions[[which(players_table$p == pp())]]
  })

  us_states <- reactive({

    us_states_shift %>%
      mutate(

        state_points = case_when(
          # If nobody owns it, or if the current player doesn't own it, 10 pts
          is.na(current_owner) ~ 10,
          !str_detect(current_owner, pp()) ~ 10,
          .default = 0
        ),

        # region_points = if_else(region %in% pp_reg(), 0, 5),
        region_points = case_when(
          # If nobody owns that state, it's worth 5; but if the current player
          # has that region it's worth 0, but if 1
          region %in% pp_reg() ~ 0,
          .default = 5
        ),

        potential_points = state_points + region_points

      )

  })

  # Set up plots ====

  fill_string <- reactive({
    case_match(
      input$fill,
      "Regions" ~ "region",
      "Owner" ~ "current_owner",
      "Points" ~ "potential_points"
    )
  })

  color_mapping <- reactive({

    if (input$fill == "Regions")
      color_mapping_regions
    else if (input$fill == "Owner")
      color_mapping_owners

  })

  us_plot <- reactive({

    usp <- ggplot() +
      geom_sf(data = us_states(),
              aes_string(fill = fill_string(), color = fill_string(),
                         geometry = "geometry")) +
      my_theme

    if (fill_string() %in% c("region", "current_owner")) {
      usp <- usp +
        scale_fill_manual(values = color_mapping()) +
        scale_color_manual(values = dark_colors_regions)
    } else if (fill_string() == "potential_points"){
      usp <- usp +
        scale_fill_viridis(limits = c(0, NA))
    }

    usp

  })

  output$us_plot <- renderPlot(us_plot())

  bc_plot <- reactive({

    ggplot() +
      geom_sf(data = filter(canada, name == "BC"),
              aes_string(fill = fill_string(), color = fill_string(),
                         geometry = "geometry")) +
      my_theme +
      scale_fill_manual(values = color_mapping()) +
      scale_color_manual(values = dark_colors_regions)

  })

  mc_plot <- reactive({
    ggplot() +
      geom_sf(data = filter(canada, name == "Mid. Can."),
              aes_string(fill = fill_string(), color = fill_string(),
                         geometry = "geometry")
              ) +
      my_theme +
      scale_fill_manual(values = color_mapping())+
      scale_color_manual(values = dark_colors_regions)
  })

  pc_plot <- reactive({
    ggplot() +
      geom_sf(data = filter(canada, name == "Plains Can."),
              aes_string(fill = fill_string(), color = fill_string(),
                         geometry = "geometry")
              ) +
      my_theme +
      scale_fill_manual(values = color_mapping())+
      scale_color_manual(values = dark_colors_regions)
  })

  qc_plot <- reactive({
    ggplot() +
      geom_sf(data = filter(canada, name == "Quebec"),
              aes_string(fill = fill_string(), color = fill_string(),
                         geometry = "geometry")
              )+
    my_theme +
    scale_fill_manual(values = color_mapping())+
    scale_color_manual(values = dark_colors_regions)
  })

  ac_plot <- reactive({
    ggplot() +
      geom_sf(data = filter(canada, name == "Atl. Can."),
              aes_string(fill = fill_string(), color = fill_string(),
                         geometry = "geometry")
              ) +
    my_theme +
    scale_fill_manual(values = color_mapping())+
    scale_color_manual(values = dark_colors_regions)
  })

  tc_plot <- reactive({
    ggplot() +
      geom_sf(data = filter(canada, name == "Can. Terr."),
              aes_string(fill = fill_string(), color = fill_string(),
                         geometry = "geometry")
              ) +
    my_theme +
    scale_fill_manual(values = color_mapping())+
    scale_color_manual(values = dark_colors_regions)
  })



  mx_plot <- reactive({
    ggplot() +
    geom_sf(data = filter(other_na, name == "MxCA"),
            aes_string(fill = fill_string(), color = fill_string(),
                       geometry = "geometry")
    ) +
    my_theme +
    scale_fill_manual(values = color_mapping())+
    scale_color_manual(values = dark_colors_regions)
  })

  caribb_plot <- reactive({
    ggplot() +
    geom_sf(data = filter(other_na, name == "Caribb"),
            aes_string(fill = fill_string(), color = fill_string(),
                       geometry = "geometry")
    ) +
    my_theme +
    scale_fill_manual(values = color_mapping()) +
    scale_color_manual(values = dark_colors_regions)
  })

  europe_plot <- reactive({
    ggplot() +
    geom_sf(data = filter(IRR, name == "Europe"),
            aes_string(fill = fill_string(), color = fill_string(),
                       geometry = "geometry")
    ) +
    my_theme +
    scale_fill_manual(values = color_mapping()) +
    scale_color_manual(values = dark_colors_regions)
  })

  africa_plot <- reactive({
    ggplot() +
    geom_sf(data = filter(IRR, name == "Africa"),
            aes_string(fill = fill_string(), color = fill_string(),
                       geometry = "geometry")
    ) +
    my_theme +
    scale_fill_manual(values = color_mapping()) +
    scale_color_manual(values = dark_colors_regions)
  })

  sa_plot <- reactive({
    ggplot() +
    geom_sf(data = filter(IRR, name == "South America"),
            aes_string(fill = fill_string(), color = fill_string(),
                       geometry = "geometry")
    ) +
    my_theme +
    scale_fill_manual(values = color_mapping()) +
    scale_color_manual(values = dark_colors_regions)
  })

  asia_plot <- reactive({
    ggplot() +
    geom_sf(data = filter(IRR, name == "Asia"),
            aes_string(fill = fill_string(), color = fill_string(),
                       geometry = "geometry")) +
    my_theme +
    scale_fill_manual(values = color_mapping()) +
    scale_color_manual(values = dark_colors_regions)
  })

  australia_plot <- reactive({
    ggplot() +
    geom_sf(data = filter(IRR, name == "Oceania"),
            aes_string(fill = fill_string(), color = fill_string(),
                       geometry = "geometry")
    ) +
    my_theme +
    scale_fill_manual(values = color_mapping()) +
    scale_color_manual(values = dark_colors_regions)
  })

  # Put plots together

  output$canada_col <- renderPlot(

    tc_plot() / bc_plot() / pc_plot() / mc_plot() / qc_plot() / ac_plot() +
      plot_layout(ncol = 1, widths = 1)

  )

  # output$tc_mx_cb_plot <- renderPlot(
  #
  #   mx_plot / caribb_plot
  #
  # )

  output$irr_plot <- renderPlot(

    europe_plot() / africa_plot() / sa_plot() / asia_plot() /
        australia_plot() / mx_plot() / caribb_plot() +
      plot_layout(heights = 1)

  )

  # Area bonus

  output$area_plot <- renderPlot(

    ggplot(area_bonus, aes(x = rank, y = bonus)) +
      geom_point() +
      geom_line() +
      scale_x_continuous(breaks = 1:6) +
      scale_y_continuous(sec.axis = sec_axis(~ . / (10 * states_in_play),
                                             name = "% of state points")) +
      theme_bw() +
      labs(x = "Area rank", y = "Bonus points")

  )


}

# Run the application
shinyApp(ui = ui, server = server)
