library(rsconnect)
library(shiny)
library(ggplot2)
library(dplyr)

ui <- fluidPage(
  titlePanel("NBA Player Shot Profile Explorer"),
  
  sidebarLayout(
    sidebarPanel(
      helpText("Explore how individual players adapted to the 3-point revolution."),
      
      selectInput("year", "Select Year:",
                  choices = c("2004", "2010", "2015", "2019", "2024"),
                  selected = "2024"),
      
      uiOutput("player_selector"),
      
      hr(),
      checkboxGroupInput("shot_result", "Shot Result:",
                         choices = c("Made" = "Made Shot", "Missed" = "Missed Shot"),
                         selected = c("Made Shot", "Missed Shot"))
    ),
    
    mainPanel(
      plotOutput("shot_chart", height = "600px"),
      br(),
      textOutput("stats_summary")
    )
  )
)

server <- function(input, output, session) {
  
  shot_data <- reactive({
    file_name <- paste0("NBA_", input$year, "_Shots.csv")
    read.csv(file_name) 
  })
  
  output$player_selector <- renderUI({
    df <- shot_data()
    
    featured_players <- c("Stephen Curry", "LeBron James", "Kevin Durant", 
                          "Kobe Bryant", "Nikola Jokic", "Luka Doncic", "Julius Randle",
                          "Steve Nash", "Carmelo Anthony", "Trae Young", "Buddy Hield",
                          "Anthony Edwards", "Kyrie Irving", "Tracy McGrady", "Jason Kidd")
    
    available <- featured_players[featured_players %in% df$PLAYER_NAME]
    
    selectInput("player", "Select Player:", choices = available)
  })
  
  filtered_data <- reactive({
    req(input$player)
    df <- shot_data() %>%
      filter(PLAYER_NAME == input$player,
             EVENT_TYPE %in% input$shot_result)
  })
  
  output$shot_chart <- renderPlot({
    df <- filtered_data() %>%
      filter(LOC_X >= -25, LOC_X <= 25, LOC_Y >= 0, LOC_Y <= 47)
    
    ggplot(df, aes(x = LOC_X, y = LOC_Y)) +
      geom_bin2d(binwidth = c(1.5, 1.5)) +
      scale_fill_gradient(low = "royalblue", high = "orange") +
      coord_cartesian(xlim = c(-25, 25), ylim = c(0, 47)) +
      theme_minimal() +
      labs(title = paste(input$player, "-", input$year, "Shot Density"),
                  subtitle = "Interactive spatial distribution of shot attempts",
                  x = "Court Width (ft)", y = "Distance from Baseline (ft)",
                  fill = "Density")
  })
  
  output$stats_summary <- renderText({
    df <- filtered_data()
    paste("Total shots displayed:", nrow(df))
  })
}

shinyApp(ui = ui, server = server)

