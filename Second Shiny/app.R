library(shiny)
library(ggplot2)
library(dplyr)

ui <- fluidPage(
  titlePanel("The Math of the Revolution: Shot Efficiency Simulator"),
  
  sidebarLayout(
    sidebarPanel(
      helpText("Adjust the sliders to see how shot selection affects scoring efficiency."),
      
      h4("Your Three-Point Settings"),
      sliderInput("three_pct", "Three-Point Percentage (%):",
                  min = 20, max = 50, value = 36, step = 1),
      sliderInput("three_rate", "Three-Point Attempt Rate (%):",
                  min = 0, max = 80, value = 40, step = 1),
      
      hr(),
      h4("Your Mid-Range Settings"),
      sliderInput("mid_pct", "Mid-Range Field Goal Percentage (%):",
                  min = 20, max = 60, value = 42, step = 1),
      sliderInput("mid_rate", "Mid-Range Attempt Rate (%):",
                  min = 0, max = 80, value = 30, step = 1),
      
      hr(),
      h4("Your Rim Settings"),
      sliderInput("rim_pct", "At-Rim Field Goal Percentage (%):",
                  min = 40, max = 80, value = 60, step = 1),
      
      hr(),
      helpText("Rim attempt rate is calculated automatically as whatever is left over.")
    ),
    
    mainPanel(
      plotOutput("efficiency_chart", height = "400px"),
      br(),
      tableOutput("pps_table"),
      br(),
      textOutput("verdict")
    )
  )
)

server <- function(input, output, session) {
  
  strategy_data <- reactive({
    
    rim_rate <- max(0, 100 - input$three_rate - input$mid_rate)
    
    pps_three  <- (input$three_pct / 100) * 3
    pps_mid    <- (input$mid_pct / 100) * 2
    pps_rim    <- (input$rim_pct / 100) * 2
    
    modern_three_rate <- input$three_rate / 100
    modern_mid_rate   <- input$mid_rate / 100
    modern_rim_rate   <- rim_rate / 100
    
    oldschool_pps <- (0.15 * pps_three) + (0.45 * pps_mid) + (0.40 * pps_rim)
    
    modern_pps <- (modern_three_rate * pps_three) +
      (modern_mid_rate   * pps_mid)   +
      (modern_rim_rate   * pps_rim)
    
    data.frame(
      Strategy = c("Old School\n(Pre-2010)", "Your Strategy"),
      PPS = round(c(oldschool_pps, modern_pps), 3),
      Zone = c("Mixed", "Mixed"),
      stringsAsFactors = FALSE
    )
  })
  
  zone_data <- reactive({
    rim_rate <- max(0, 100 - input$three_rate - input$mid_rate)
    
    data.frame(
      Zone = rep(c("At Rim", "Mid-Range", "Three-Point"), 2),
      Strategy = c(rep("Old School", 3), rep("Your Strategy", 3)),
      PPS = c(
        (input$rim_pct / 100) * 2,
        (input$mid_pct / 100) * 2,
        (input$three_pct / 100) * 3,
        (input$rim_pct / 100) * 2,
        (input$mid_pct / 100) * 2,
        (input$three_pct / 100) * 3
      ),
      Attempt_Rate = c(
        40, 45, 15, 
        rim_rate, input$mid_rate, input$three_rate  
      )
    )
  })
  
  output$efficiency_chart <- renderPlot({
    df <- strategy_data()
    
    ggplot(df, aes(x = Strategy, y = PPS, fill = Strategy)) +
      geom_bar(stat = "identity", width = 0.5) +
      geom_text(aes(label = round(PPS, 3)), vjust = -0.5, size = 6, fontface = "bold") +
      scale_fill_manual(values = c("Old School\n(Pre-2010)" = "steelblue",
                                   "Your Strategy" = "orange")) +
      geom_hline(yintercept = 1.0, linetype = "dashed", color = "red", linewidth = 1) +
      annotate("text", x = 2.4, y = 1.02, label = "1.0 PPS Benchmark",
               color = "red", size = 4) +
      ylim(0, 1.6) +
      theme_minimal(base_size = 14) +
      labs(title = "Expected Points Per Shot: Old School vs. Your Strategy",
           subtitle = "Higher PPS = more efficient offense",
           x = "", y = "Expected Points Per Shot (PPS)") +
      theme(legend.position = "none")
  })
  
  output$pps_table <- renderTable({
    rim_rate <- max(0, 100 - input$three_rate - input$mid_rate)
    
    data.frame(
      Zone = c("At Rim", "Mid-Range", "Three-Point", "Overall PPS"),
      `FG%` = c(
        paste0(input$rim_pct, "%"),
        paste0(input$mid_pct, "%"),
        paste0(input$three_pct, "%"),
        ""
      ),
      `Point Value` = c("2", "2", "3", ""),
      `PPS` = c(
        round((input$rim_pct / 100) * 2, 3),
        round((input$mid_pct / 100) * 2, 3),
        round((input$three_pct / 100) * 3, 3),
        round(strategy_data()$PPS[2], 3)
      ),
      `Your Attempt Rate` = c(
        paste0(rim_rate, "%"),
        paste0(input$mid_rate, "%"),
        paste0(input$three_rate, "%"),
        "100%"
      ),
      check.names = FALSE
    )
  })
  
  output$verdict <- renderText({
    df <- strategy_data()
    old_pps <- df$PPS[1]
    new_pps  <- df$PPS[2]
    diff <- round(new_pps - old_pps, 3)
    
    if (new_pps > old_pps) {
      paste0("Your strategy generates ", diff, " more points per shot than Old School basketball. ",
             "Over 80 shots per game, that's ", round(diff * 80, 1), " extra points per game!")
    } else if (new_pps < old_pps) {
      paste0("Your strategy generates ", abs(diff), " fewer points per shot than Old School basketball. ",
             "Try increasing your three-point rate or percentage!")
    } else {
      "Your strategy matches Old School efficiency exactly."
    }
  })
}

shinyApp(ui = ui, server = server)
