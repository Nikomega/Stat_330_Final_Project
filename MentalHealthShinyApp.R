library(shiny)
library(bslib)
library(ggplot2)

# Load dataset
mental_data <- read.csv("docs/Social_media_impact_on_life.csv")

ui <- page_sidebar(
  
  title = "Mental Health Index Predictor",
  
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly"
  ),
  
  sidebar = sidebar(
    
    h4("Predictor Inputs"),
    
    sliderInput(
      "daily_usage",
      "Daily Social Media Usage (Hours)",
      min = 0,
      max = 12,
      value = 5,
      step = 0.1
    ),
    
    sliderInput(
      "sleep_duration",
      "Sleep Duration (Hours)",
      min = 3,
      max = 12,
      value = 7,
      step = 0.1
    ),
    
    sliderInput(
      "stress",
      "Perceived Stress Score",
      min = 0,
      max = 40,
      value = 15
    )
  ),
  
  value_box(
    title = "Predicted Mental Health Index",
    value = textOutput("prediction", inline = TRUE)
  ),
  
  value_box(
    title = "Percentile Ranking",
    value = textOutput("percentile", inline = TRUE)
  ),
  
  card(
    card_header("Mental Health Meter"),
    uiOutput("score_bar")
  ),
  
  card(
    card_header("Prediction vs Dataset"),
    plotOutput(
      "score_histogram",
      height = "400px"
    )
  ),
  
  card(
    card_header("Factor Contributions"),
    plotOutput(
      "impact_plot",
      height = "300px"
    )
  ),
  
  card(
    card_header("Interpretation"),
    textOutput("interpretation")
  )
)
server <- function(input, output, session) {
  
  prediction <- reactive({
    
    77.262571 -
      2.333325 * input$daily_usage +
      3.075276 * input$sleep_duration -
      0.417568 * input$stress
    
  })
  
  output$prediction <- renderText({
    round(prediction(), 1)
  })
  
  output$percentile <- renderText({
    
    pct <- mean(
      mental_data$Mental_Health_Index < prediction(),
      na.rm = TRUE
    ) * 100
    
    paste0(
      round(pct, 1),
      "% of students scored lower"
    )
    
  })
  
  output$score_bar <- renderUI({
    
    score <- prediction()
    
    div(
      style = "width:100%;background:#e9ecef;height:40px;border-radius:10px;",
      
      div(
        style = paste0(
          "width:",
          min(score,100),
          "%;",
          "height:40px;",
          "background:#198754;",
          "color:white;",
          "text-align:center;",
          "line-height:40px;",
          "border-radius:10px;"
        ),
        
        paste0(round(score,1), " / 100")
      )
    )
  })
  
  output$score_histogram <- renderPlot({
    
    ggplot(
      mental_data,
      aes(x = Mental_Health_Index)
    ) +
      geom_histogram(
        bins = 30,
        fill = "#2F5F8F",
        color = "white"
      ) +
      geom_vline(
        xintercept = prediction(),
        color = "red",
        linewidth = 1.5
      ) +
      labs(
        title = "Predicted Score Compared to Dataset",
        x = "Mental Health Index",
        y = "Count"
      ) +
      theme_minimal()
    
  })
  
  output$impact_plot <- renderPlot({
    
    impacts <- data.frame(
      Factor = c(
        "Daily Usage",
        "Sleep Duration",
        "Stress"
      ),
      Effect = c(
        -2.333325 * input$daily_usage,
         3.075276 * input$sleep_duration,
        -0.417568 * input$stress
      )
    )
    
    ggplot(
      impacts,
      aes(
        reorder(Factor, Effect),
        Effect,
        fill = Effect > 0
      )
    ) +
      geom_col() +
      coord_flip() +
      guides(fill = "none") +
      theme_minimal() +
      labs(
        x = "",
        y = "Contribution",
        title = "Effect of Each Variable"
      )
    
  })
  
  output$interpretation <- renderText({
    
    score <- prediction()
    
    if(score >= 85){
      "Excellent predicted mental health."
    } else if(score >= 70){
      "Above-average predicted mental health."
    } else if(score >= 60){
      "Average predicted mental health."
    } else {
      "Below-average predicted mental health."
    }
    
  })
  
}

shinyApp(ui, server)