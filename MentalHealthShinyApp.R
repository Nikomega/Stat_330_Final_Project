library(shiny)
library(bslib)
library(ggplot2)

# Load your dataset
mental_data <- read.csv("docs/site_libs
docs/.nojekyll
docs/ai-use.html
docs/index.html
docs/search.json
docs/Social_media_impact_on_life.csv")

# Create predicted values for everyone in the dataset
mental_data$predicted_score <-
  -0.00159 * mental_data$Age -
  2.32850 * mental_data$Daily_Usage_Hours -
  0.08964 * mental_data$Weekend_Extra_Hours +
  3.13349 * mental_data$Sleep_Duration_Hours -
  0.15275 * mental_data$Sleep_Quality_Score -
  0.05019 * as.numeric(mental_data$Late_Night_Usage) -
  0.41275 * mental_data$Perceived_Stress_Score +
  0.34146 * mental_data$GPA

ui <- page_sidebar(

  title = "Mental Health Predictor",
  theme = bs_theme(version = 5, bootswatch = "flatly"),

  sidebar = sidebar(

    numericInput(
      "age",
      "Age",
      value = 20,
      min = 0
    ),

    numericInput(
      "daily_usage",
      "Daily Usage Hours",
      value = 3,
      min = 0
    ),

    numericInput(
      "weekend_extra",
      "Weekend Extra Hours",
      value = 2,
      min = 0
    ),

    numericInput(
      "sleep_duration",
      "Sleep Duration (Hours)",
      value = 7,
      min = 0
    ),

    sliderInput(
      "sleep_quality",
      "Sleep Quality Score",
      min = 1,
      max = 10,
      value = 7
    ),

    checkboxInput(
      "late_night",
      "Late Night Usage",
      FALSE
    ),

    sliderInput(
      "stress",
      "Perceived Stress Score",
      min = 1,
      max = 10,
      value = 5
    ),

    numericInput(
      "gpa",
      "Academic Performance (GPA)",
      value = 3.0,
      min = 0,
      max = 4
    )
  ),

  value_box(
    title = "Predicted Mental Health Score",
    value = textOutput("prediction", inline = TRUE)
  ),

  card(
    card_header("Mental Health Score Meter"),
    uiOutput("score_bar")
  ),

  card(
    card_header("Your Prediction Compared to Other Students"),
    plotOutput("score_histogram", height = "400px")
  ),

  card(
    card_header("Interpretation"),
    textOutput("interpretation")
  )
)

server <- function(input, output, session) {

  prediction <- reactive({

    late_night_val <- ifelse(input$late_night, 1, 0)

    -0.00159 * input$age -
      2.32850 * input$daily_usage -
      0.08964 * input$weekend_extra +
      3.13349 * input$sleep_duration -
      0.15275 * input$sleep_quality -
      0.05019 * late_night_val -
      0.41275 * input$stress +
      0.34146 * input$gpa
  })

  output$prediction <- renderText({
    round(prediction(), 2)
  })

  output$score_bar <- renderUI({

    score <- prediction()

    min_score <- min(mental_data$predicted_score, na.rm = TRUE)
    max_score <- max(mental_data$predicted_score, na.rm = TRUE)

    percent <-
      ((score - min_score) /
         (max_score - min_score)) * 100

    percent <- max(0, min(100, percent))

    color <- if(score < quantile(mental_data$predicted_score, .25)) {
      "#dc3545"
    } else if(score < quantile(mental_data$predicted_score, .50)) {
      "#ffc107"
    } else if(score < quantile(mental_data$predicted_score, .75)) {
      "#0d6efd"
    } else {
      "#198754"
    }

    div(
      style = "width:100%; background:#e9ecef; height:35px; border-radius:10px;",

      div(
        style = paste0(
          "width:", percent, "%;",
          "height:35px;",
          "background-color:", color, ";",
          "color:white;",
          "font-weight:bold;",
          "text-align:center;",
          "line-height:35px;",
          "border-radius:10px;"
        ),

        paste("Score =", round(score,2))
      )
    )
  })

  output$score_histogram <- renderPlot({

    ggplot(
      mental_data,
      aes(x = predicted_score)
    ) +
      geom_histogram(
        bins = 25,
        fill = "#2f5f8f",
        color = "white"
      ) +
      geom_vline(
        xintercept = prediction(),
        color = "red",
        linewidth = 1.5
      ) +
      labs(
        title = "Your Score Compared to All Students",
        x = "Predicted Mental Health Score",
        y = "Number of Students"
      ) +
      theme_minimal(base_size = 14)
  })

  output$interpretation <- renderText({

    score <- prediction()

    percentile <- mean(
      mental_data$predicted_score < score
    ) * 100

    paste0(
      "This predicted score is higher than approximately ",
      round(percentile,1),
      "% of students in the dataset."
    )
  })
}

shinyApp(ui, server)