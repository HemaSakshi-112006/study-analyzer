library(shiny)
library(ggplot2)

# -----------------------------
# LOAD DATA (for graphs only)
# -----------------------------
data <- read.table("student-mat.csv", sep=";", header=TRUE)

# -----------------------------
# LOAD PRE-TRAINED MODEL
# -----------------------------
model <- readRDS("student_model.rds")

# -----------------------------
# UI
# -----------------------------
ui <- fluidPage(
  
  titlePanel("📊 Student Performance Analyzer"),
  
  sidebarLayout(
    
    sidebarPanel(
      h3("Enter Student Details"),
      
      numericInput("studytime", "Study Time (1-4)", 2),
      numericInput("failures", "Past Failures", 0),
      numericInput("absences", "Absences", 4),
      numericInput("G1", "First Exam (G1)", 10),
      numericInput("G2", "Second Exam (G2)", 12),
      
      actionButton("predict", "Predict Marks")
    ),
    
    mainPanel(
      
      tabsetPanel(
        
        tabPanel("🎯 Prediction",
                 h3("Result"),
                 textOutput("result"),
                 textOutput("grade")
        ),
        
        tabPanel("📊 Analysis",
                 plotOutput("plot1"),
                 plotOutput("plot2")
        ),
        
        tabPanel("📋 Report Card",
                 textOutput("report")
        )
      )
    )
  )
)

# -----------------------------
# SERVER
# -----------------------------
server <- function(input, output){
  
  # Prediction using loaded model
  pred <- eventReactive(input$predict, {
    
    newdata <- data.frame(
      studytime = input$studytime,
      failures = input$failures,
      absences = input$absences,
      G1 = input$G1,
      G2 = input$G2
    )
    
    predict(model, newdata)
  })
  
  # Result text
  output$result <- renderText({
    req(pred())
    paste("🎯 Predicted Final Marks (G3):", round(pred(), 2))
  })
  
  # Grade logic
  output$grade <- renderText({
    req(pred())
    
    if(pred() >= 15){
      "Grade: A (Excellent ⭐)"
    } else if(pred() >= 10){
      "Grade: B (Good 👍)"
    } else if(pred() >= 5){
      "Grade: C (Average ⚠️)"
    } else {
      "Grade: F (Needs Improvement ❌)"
    }
  })
  
  # -----------------------------
  # GRAPH 1
  # -----------------------------
  output$plot1 <- renderPlot({
    ggplot(data, aes(x=studytime, y=G3)) +
      geom_point(color="blue") +
      geom_smooth(method="lm", color="red") +
      labs(title="Study Time vs Marks")
  })
  
  # -----------------------------
  # GRAPH 2
  # -----------------------------
  output$plot2 <- renderPlot({
    ggplot(data, aes(x=absences, y=G3)) +
      geom_point(color="darkgreen") +
      geom_smooth(method="lm", color="red") +
      labs(title="Absences vs Marks")
  })
  
  # -----------------------------
  # REPORT CARD
  # -----------------------------
  output$report <- renderText({
    req(pred())
    
    paste0(
      "📌 STUDENT REPORT CARD\n",
      "----------------------\n",
      "Study Time: ", input$studytime, "\n",
      "Failures: ", input$failures, "\n",
      "Absences: ", input$absences, "\n",
      "G1: ", input$G1, "\n",
      "G2: ", input$G2, "\n",
      "Predicted G3: ", round(pred(),2), "\n",
      "Status: ", ifelse(pred() >= 10, "PASS", "FAIL")
    )
  })
}

# -----------------------------
# RUN APP
# -----------------------------
shinyApp(ui, server)