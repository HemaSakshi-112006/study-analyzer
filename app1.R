library(shiny)

model <- readRDS("model.rds")

ui <- fluidPage(
  titlePanel("Study Analyzer"),

  sidebarLayout(
    sidebarPanel(
      numericInput("studytime", "Study Time", 5),
      numericInput("sleep", "Sleep Hours", 6),
      numericInput("attendance", "Attendance", 80),
      actionButton("predict", "Predict")
    ),

    mainPanel(
      textOutput("result")
    )
  )
)

server <- function(input, output){

  observeEvent(input$predict, {

    newdata <- data.frame(
      studytime = input$studytime,
      sleep = input$sleep,
      attendance = input$attendance
    )

    pred <- predict(model, newdata)

    output$result <- renderText({
      paste("Predicted Marks:", round(pred,2))
    })
  })
}

shinyApp(ui, server)