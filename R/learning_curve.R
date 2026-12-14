learning_curve_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      sliderInput(ns("L"), "Learning Rate", min = 0.60, max = 0.99, value = 0.80, step = 0.01),
      numericInput(ns("t1"), "First Unit Time", value = 100, min = 1),
      numericInput(ns("units"), "Number of Units", value = 50, min = 5, max = 500)
    ),
    mainPanel(
      plotOutput(ns("curvePlot"), height = "350px")
    )
  )
}

learning_curve_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    output$curvePlot <- renderPlot({
      req(input$L, input$t1, input$units)
      b <- -log(input$L) / log(2)
      u <- seq_len(input$units)
      y <- input$t1 * u^(-b)
      df <- data.frame(Unit = u, Time = y)
      ggplot(df, aes(x = Unit, y = Time)) +
        geom_line(color = "#2980b9", linewidth = 1) +
        labs(
          title = paste0("Learning Curve (", round(input$L * 100), "% Learning Rate)"),
          x = "Unit",
          y = "Time per Unit"
        ) +
        theme_bw() +
        theme(plot.title = element_text(face = "bold", size = 12, hjust = 0.5))
    })
  })
}