compute_ses_series <- function(demand, alpha, init_level) {
  n_obs <- length(demand)
  forecasts <- numeric(n_obs)
  forecasts[1] <- init_level
  if (n_obs >= 2) {
    for (i in 2:n_obs) {
      forecasts[i] <- alpha * demand[i - 1] + (1 - alpha) * forecasts[i - 1]
    }
  }
  next_forecast <- alpha * demand[n_obs] + (1 - alpha) * forecasts[n_obs]
  list(forecasts = forecasts, next_forecast = next_forecast)
}

simple_exponential_smoothing_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      fileInput(ns("file1"), "Upload data file (.xlsx, .xls, or .csv)",
                accept = c(".xlsx", ".xls", ".csv")),
      uiOutput(ns("col_select_ui")),
      radioButtons(ns("alpha_choice"), "How should alpha be chosen?",
                   choices = c("I will choose alpha" = "manual",
                               "Find the best alpha" = "auto")),
      conditionalPanel(
        condition = "input.alpha_choice == 'manual'",
        ns = ns,
        numericInput(ns("alpha_val"), "Smoothing constant (alpha)", value = 0.2, min = 0.01, max = 1, step = 0.01)
      ),
      radioButtons(ns("init_choice"), "Initial level (F1) method:",
                   choices = c("Fit linear regression (intercept)" = "regression",
                               "Enter initial level manually" = "manual")),
      conditionalPanel(
        condition = "input.init_choice == 'manual'",
        ns = ns,
        numericInput(ns("init_level"), "Initial level (F1)", value = 100, step = 1)
      ),
      actionButton(ns("calculate"), "Run Simple Exponential Smoothing", class = "btn-primary", style = "margin-top: 15px;")
    ),
    mainPanel(
      uiOutput(ns("plot_title_ui")),
      plotOutput(ns("sesPlot"), height = "350px"),
      br(),
      h4("Error measures"),
      DTOutput(ns("errorTable")),
      br(),
      h4("Forecasts by period"),
      DTOutput(ns("forecastTable"))
    )
  )
}

simple_exponential_smoothing_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    raw_data <- reactive({
      read_demand_file(input$file1)
    })
    
    output$col_select_ui <- renderUI({
      df <- raw_data()
      req(df)
      numeric_cols <- names(df)[sapply(df, is.numeric)]
      selectInput(ns("demand_col"), "Demand column", choices = numeric_cols)
    })
    
    ses_results <- eventReactive(input$calculate, {
      req(raw_data(), input$demand_col)
      demand <- as.numeric(raw_data()[[input$demand_col]])
      demand <- demand[!is.na(demand)]
      n_obs <- length(demand)
      req(n_obs >= 2)
      
      init_val <- if (input$init_choice == "regression") {
        fit_initial_regression(demand)$level
      } else {
        req(input$init_level)
        as.numeric(input$init_level)
      }
      
      if (input$alpha_choice == "manual") {
        validate(need(!is.na(input$alpha_val) && input$alpha_val > 0 && input$alpha_val <= 1,
                      "Alpha must be between 0.01 and 1."))
        chosen_alpha <- input$alpha_val
      } else {
        opt <- optimize(function(a) {
          res <- compute_ses_series(demand, a, init_val)
          mean((demand - res$forecasts)^2)
        }, interval = c(0.01, 0.99))
        chosen_alpha <- round(opt$minimum, 4)
      }
      
      ses_out <- compute_ses_series(demand, chosen_alpha, init_val)
      errors <- ses_out$forecasts - demand
      metrics <- calc_error_metrics(demand, ses_out$forecasts)
      
      df_res <- data.frame(
        Period = seq_len(n_obs),
        Demand = demand,
        Forecast = round(ses_out$forecasts, 2),
        Error = round(errors, 2)
      )
      
      list(
        alpha = chosen_alpha,
        init_level = round(init_val, 2),
        next_forecast = round(ses_out$next_forecast, 2),
        df = df_res,
        mad = metrics$mad,
        mse = metrics$mse,
        mape = metrics$mape,
        eval_range = paste0("1-", n_obs)
      )
    })
    
    output$plot_title_ui <- renderUI({
      res <- ses_results()
      req(res)
      tagList(
        h4(paste0("SES (alpha = ", res$alpha, ") — next-period forecast: ", res$next_forecast)),
        p(paste0("Initial level (F1): ", res$init_level))
      )
    })
    
    output$sesPlot <- renderPlot({
      res <- ses_results()
      req(res)
      df <- res$df
      next_df <- data.frame(Period = nrow(df) + 1, Forecast = res$next_forecast)
      
      ggplot() +
        geom_line(data = df, aes(x = Period, y = Demand, color = "Actual demand"), linetype = "solid", linewidth = 0.8) +
        geom_point(data = df, aes(x = Period, y = Demand, color = "Actual demand"), shape = 16, size = 2) +
        geom_line(data = df, aes(x = Period, y = Forecast, color = "Forecast"), linetype = "dashed", linewidth = 0.8) +
        geom_point(data = df, aes(x = Period, y = Forecast, color = "Forecast"), shape = 17, size = 2) +
        geom_point(data = next_df, aes(x = Period, y = Forecast, color = "Next-period forecast"), shape = 17, size = 4) +
        scale_color_manual(
          name = NULL,
          values = c("Actual demand" = "#555555",
                     "Forecast" = "#2980b9",
                     "Next-period forecast" = "#d35400"),
          breaks = c("Actual demand", "Forecast", "Next-period forecast")
        ) +
        labs(title = paste0("Actual demand and SES (alpha = ", res$alpha, ") forecast"),
             y = "Demand", x = "Period") +
        theme_bw() +
        theme(
          legend.position = c(0.15, 0.85),
          legend.background = element_rect(fill = "transparent", color = NA),
          plot.title = element_text(face = "bold", size = 12, hjust = 0.5)
        )
    })
    
    output$errorTable <- renderDT({
      res <- ses_results()
      req(res)
      err_df <- data.frame(
        Measure = c("MAD", "MSE", "MAPE (%)"),
        Value = c(res$mad, res$mse, res$mape),
        `Periods evaluated` = c(res$eval_range, res$eval_range, res$eval_range),
        check.names = FALSE
      )
      datatable(err_df, options = list(dom = "t", pageLength = 3), rownames = FALSE)
    })
    
    output$forecastTable <- renderDT({
      res <- ses_results()
      req(res)
      table_df <- res$df[, c("Period", "Demand", "Forecast", "Error")]
      colnames(table_df) <- c("Period", "Demand (D)", "Forecast (F)", "Error (e = F - D)")
      datatable(table_df, options = list(pageLength = 5, dom = "tp"), rownames = FALSE)
    })
  })
}