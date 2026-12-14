compute_holt_series <- function(demand, alpha, beta, init_level, init_slope) {
  n_obs <- length(demand)
  forecasts <- numeric(n_obs)
  L <- init_level
  T_val <- init_slope
  
  for (i in seq_len(n_obs)) {
    forecasts[i] <- L + T_val
    L_new <- alpha * demand[i] + (1 - alpha) * (L + T_val)
    T_new <- beta * (L_new - L) + (1 - beta) * T_val
    L <- L_new
    T_val <- T_new
  }
  
  next_forecast <- L + T_val
  list(forecasts = forecasts, next_forecast = next_forecast)
}

holt_method_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      fileInput(ns("file1"), "Upload data file (.xlsx, .xls, or .csv)",
                accept = c(".xlsx", ".xls", ".csv")),
      uiOutput(ns("col_select_ui")),
      radioButtons(ns("param_choice"), "How should alpha and beta be chosen?",
                   choices = c("I will enter alpha and beta manually" = "manual",
                               "Find the best alpha and beta" = "auto")),
      conditionalPanel(
        condition = "input.param_choice == 'manual'",
        ns = ns,
        numericInput(ns("alpha_val"), "Level smoothing (alpha)", value = 0.2, min = 0.01, max = 0.99, step = 0.01),
        numericInput(ns("beta_val"), "Trend smoothing (beta)", value = 0.1, min = 0.01, max = 0.99, step = 0.01)
      ),
      radioButtons(ns("init_choice"), "Initial level (L0) and slope (T0) method:",
                   choices = c("Fit linear regression" = "regression",
                               "Enter initial level and slope manually" = "manual")),
      conditionalPanel(
        condition = "input.init_choice == 'manual'",
        ns = ns,
        numericInput(ns("init_level"), "Initial level (L0)", value = 100, step = 1),
        numericInput(ns("init_slope"), "Initial slope (T0)", value = 5, step = 0.5)
      ),
      actionButton(ns("calculate"), "Run Holt's Method", class = "btn-primary", style = "margin-top: 15px;")
    ),
    mainPanel(
      uiOutput(ns("plot_title_ui")),
      plotOutput(ns("holtPlot"), height = "350px"),
      br(),
      h4("Error measures"),
      DTOutput(ns("errorTable")),
      br(),
      h4("Forecasts by period"),
      DTOutput(ns("forecastTable"))
    )
  )
}

holt_method_server <- function(id) {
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
    
    holt_results <- eventReactive(input$calculate, {
      req(raw_data(), input$demand_col)
      demand <- as.numeric(raw_data()[[input$demand_col]])
      demand <- demand[!is.na(demand)]
      n_obs <- length(demand)
      req(n_obs >= 3)
      
      if (input$init_choice == "regression") {
        reg_init <- fit_initial_regression(demand)
        init_l <- reg_init$level
        init_t <- reg_init$slope
      } else {
        req(!is.na(input$init_level), !is.na(input$init_slope))
        init_l <- as.numeric(input$init_level)
        init_t <- as.numeric(input$init_slope)
      }
      
      if (input$param_choice == "manual") {
        validate(
          need(!is.na(input$alpha_val) && input$alpha_val > 0 && input$alpha_val < 1,
               "Alpha must be between 0.01 and 0.99."),
          need(!is.na(input$beta_val) && input$beta_val > 0 && input$beta_val < 1,
               "Beta must be between 0.01 and 0.99.")
        )
        chosen_alpha <- input$alpha_val
        chosen_beta <- input$beta_val
      } else {
        grid_vals <- seq(0.05, 0.95, by = 0.1)
        best_mse <- Inf
        best_par <- c(0.2, 0.1)
        for (a in grid_vals) {
          for (b in grid_vals) {
            res_tmp <- compute_holt_series(demand, a, b, init_l, init_t)
            mse_tmp <- mean((demand - res_tmp$forecasts)^2)
            if (mse_tmp < best_mse) {
              best_mse <- mse_tmp
              best_par <- c(a, b)
            }
          }
        }
        opt <- optim(
          par = best_par,
          fn = function(p) {
            res_tmp <- compute_holt_series(demand, p[1], p[2], init_l, init_t)
            mean((demand - res_tmp$forecasts)^2)
          },
          method = "L-BFGS-B",
          lower = c(0.01, 0.01),
          upper = c(0.99, 0.99)
        )
        chosen_alpha <- round(opt$par[1], 4)
        chosen_beta <- round(opt$par[2], 4)
      }
      
      holt_out <- compute_holt_series(demand, chosen_alpha, chosen_beta, init_l, init_t)
      errors <- holt_out$forecasts - demand
      metrics <- calc_error_metrics(demand, holt_out$forecasts)
      
      df_res <- data.frame(
        Period = seq_len(n_obs),
        Demand = demand,
        Forecast = round(holt_out$forecasts, 2),
        Error = round(errors, 2)
      )
      
      list(
        alpha = chosen_alpha,
        beta = chosen_beta,
        init_level = round(init_l, 2),
        init_slope = round(init_t, 2),
        next_forecast = round(holt_out$next_forecast, 2),
        df = df_res,
        mad = metrics$mad,
        mse = metrics$mse,
        mape = metrics$mape,
        eval_range = paste0("1-", n_obs)
      )
    })
    
    output$plot_title_ui <- renderUI({
      res <- holt_results()
      req(res)
      tagList(
        h4(paste0("Holt's Method (alpha = ", res$alpha, ", beta = ", res$beta, ") — next-period forecast: ", res$next_forecast)),
        p(paste0("Initial level (L0): ", res$init_level, " | Initial slope (T0): ", res$init_slope))
      )
    })
    
    output$holtPlot <- renderPlot({
      res <- holt_results()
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
        labs(title = paste0("Actual demand and Holt's Method forecast"),
             y = "Demand", x = "Period") +
        theme_bw() +
        theme(
          legend.position = c(0.15, 0.85),
          legend.background = element_rect(fill = "transparent", color = NA),
          plot.title = element_text(face = "bold", size = 12, hjust = 0.5)
        )
    })
    
    output$errorTable <- renderDT({
      res <- holt_results()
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
      res <- holt_results()
      req(res)
      table_df <- res$df[, c("Period", "Demand", "Forecast", "Error")]
      colnames(table_df) <- c("Period", "Demand (D)", "Forecast (F)", "Error (e = F - D)")
      datatable(table_df, options = list(pageLength = 5, dom = "tp"), rownames = FALSE)
    })
  })
}