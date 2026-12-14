compute_ma_decomposition <- function(demand, L, model_type = "multiplicative") {
  n_obs <- length(demand)
  cma <- rep(NA_real_, n_obs)
  
  if (L %% 2 == 1) {
    half <- (L - 1) / 2
    for (t in (half + 1):(n_obs - half)) {
      cma[t] <- mean(demand[(t - half):(t + half)])
    }
  } else {
    half <- L / 2
    for (t in (half + 1):(n_obs - half)) {
      k <- t - half
      cma[t] <- 0.5 * (mean(demand[k:(k + L - 1)]) + mean(demand[(k + 1):(k + L)]))
    }
  }
  
  seasons <- ((seq_len(n_obs) - 1) %% L) + 1
  valid <- !is.na(cma)
  
  if (model_type == "multiplicative") {
    ratios <- demand[valid] / cma[valid]
    raw_factors <- sapply(seq_len(L), function(s) {
      vals <- ratios[seasons[valid] == s]
      if (length(vals) > 0) mean(vals) else 1
    })
    factors <- raw_factors * (L / sum(raw_factors))
    deseasonalized <- demand / factors[seasons]
  } else {
    diffs <- demand[valid] - cma[valid]
    raw_factors <- sapply(seq_len(L), function(s) {
      vals <- diffs[seasons[valid] == s]
      if (length(vals) > 0) mean(vals) else 0
    })
    factors <- raw_factors - mean(raw_factors)
    deseasonalized <- demand - factors[seasons]
  }
  
  t_idx <- seq_len(n_obs)
  fit <- lm(deseasonalized ~ t_idx)
  intercept_val <- as.numeric(coef(fit)[1])
  slope_val <- as.numeric(coef(fit)[2])
  
  trend_hat <- intercept_val + slope_val * t_idx
  next_trend <- intercept_val + slope_val * (n_obs + 1)
  next_season <- (n_obs %% L) + 1
  
  if (model_type == "multiplicative") {
    forecasts <- trend_hat * factors[seasons]
    next_forecast <- next_trend * factors[next_season]
  } else {
    forecasts <- trend_hat + factors[seasons]
    next_forecast <- next_trend + factors[next_season]
  }
  
  list(
    forecasts = forecasts,
    next_forecast = next_forecast,
    factors = factors,
    intercept = intercept_val,
    slope = slope_val
  )
}

seasonal_decomposition_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      fileInput(ns("file1"), "Upload data file (.xlsx, .xls, or .csv)",
                accept = c(".xlsx", ".xls", ".csv")),
      uiOutput(ns("col_select_ui")),
      radioButtons(ns("decomp_type"), "Decomposition model:",
                   choices = c("Multiplicative" = "multiplicative",
                               "Additive" = "additive")),
      radioButtons(ns("season_choice"), "How should seasonal cycle length (L) be chosen?",
                   choices = c("I will choose L" = "manual",
                               "Find the best L" = "auto")),
      conditionalPanel(
        condition = "input.season_choice == 'manual'",
        ns = ns,
        numericInput(ns("season_len"), "Periods per seasonal cycle (L)", value = 4, min = 2, step = 1)
      ),
      actionButton(ns("calculate"), "Run Seasonal Decomposition", class = "btn-primary", style = "margin-top: 15px;")
    ),
    mainPanel(
      uiOutput(ns("plot_title_ui")),
      plotOutput(ns("sdPlot"), height = "350px"),
      br(),
      h4("Seasonal indices"),
      DTOutput(ns("factorTable")),
      br(),
      h4("Error measures"),
      DTOutput(ns("errorTable")),
      br(),
      h4("Forecasts by period"),
      DTOutput(ns("forecastTable"))
    )
  )
}

seasonal_decomposition_server <- function(id) {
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
    
    sd_results <- eventReactive(input$calculate, {
      req(raw_data(), input$demand_col)
      demand <- as.numeric(raw_data()[[input$demand_col]])
      demand <- demand[!is.na(demand)]
      n_obs <- length(demand)
      req(n_obs >= 4)
      
      if (input$season_choice == "manual") {
        chosen_L <- input$season_len
        validate(need(!is.na(chosen_L) && chosen_L >= 2 && chosen_L <= floor(n_obs / 2),
                      "L must be between 2 and half of total observations."))
      } else {
        max_L <- min(12, floor(n_obs / 2))
        best_mse <- Inf
        chosen_L <- 2
        for (cand_L in 2:max_L) {
          out_tmp <- compute_ma_decomposition(demand, cand_L, input$decomp_type)
          mse_tmp <- mean((demand - out_tmp$forecasts)^2)
          if (mse_tmp < best_mse) {
            best_mse <- mse_tmp
            chosen_L <- cand_L
          }
        }
      }
      
      sd_out <- compute_ma_decomposition(demand, chosen_L, input$decomp_type)
      errors <- sd_out$forecasts - demand
      metrics <- calc_error_metrics(demand, sd_out$forecasts)
      
      df_res <- data.frame(
        Period = seq_len(n_obs),
        Demand = demand,
        Forecast = round(sd_out$forecasts, 2),
        Error = round(errors, 2)
      )
      
      factor_df <- data.frame(
        Season = seq_len(chosen_L),
        `Seasonal Index` = round(sd_out$factors, 4),
        check.names = FALSE
      )
      
      list(
        L = chosen_L,
        model_type = input$decomp_type,
        intercept = round(sd_out$intercept, 2),
        slope = round(sd_out$slope, 2),
        next_forecast = round(sd_out$next_forecast, 2),
        df = df_res,
        factor_df = factor_df,
        mad = metrics$mad,
        mse = metrics$mse,
        mape = metrics$mape,
        eval_range = paste0("1-", n_obs)
      )
    })
    
    output$plot_title_ui <- renderUI({
      res <- sd_results()
      req(res)
      tagList(
        h4(paste0("Seasonal Decomposition (L = ", res$L, ", ", res$model_type, ") — next-period forecast: ", res$next_forecast)),
        p(paste0("Deseasonalized trend line: Intercept = ", res$intercept, " | Slope = ", res$slope))
      )
    })
    
    output$sdPlot <- renderPlot({
      res <- sd_results()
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
        labs(title = paste0("Actual demand and Seasonal Decomposition (L = ", res$L, ") forecast"),
             y = "Demand", x = "Period") +
        theme_bw() +
        theme(
          legend.position = c(0.15, 0.85),
          legend.background = element_rect(fill = "transparent", color = NA),
          plot.title = element_text(face = "bold", size = 12, hjust = 0.5)
        )
    })
    
    output$factorTable <- renderDT({
      res <- sd_results()
      req(res)
      datatable(res$factor_df, options = list(dom = "t", pageLength = 12), rownames = FALSE)
    })
    
    output$errorTable <- renderDT({
      res <- sd_results()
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
      res <- sd_results()
      req(res)
      table_df <- res$df[, c("Period", "Demand", "Forecast", "Error")]
      colnames(table_df) <- c("Period", "Demand (D)", "Forecast (F)", "Error (e = F - D)")
      datatable(table_df, options = list(pageLength = 5, dom = "tp"), rownames = FALSE)
    })
  })
}