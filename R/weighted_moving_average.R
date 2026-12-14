generate_weight_grid <- function(n_weights) {
  steps <- if (n_weights <= 3) 20 else if (n_weights == 4) 10 else 6
  res <- list()
  build_comp <- function(remaining, k, current) {
    if (k == 1) {
      res[[length(res) + 1]] <<- c(current, remaining) / steps
      return()
    }
    for (v in 0:remaining) {
      build_comp(remaining - v, k - 1, c(current, v))
    }
  }
  build_comp(steps, n_weights, numeric(0))
  res
}

weighted_moving_average_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      fileInput(ns("file1"), "Upload data file (.xlsx, .xls, or .csv)",
                accept = c(".xlsx", ".xls", ".csv")),
      uiOutput(ns("col_select_ui")),
      radioButtons(ns("w_choice"), "How should weights be chosen?",
                   choices = c("I will enter weights manually" = "manual",
                               "Find the best weights" = "auto")),
      conditionalPanel(
        condition = "input.w_choice == 'manual'",
        ns = ns,
        textInput(ns("weights_str"), "Weights (most recent to oldest, comma-separated)",
                  value = "0.5, 0.3, 0.2"),
        helpText("Weights are automatically normalized to sum to 1.")
      ),
      conditionalPanel(
        condition = "input.w_choice == 'auto'",
        ns = ns,
        numericInput(ns("auto_n"), "Number of past periods (N)", value = 3, min = 2, max = 6, step = 1)
      ),
      actionButton(ns("calculate"), "Run Weighted Moving Average", class = "btn-primary", style = "margin-top: 15px;")
    ),
    mainPanel(
      uiOutput(ns("plot_title_ui")),
      plotOutput(ns("wmaPlot"), height = "350px"),
      br(),
      h4("Error measures"),
      DTOutput(ns("errorTable")),
      br(),
      h4("Forecasts by period"),
      DTOutput(ns("forecastTable"))
    )
  )
}

weighted_moving_average_server <- function(id) {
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
    
    wma_results <- eventReactive(input$calculate, {
      req(raw_data(), input$demand_col)
      demand <- as.numeric(raw_data()[[input$demand_col]])
      demand <- demand[!is.na(demand)]
      n_obs <- length(demand)
      req(n_obs >= 3)
      
      if (input$w_choice == "manual") {
        w_raw <- suppressWarnings(as.numeric(trimws(strsplit(input$weights_str, ",")[[1]])))
        validate(
          need(length(w_raw) >= 1 && all(!is.na(w_raw)) && all(w_raw >= 0) && sum(w_raw) > 0,
               "Please enter valid non-negative numeric weights separated by commas.")
        )
        chosen_w <- w_raw / sum(w_raw)
      } else {
        n_w <- input$auto_n
        validate(need(n_w >= 2 && n_w < n_obs, "N must be between 2 and total observations - 1."))
        grid <- generate_weight_grid(n_w)
        best_mse <- Inf
        chosen_w <- rep(1 / n_w, n_w)
        valid_idx <- (n_w + 1):n_obs
        for (w_cand in grid) {
          fc_temp <- rep(NA, n_obs)
          for (i in valid_idx) {
            fc_temp[i] <- sum(w_cand * demand[(i - 1):(i - n_w)])
          }
          mse_temp <- mean((demand[valid_idx] - fc_temp[valid_idx])^2)
          if (mse_temp < best_mse) {
            best_mse <- mse_temp
            chosen_w <- w_cand
          }
        }
      }
      
      n_periods <- length(chosen_w)
      validate(need(n_periods < n_obs, "Number of weights must be less than total observations."))
      
      forecasts <- rep(NA, n_obs)
      for (i in (n_periods + 1):n_obs) {
        forecasts[i] <- sum(chosen_w * demand[(i - 1):(i - n_periods)])
      }
      
      next_forecast <- sum(chosen_w * demand[n_obs:(n_obs - n_periods + 1)])
      
      errors <- rep(NA, n_obs)
      valid_idx <- (n_periods + 1):n_obs
      errors[valid_idx] <- forecasts[valid_idx] - demand[valid_idx]
      
      metrics <- calc_error_metrics(demand, forecasts)
      eval_range <- paste0(n_periods + 1, "-", n_obs)
      
      df_res <- data.frame(
        Period = seq_len(n_obs),
        Demand = demand,
        Forecast = round(forecasts, 2),
        Error = round(errors, 2)
      )
      
      list(
        weights = round(chosen_w, 3),
        n = n_periods,
        next_forecast = round(next_forecast, 2),
        df = df_res,
        mad = metrics$mad,
        mse = metrics$mse,
        mape = metrics$mape,
        eval_range = eval_range
      )
    })
    
    output$plot_title_ui <- renderUI({
      res <- wma_results()
      req(res)
      w_text <- paste(res$weights, collapse = ", ")
      tagList(
        h4(paste0("WMA(", res$n, ") — next-period forecast: ", res$next_forecast)),
        p(paste0("Normalized weights (most recent to oldest): [", w_text, "]"))
      )
    })
    
    output$wmaPlot <- renderPlot({
      res <- wma_results()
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
        labs(title = paste0("Actual demand and WMA(", res$n, ") forecast"),
             y = "Demand", x = "Period") +
        theme_bw() +
        theme(
          legend.position = c(0.15, 0.85),
          legend.background = element_rect(fill = "transparent", color = NA),
          plot.title = element_text(face = "bold", size = 12, hjust = 0.5)
        )
    })
    
    output$errorTable <- renderDT({
      res <- wma_results()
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
      res <- wma_results()
      req(res)
      table_df <- res$df[, c("Period", "Demand", "Forecast", "Error")]
      colnames(table_df) <- c("Period", "Demand (D)", "Forecast (F)", "Error (e = F - D)")
      datatable(table_df, options = list(pageLength = 5, dom = "tp"), rownames = FALSE)
    })
  })
}