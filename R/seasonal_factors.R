compute_quick_seasonal <- function(demand, L) {
  n_obs <- length(demand)
  overall_mean <- mean(demand)
  seasons <- ((seq_len(n_obs) - 1) %% L) + 1
  season_means <- sapply(seq_len(L), function(s) mean(demand[seasons == s]))
  raw_factors <- season_means / overall_mean
  factors <- raw_factors * (L / sum(raw_factors))
  forecasts <- overall_mean * factors[seasons]
  next_season <- (n_obs %% L) + 1
  next_forecast <- overall_mean * factors[next_season]
  list(
    forecasts = forecasts,
    next_forecast = next_forecast,
    factors = factors,
    overall_mean = overall_mean
  )
}

seasonal_factors_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      fileInput(ns("file1"), "Upload data file (.xlsx, .xls, or .csv)",
                accept = c(".xlsx", ".xls", ".csv")),
      uiOutput(ns("col_select_ui")),
      radioButtons(ns("season_choice"), "How should seasonal cycle length (L) be chosen?",
                   choices = c("I will choose L" = "manual",
                               "Find the best L" = "auto")),
      conditionalPanel(
        condition = "input.season_choice == 'manual'",
        ns = ns,
        numericInput(ns("season_len"), "Periods per seasonal cycle (L)", value = 4, min = 2, step = 1)
      ),
      actionButton(ns("calculate"), "Run Seasonal Factors", class = "btn-primary", style = "margin-top: 15px;")
    ),
    mainPanel(
      uiOutput(ns("plot_title_ui")),
      plotOutput(ns("sfPlot"), height = "350px"),
      br(),
      h4("Seasonal factors"),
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

seasonal_factors_server <- function(id) {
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
    
    sf_results <- eventReactive(input$calculate, {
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
          out_tmp <- compute_quick_seasonal(demand, cand_L)
          mse_tmp <- mean((demand - out_tmp$forecasts)^2)
          if (mse_tmp < best_mse) {
            best_mse <- mse_tmp
            chosen_L <- cand_L
          }
        }
      }
      
      sf_out <- compute_quick_seasonal(demand, chosen_L)
      errors <- sf_out$forecasts - demand
      metrics <- calc_error_metrics(demand, sf_out$forecasts)
      
      df_res <- data.frame(
        Period = seq_len(n_obs),
        Demand = demand,
        Forecast = round(sf_out$forecasts, 2),
        Error = round(errors, 2)
      )
      
      factor_df <- data.frame(
        Season = seq_len(chosen_L),
        `Seasonal Factor` = round(sf_out$factors, 4),
        check.names = FALSE
      )
      
      list(
        L = chosen_L,
        overall_mean = round(sf_out$overall_mean, 2),
        next_forecast = round(sf_out$next_forecast, 2),
        df = df_res,
        factor_df = factor_df,
        mad = metrics$mad,
        mse = metrics$mse,
        mape = metrics$mape,
        eval_range = paste0("1-", n_obs)
      )
    })
    
    output$plot_title_ui <- renderUI({
      res <- sf_results()
      req(res)
      tagList(
        h4(paste0("Seasonal Factors (L = ", res$L, ") — next-period forecast: ", res$next_forecast)),
        p(paste0("Overall average demand: ", res$overall_mean))
      )
    })
    
    output$sfPlot <- renderPlot({
      res <- sf_results()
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
        labs(title = paste0("Actual demand and Seasonal Factors (L = ", res$L, ") forecast"),
             y = "Demand", x = "Period") +
        theme_bw() +
        theme(
          legend.position = c(0.15, 0.85),
          legend.background = element_rect(fill = "transparent", color = NA),
          plot.title = element_text(face = "bold", size = 12, hjust = 0.5)
        )
    })
    
    output$factorTable <- renderDT({
      res <- sf_results()
      req(res)
      datatable(res$factor_df, options = list(dom = "t", pageLength = 12), rownames = FALSE)
    })
    
    output$errorTable <- renderDT({
      res <- sf_results()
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
      res <- sf_results()
      req(res)
      table_df <- res$df[, c("Period", "Demand", "Forecast", "Error")]
      colnames(table_df) <- c("Period", "Demand (D)", "Forecast (F)", "Error (e = F - D)")
      datatable(table_df, options = list(pageLength = 5, dom = "tp"), rownames = FALSE)
    })
  })
}