estimate_winters_init <- function(demand, L) {
  n_obs <- length(demand)
  n_cycles <- floor(n_obs / L)
  seasons <- ((seq_len(n_obs) - 1) %% L) + 1
  
  ratios <- numeric(n_cycles * L)
  for (c_idx in seq_len(n_cycles)) {
    idx <- ((c_idx - 1) * L + 1):(c_idx * L)
    c_mean <- mean(demand[idx])
    ratios[idx] <- demand[idx] / c_mean
  }
  
  init_seasons <- seasons[seq_len(n_cycles * L)]
  raw_S <- sapply(seq_len(L), function(s) mean(ratios[init_seasons == s]))
  init_S <- raw_S * (L / sum(raw_S))
  
  deseason <- demand / init_S[seasons]
  reg_init <- fit_initial_regression(deseason)
  
  list(
    level = reg_init$level,
    slope = reg_init$slope,
    seasons = init_S
  )
}

compute_winters_series <- function(demand, L, alpha, beta, gamma, init_level, init_slope, init_S) {
  n_obs <- length(demand)
  forecasts <- numeric(n_obs)
  S_hist <- numeric(n_obs + L)
  S_hist[seq_len(L)] <- init_S
  
  L_curr <- init_level
  T_curr <- init_slope
  
  for (t in seq_len(n_obs)) {
    s_prev <- S_hist[t]
    forecasts[t] <- (L_curr + T_curr) * s_prev
    L_next <- alpha * (demand[t] / s_prev) + (1 - alpha) * (L_curr + T_curr)
    T_next <- beta * (L_next - L_curr) + (1 - beta) * T_curr
    S_hist[t + L] <- gamma * (demand[t] / L_next) + (1 - gamma) * s_prev
    L_curr <- L_next
    T_curr <- T_next
  }
  
  next_forecast <- (L_curr + T_curr) * S_hist[n_obs + 1]
  
  final_S <- numeric(L)
  for (offset in seq_len(L)) {
    period_idx <- n_obs + offset
    season_num <- ((period_idx - 1) %% L) + 1
    final_S[season_num] <- S_hist[period_idx]
  }
  
  list(
    forecasts = forecasts,
    next_forecast = next_forecast,
    final_seasons = final_S
  )
}

winters_method_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      fileInput(ns("file1"), "Upload data file (.xlsx, .xls, or .csv)",
                accept = c(".xlsx", ".xls", ".csv")),
      uiOutput(ns("col_select_ui")),
      numericInput(ns("season_len"), "Periods per seasonal cycle (L)", value = 4, min = 2, step = 1),
      radioButtons(ns("param_choice"), "How should alpha, beta, and gamma be chosen?",
                   choices = c("I will enter parameters manually" = "manual",
                               "Find the best alpha, beta, and gamma" = "auto")),
      conditionalPanel(
        condition = "input.param_choice == 'manual'",
        ns = ns,
        numericInput(ns("alpha_val"), "Level smoothing (alpha)", value = 0.2, min = 0.01, max = 0.99, step = 0.01),
        numericInput(ns("beta_val"), "Trend smoothing (beta)", value = 0.1, min = 0.01, max = 0.99, step = 0.01),
        numericInput(ns("gamma_val"), "Seasonal smoothing (gamma)", value = 0.2, min = 0.01, max = 0.99, step = 0.01)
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
      actionButton(ns("calculate"), "Run Winters' Method", class = "btn-primary", style = "margin-top: 15px;")
    ),
    mainPanel(
      uiOutput(ns("plot_title_ui")),
      plotOutput(ns("wintersPlot"), height = "350px"),
      br(),
      h4("Final seasonal factors"),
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

winters_method_server <- function(id) {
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
    
    winters_results <- eventReactive(input$calculate, {
      req(raw_data(), input$demand_col, input$season_len)
      demand <- as.numeric(raw_data()[[input$demand_col]])
      demand <- demand[!is.na(demand)]
      n_obs <- length(demand)
      chosen_L <- input$season_len
      
      validate(
        need(!is.na(chosen_L) && chosen_L >= 2 && chosen_L <= floor(n_obs / 2),
             "Cycle length L must be between 2 and half of total observations (at least 2 full cycles required).")
      )
      
      auto_init <- estimate_winters_init(demand, chosen_L)
      init_S <- auto_init$seasons
      
      if (input$init_choice == "regression") {
        init_l <- auto_init$level
        init_t <- auto_init$slope
      } else {
        req(!is.na(input$init_level), !is.na(input$init_slope))
        init_l <- as.numeric(input$init_level)
        init_t <- as.numeric(input$init_slope)
      }
      
      if (input$param_choice == "manual") {
        validate(
          need(!is.na(input$alpha_val) && input$alpha_val > 0 && input$alpha_val < 1, "Alpha must be between 0.01 and 0.99."),
          need(!is.na(input$beta_val) && input$beta_val > 0 && input$beta_val < 1, "Beta must be between 0.01 and 0.99."),
          need(!is.na(input$gamma_val) && input$gamma_val > 0 && input$gamma_val < 1, "Gamma must be between 0.01 and 0.99.")
        )
        chosen_alpha <- input$alpha_val
        chosen_beta <- input$beta_val
        chosen_gamma <- input$gamma_val
      } else {
        grid_vals <- c(0.1, 0.3, 0.5, 0.7, 0.9)
        best_mse <- Inf
        best_par <- c(0.2, 0.1, 0.2)
        for (a in grid_vals) {
          for (b in grid_vals) {
            for (g in grid_vals) {
              res_tmp <- compute_winters_series(demand, chosen_L, a, b, g, init_l, init_t, init_S)
              mse_tmp <- mean((demand - res_tmp$forecasts)^2)
              if (mse_tmp < best_mse) {
                best_mse <- mse_tmp
                best_par <- c(a, b, g)
              }
            }
          }
        }
        opt <- optim(
          par = best_par,
          fn = function(p) {
            res_tmp <- compute_winters_series(demand, chosen_L, p[1], p[2], p[3], init_l, init_t, init_S)
            mean((demand - res_tmp$forecasts)^2)
          },
          method = "L-BFGS-B",
          lower = c(0.01, 0.01, 0.01),
          upper = c(0.99, 0.99, 0.99)
        )
        chosen_alpha <- round(opt$par[1], 4)
        chosen_beta <- round(opt$par[2], 4)
        chosen_gamma <- round(opt$par[3], 4)
      }
      
      w_out <- compute_winters_series(demand, chosen_L, chosen_alpha, chosen_beta, chosen_gamma, init_l, init_t, init_S)
      errors <- w_out$forecasts - demand
      metrics <- calc_error_metrics(demand, w_out$forecasts)
      
      df_res <- data.frame(
        Period = seq_len(n_obs),
        Demand = demand,
        Forecast = round(w_out$forecasts, 2),
        Error = round(errors, 2)
      )
      
      factor_df <- data.frame(
        Season = seq_len(chosen_L),
        `Seasonal Factor` = round(w_out$final_seasons, 4),
        check.names = FALSE
      )
      
      list(
        L = chosen_L,
        alpha = chosen_alpha,
        beta = chosen_beta,
        gamma = chosen_gamma,
        init_level = round(init_l, 2),
        init_slope = round(init_t, 2),
        next_forecast = round(w_out$next_forecast, 2),
        df = df_res,
        factor_df = factor_df,
        mad = metrics$mad,
        mse = metrics$mse,
        mape = metrics$mape,
        eval_range = paste0("1-", n_obs)
      )
    })
    
    output$plot_title_ui <- renderUI({
      res <- winters_results()
      req(res)
      tagList(
        h4(paste0("Winters' Method (L = ", res$L, ", alpha = ", res$alpha, ", beta = ", res$beta, ", gamma = ", res$gamma,
                  ") — next-period forecast: ", res$next_forecast)),
        p(paste0("Initial level (L0): ", res$init_level, " | Initial slope (T0): ", res$init_slope))
      )
    })
    
    output$wintersPlot <- renderPlot({
      res <- winters_results()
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
        labs(title = "Actual demand and Winters' Method forecast",
             y = "Demand", x = "Period") +
        theme_bw() +
        theme(
          legend.position = c(0.15, 0.85),
          legend.background = element_rect(fill = "transparent", color = NA),
          plot.title = element_text(face = "bold", size = 12, hjust = 0.5)
        )
    })
    
    output$factorTable <- renderDT({
      res <- winters_results()
      req(res)
      datatable(res$factor_df, options = list(dom = "t", pageLength = 12), rownames = FALSE)
    })
    
    output$errorTable <- renderDT({
      res <- winters_results()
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
      res <- winters_results()
      req(res)
      table_df <- res$df[, c("Period", "Demand", "Forecast", "Error")]
      colnames(table_df) <- c("Period", "Demand (D)", "Forecast (F)", "Error (e = F - D)")
      datatable(table_df, options = list(pageLength = 5, dom = "tp"), rownames = FALSE)
    })
  })
}