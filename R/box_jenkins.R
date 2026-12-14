fit_arima_safe <- function(demand, order) {
  fit <- tryCatch(
    stats::arima(demand, order = order, method = "CSS-ML"),
    error = function(e) NULL
  )
  if (is.null(fit)) {
    fit <- tryCatch(
      stats::arima(demand, order = order, method = "ML"),
      error = function(e) NULL
    )
  }
  if (is.null(fit)) {
    fit <- tryCatch(
      stats::arima(demand, order = order, method = "CSS"),
      error = function(e) NULL
    )
  }
  fit
}

select_diff_order <- function(demand) {
  best_d <- 0
  best_sd <- stats::sd(demand)
  for (d_cand in 1:2) {
    if (length(demand) > d_cand + 5) {
      d_series <- diff(demand, differences = d_cand)
      curr_sd <- stats::sd(d_series)
      if (!is.na(curr_sd) && curr_sd < best_sd) {
        best_sd <- curr_sd
        best_d <- d_cand
      }
    }
  }
  best_d
}

box_jenkins_ui <- function(id, model_type = c("AR", "MA", "ARMA", "ARIMA")) {
  model_type <- match.arg(model_type)
  ns <- NS(id)
  
  param_label <- switch(
    model_type,
    "AR" = "How should order p be chosen?",
    "MA" = "How should order q be chosen?",
    "ARMA" = "How should orders (p, q) be chosen?",
    "ARIMA" = "How should orders (p, d, q) be chosen?"
  )
  
  manual_inputs <- switch(
    model_type,
    "AR" = tagList(
      numericInput(ns("p_val"), "Autoregressive order (p)", value = 1, min = 1, max = 10, step = 1)
    ),
    "MA" = tagList(
      numericInput(ns("q_val"), "Moving average order (q)", value = 1, min = 1, max = 10, step = 1)
    ),
    "ARMA" = tagList(
      numericInput(ns("p_val"), "Autoregressive order (p)", value = 1, min = 0, max = 10, step = 1),
      numericInput(ns("q_val"), "Moving average order (q)", value = 1, min = 0, max = 10, step = 1)
    ),
    "ARIMA" = tagList(
      numericInput(ns("p_val"), "Autoregressive order (p)", value = 1, min = 0, max = 10, step = 1),
      numericInput(ns("d_val"), "Differencing order (d)", value = 1, min = 0, max = 2, step = 1),
      numericInput(ns("q_val"), "Moving average order (q)", value = 1, min = 0, max = 10, step = 1)
    )
  )
  
  sidebarLayout(
    sidebarPanel(
      fileInput(ns("file1"), "Upload data file (.xlsx, .xls, or .csv)",
                accept = c(".xlsx", ".xls", ".csv")),
      uiOutput(ns("col_select_ui")),
      radioButtons(ns("param_choice"), param_label,
                   choices = c("I will enter parameters manually" = "manual",
                               "Find the best parameters (AIC)" = "auto")),
      conditionalPanel(
        condition = "input.param_choice == 'manual'",
        ns = ns,
        manual_inputs
      ),
      actionButton(ns("calculate"), paste("Run", model_type, "Model"),
                   class = "btn-primary", style = "margin-top: 15px;")
    ),
    mainPanel(
      uiOutput(ns("plot_title_ui")),
      plotOutput(ns("bjPlot"), height = "350px"),
      br(),
      h4("ACF and PACF diagnostics"),
      plotOutput(ns("acfPacfPlot"), height = "300px"),
      br(),
      h4("Parameter estimates"),
      DTOutput(ns("paramTable")),
      br(),
      h4("Error measures"),
      DTOutput(ns("errorTable")),
      br(),
      h4("Forecasts by period"),
      DTOutput(ns("forecastTable"))
    )
  )
}

box_jenkins_server <- function(id, model_type = c("AR", "MA", "ARMA", "ARIMA")) {
  model_type <- match.arg(model_type)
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
    
    bj_results <- eventReactive(input$calculate, {
      req(raw_data(), input$demand_col)
      demand <- as.numeric(raw_data()[[input$demand_col]])
      demand <- demand[!is.na(demand)]
      n_obs <- length(demand)
      validate(need(n_obs >= 8, "At least 8 observations are required for Box-Jenkins modeling."))
      
      best_fit <- NULL
      chosen_order <- c(1, 0, 0)
      
      if (input$param_choice == "manual") {
        p <- if (model_type %in% c("AR", "ARMA", "ARIMA")) as.integer(input$p_val) else 0L
        d <- if (model_type == "ARIMA") as.integer(input$d_val) else 0L
        q <- if (model_type %in% c("MA", "ARMA", "ARIMA")) as.integer(input$q_val) else 0L
        
        validate(
          need(!is.na(p) && p >= 0 && !is.na(d) && d >= 0 && !is.na(q) && q >= 0,
               "Orders must be non-negative integers."),
          need((p + q) >= 1, "At least one of p or q must be greater than 0.")
        )
        
        chosen_order <- c(p, d, q)
        best_fit <- fit_arima_safe(demand, chosen_order)
      } else {
        max_lag <- min(4, floor(n_obs / 4))
        if (max_lag < 1) max_lag <- 1
        
        d_opt <- if (model_type == "ARIMA") select_diff_order(demand) else 0L
        p_grid <- if (model_type == "AR") seq_len(max_lag) else if (model_type %in% c("ARMA", "ARIMA")) 0:max_lag else 0L
        q_grid <- if (model_type == "MA") seq_len(max_lag) else if (model_type %in% c("ARMA", "ARIMA")) 0:max_lag else 0L
        
        best_aic <- Inf
        for (p_cand in p_grid) {
          for (q_cand in q_grid) {
            if ((p_cand + q_cand) == 0) next
            cand_order <- c(p_cand, d_opt, q_cand)
            cand_fit <- fit_arima_safe(demand, cand_order)
            if (!is.null(cand_fit) && is.finite(cand_fit$aic) && cand_fit$aic < best_aic) {
              best_aic <- cand_fit$aic
              best_fit <- cand_fit
              chosen_order <- cand_order
            }
          }
        }
      }
      
      validate(need(!is.null(best_fit), "Model could not be estimated with the selected parameters. Try smaller orders."))
      
      p <- chosen_order[1]
      d <- chosen_order[2]
      q <- chosen_order[3]
      
      resids <- as.numeric(stats::residuals(best_fit))
      forecasts <- demand - resids
      if (d > 0 && d < n_obs) {
        forecasts[seq_len(d)] <- NA_real_
      }
      
      next_pred <- tryCatch(
        as.numeric(stats::predict(best_fit, n.ahead = 1)$pred[1]),
        error = function(e) tail(demand, 1)
      )
      
      errors <- forecasts - demand
      metrics <- calc_error_metrics(demand, forecasts)
      
      eval_start <- d + 1
      eval_range <- paste0(eval_start, "-", n_obs)
      
      coefs <- stats::coef(best_fit)
      se_vals <- tryCatch(
        sqrt(diag(stats::vcov(best_fit))),
        error = function(e) rep(NA_real_, length(coefs))
      )
      z_vals <- ifelse(!is.na(se_vals) & se_vals > 0, coefs / se_vals, NA_real_)
      p_vals <- ifelse(!is.na(z_vals), 2 * (1 - stats::pnorm(abs(z_vals))), NA_real_)
      
      param_df <- data.frame(
        Parameter = names(coefs),
        Estimate = round(as.numeric(coefs), 4),
        `Std. Error` = round(as.numeric(se_vals), 4),
        `z-value` = round(as.numeric(z_vals), 3),
        `p-value` = round(as.numeric(p_vals), 4),
        check.names = FALSE
      )
      
      df_res <- data.frame(
        Period = seq_len(n_obs),
        Demand = demand,
        Forecast = round(forecasts, 2),
        Error = round(errors, 2)
      )
      
      model_label <- switch(
        model_type,
        "AR" = paste0("AR(", p, ")"),
        "MA" = paste0("MA(", q, ")"),
        "ARMA" = paste0("ARMA(", p, ", ", q, ")"),
        "ARIMA" = paste0("ARIMA(", p, ", ", d, ", ", q, ")")
      )
      
      diag_series <- if (d > 0) diff(demand, differences = d) else demand
      
      list(
        model_label = model_label,
        d = d,
        aic = round(best_fit$aic, 2),
        sigma2 = round(best_fit$sigma2, 2),
        next_forecast = round(next_pred, 2),
        diag_series = diag_series,
        df = df_res,
        param_df = param_df,
        mad = metrics$mad,
        mse = metrics$mse,
        mape = metrics$mape,
        eval_range = eval_range
      )
    })
    
    output$plot_title_ui <- renderUI({
      res <- bj_results()
      req(res)
      tagList(
        h4(paste0(res$model_label, " — next-period forecast: ", res$next_forecast)),
        p(paste0("AIC: ", res$aic, " | Innovation variance (sigma^2): ", res$sigma2))
      )
    })
    
    output$bjPlot <- renderPlot({
      res <- bj_results()
      req(res)
      df <- res$df
      next_df <- data.frame(Period = nrow(df) + 1, Forecast = res$next_forecast)
      
      ggplot() +
        geom_line(data = df, aes(x = Period, y = Demand, color = "Actual demand"), linetype = "solid", linewidth = 0.8) +
        geom_point(data = df, aes(x = Period, y = Demand, color = "Actual demand"), shape = 16, size = 2) +
        geom_line(data = df, aes(x = Period, y = Forecast, color = "Forecast"), linetype = "dashed", linewidth = 0.8, na.rm = TRUE) +
        geom_point(data = df, aes(x = Period, y = Forecast, color = "Forecast"), shape = 17, size = 2, na.rm = TRUE) +
        geom_point(data = next_df, aes(x = Period, y = Forecast, color = "Next-period forecast"), shape = 17, size = 4) +
        scale_color_manual(
          name = NULL,
          values = c("Actual demand" = "#555555",
                     "Forecast" = "#2980b9",
                     "Next-period forecast" = "#d35400"),
          breaks = c("Actual demand", "Forecast", "Next-period forecast")
        ) +
        labs(title = paste0("Actual demand and ", res$model_label, " forecast"),
             y = "Demand", x = "Period") +
        theme_bw() +
        theme(
          legend.position = c(0.15, 0.85),
          legend.background = element_rect(fill = "transparent", color = NA),
          plot.title = element_text(face = "bold", size = 12, hjust = 0.5)
        )
    })
    
    output$acfPacfPlot <- renderPlot({
      res <- bj_results()
      req(res)
      s <- res$diag_series
      suffix <- if (res$d > 0) paste0(" (Differenced, d = ", res$d, ")") else " (Original Series)"
      old_par <- par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
      on.exit(par(old_par))
      stats::acf(s, main = paste0("ACF", suffix))
      stats::pacf(s, main = paste0("PACF", suffix))
    })
    
    output$paramTable <- renderDT({
      res <- bj_results()
      req(res)
      datatable(res$param_df, options = list(dom = "t", pageLength = 15), rownames = FALSE)
    })
    
    output$errorTable <- renderDT({
      res <- bj_results()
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
      res <- bj_results()
      req(res)
      table_df <- res$df[, c("Period", "Demand", "Forecast", "Error")]
      colnames(table_df) <- c("Period", "Demand (D)", "Forecast (F)", "Error (e = F - D)")
      datatable(table_df, options = list(pageLength = 5, dom = "tp"), rownames = FALSE)
    })
  })
}