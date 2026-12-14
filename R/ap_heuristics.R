ap_heuristics_ui <- function(id, method = c("chase", "level", "mixed")) {
  method <- match.arg(method)
  ns <- NS(id)
  
  method_controls <- switch(
    method,
    "chase" = NULL,
    "level" = tagList(
      hr(),
      radioButtons(
        ns("level_rule"),
        "Constant workforce sizing rule:",
        choices = c(
          "No stockouts allowed (max cumulative net demand ratio)" = "no_stockout",
          "Horizon average (total net demand / total capacity)" = "average"
        )
      )
    ),
    "mixed" = tagList(
      hr(),
      uiOutput(ns("change_periods_ui"))
    )
  )
  
  btn_label <- switch(
    method,
    "chase" = "Run Zero-Inventory (Chase) Plan",
    "level" = "Run Constant-Workforce (Level) Plan",
    "mixed" = "Run Mixed Plan"
  )
  
  sidebarLayout(
    sidebarPanel(
      ap_data_inputs_ui(ns),
      method_controls,
      actionButton(ns("calculate"), btn_label, class = "btn-primary", style = "margin-top: 15px;")
    ),
    mainPanel(
      h4("Input Data (Double-click any Period Name cell to edit)"),
      DTOutput(ns("editable_input_table")),
      br(),
      uiOutput(ns("summary_header_ui")),
      plotOutput(ns("cumPlot"), height = "350px"),
      br(),
      h4("Cost Comparison: Original vs. Whole Workers (Rounded Up)"),
      DTOutput(ns("costComparisonTable")),
      br(),
      h4("Original Aggregate Plan (Exact / Fractional Workers)"),
      DTOutput(ns("origPlanTable")),
      br(),
      h4("Whole-Worker Aggregate Plan (Workers Rounded Up)"),
      DTOutput(ns("intPlanTable"))
    )
  )
}

ap_heuristics_server <- function(id, method = c("chase", "level", "mixed")) {
  method <- match.arg(method)
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    shared <- ap_setup_data_server(input, output, session)
    
    if (method == "mixed") {
      output$change_periods_ui <- renderUI({
        df <- shared$plan_data()
        req(df)
        periods <- df$Period
        default_sel <- if (length(periods) >= 4) periods[c(1, ceiling(length(periods) / 2) + 1)] else periods[1]
        checkboxGroupInput(
          ns("change_periods"),
          "Select periods where workforce can change:",
          choices = periods,
          selected = default_sel
        )
      })
    }
    
    calc_results <- eventReactive(input$calculate, {
      df <- shared$plan_data()
      req(df)
      K <- shared$k_value()
      params <- shared$params()
      
      periods <- df$Period
      demand <- df$Demand
      days <- df$WorkingDays
      n <- length(demand)
      validate(need(all(days > 0), "Working days must be positive in all periods."))
      
      nd <- compute_net_demand(demand, params$i0, params$iT)
      net_d <- nd$net_demand
      cum_net_d <- nd$cum_net_demand
      
      if (method == "chase") {
        workers_orig <- net_d / (K * days)
      } else if (method == "level") {
        if (input$level_rule == "no_stockout") {
          cum_cap_per_worker <- K * cumsum(days)
          w_const <- max(cum_net_d / cum_cap_per_worker)
        } else {
          w_const <- sum(net_d) / (K * sum(days))
        }
        workers_orig <- rep(w_const, n)
      } else {
        sel_periods <- input$change_periods
        change_idx <- which(periods %in% sel_periods)
        change_idx <- sort(unique(change_idx))
        
        workers_orig <- numeric(n)
        cum_prod_so_far <- 0
        
        if (length(change_idx) == 0) {
          workers_orig <- rep(params$w0, n)
        } else {
          if (change_idx[1] > 1) {
            first_end <- change_idx[1] - 1
            workers_orig[1:first_end] <- params$w0
            cum_prod_so_far <- sum(K * days[1:first_end] * params$w0)
          }
          
          for (b in seq_along(change_idx)) {
            b_start <- change_idx[b]
            b_end <- if (b < length(change_idx)) change_idx[b + 1] - 1 else n
            block_indices <- b_start:b_end
            
            cum_days_block <- cumsum(days[block_indices])
            rem_net_cum <- pmax(0, cum_net_d[block_indices] - cum_prod_so_far)
            w_block <- max(rem_net_cum / (K * cum_days_block))
            
            workers_orig[block_indices] <- w_block
            cum_prod_so_far <- cum_prod_so_far + sum(K * days[block_indices] * w_block)
          }
        }
      }
      
      prod_orig <- K * days * workers_orig
      workers_int <- ceiling(workers_orig - 1e-9)
      prod_int <- K * days * workers_int
      
      orig_summary <- build_plan_summary(periods, days, demand, net_d, workers_orig, prod_orig, params)
      int_summary <- build_plan_summary(periods, days, demand, net_d, workers_int, prod_int, params)
      
      method_title <- switch(
        method,
        "chase" = "Zero-Inventory (Chase) Plan",
        "level" = "Constant-Workforce (Level) Plan",
        "mixed" = "Mixed Aggregate Plan"
      )
      
      list(
        title = method_title,
        K = round(K, 4),
        periods = periods,
        cum_net_d = cum_net_d,
        orig = orig_summary,
        int = int_summary
      )
    })
    
    output$summary_header_ui <- renderUI({
      res <- calc_results()
      req(res)
      tagList(
        h4(paste0(res$title, " (Productivity K = ", res$K, " units/worker-day)")),
        p(paste0(
          "Original Total Cost: $", format(res$orig$costs["Total Cost"], big.mark = ","),
          " | Whole-Worker Total Cost: $", format(res$int$costs["Total Cost"], big.mark = ",")
        ))
      )
    })
    
    output$cumPlot <- renderPlot({
      res <- calc_results()
      req(res)
      plot_cumulative_ap(
        res$periods,
        res$cum_net_d,
        res$orig$cum_prod,
        res$int$cum_prod,
        paste0(res$title, " — Cumulative Production vs. Cumulative Net Demand")
      )
    })
    
    output$costComparisonTable <- renderDT({
      res <- calc_results()
      req(res)
      keep_items <- c(
        "Hiring Cost",
        "Firing Cost",
        "Inventory Holding Cost",
        "Regular Time Production Cost",
        "Total Cost"
      )
      cost_df <- data.frame(
        `Cost Component` = keep_items,
        `Original Plan ($)` = as.numeric(res$orig$costs[keep_items]),
        `Whole-Worker Plan ($)` = as.numeric(res$int$costs[keep_items]),
        `Difference ($)` = round(as.numeric(res$int$costs[keep_items]) - as.numeric(res$orig$costs[keep_items]), 2),
        check.names = FALSE
      )
      datatable(cost_df, options = list(dom = "t", pageLength = 10, ordering = FALSE), rownames = FALSE) %>%
        formatStyle(
          "Cost Component",
          target = "row",
          fontWeight = styleEqual("Total Cost", "bold")
        )
    })
    
    output$origPlanTable <- renderDT({
      res <- calc_results()
      req(res)
      cols_show <- c("Period", "Working Days", "Demand", "Net Demand", "Workers", "Hired", "Fired", "Regular Prod.", "Ending Inv.")
      datatable(res$orig$table[, cols_show], options = list(dom = "t", pageLength = 50, ordering = FALSE), rownames = FALSE)
    })
    
    output$intPlanTable <- renderDT({
      res <- calc_results()
      req(res)
      cols_show <- c("Period", "Working Days", "Demand", "Net Demand", "Workers", "Hired", "Fired", "Regular Prod.", "Ending Inv.")
      datatable(res$int$table[, cols_show], options = list(dom = "t", pageLength = 50, ordering = FALSE), rownames = FALSE)
    })
  })
}