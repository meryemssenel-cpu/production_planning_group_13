# ==============================================================================
# Inventory Planning:
# 1. All-Units Quantity Discount Module
# 2. Single Period (Newsvendor) Module (Normal & Discrete Demand)
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. Sub-Module: All-Units Quantity Discount
# ------------------------------------------------------------------------------
inv_discount_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      fileInput(
        ns("file1"),
        "Optional: Upload price break table (.xlsx, .xls, or .csv)",
        accept = c(".xlsx", ".xls", ".csv")
      ),
      numericInput(ns("n_tiers"), "Number of price tiers", value = 3, min = 2, max = 10, step = 1),
      actionButton(ns("reset_tiers"), "Reset Sample Price Breaks", class = "btn-default"),
      hr(),
      h5("Demand & Lead Time"),
      fluidRow(
        column(6, numericInput(ns("demand"), "Demand rate (lambda)", value = 20, min = 0.0001, step = 1)),
        column(6, selectInput(ns("demand_unit"), "Demand time unit", choices = c("day", "week", "month", "year"), selected = "day"))
      ),
      fluidRow(
        column(6, numericInput(ns("lead_time"), "Lead time (tau)", value = 5, min = 0, step = 1)),
        column(6, selectInput(ns("lt_unit"), "Lead time unit", choices = c("day", "week", "month", "year"), selected = "day"))
      ),
      numericInput(ns("work_days"), "Working days per year", value = 250, min = 1, max = 366, step = 5),
      hr(),
      h5("Ordering & Holding Costs"),
      numericInput(ns("order_cost"), "Ordering cost per order K ($)", value = 50, min = 0.01, step = 5),
      inv_holding_ui(ns),
      actionButton(ns("calculate"), "Find Optimal Discount Order Quantity", class = "btn-primary", style = "margin-top: 10px;"),
      hr(),
      h5("Download Evaluation Table"),
      downloadButton(ns("download_xlsx"), "Download Excel (.xlsx)"),
      br(), br(),
      downloadButton(ns("download_csv"), "Download CSV (.csv)")
    ),
    mainPanel(
      h4("All-Units Price Break Schedule (Double-click cells to edit)"),
      DTOutput(ns("tierInputTable")),
      br(),
      uiOutput(ns("discount_warning_ui")),
      uiOutput(ns("policy_summary_ui")),
      plotOutput(ns("discountPlot"), height = "380px"),
      br(),
      h4("Price Tier Evaluation & Total Annual Cost Comparison"),
      DTOutput(ns("discountResultsTable"))
    )
  )
}

inv_discount_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    tiers_rv <- reactiveVal(NULL)
    
    init_tiers <- function(nt) {
      if (nt == 3) {
        df <- data.frame(
          Tier = c("Tier 1", "Tier 2", "Tier 3"),
          `Min Qty (Inclusive)` = c(1, 500, 1000),
          `Max Qty (Exclusive)` = c(500, 1000, Inf),
          `Unit Price ($)` = c(20.00, 18.50, 17.00),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
      } else {
        mins <- c(1, seq(300, by = 300, length.out = nt - 1))
        maxs <- c(mins[-1], Inf)
        prices <- round(seq(25, 15, length.out = nt), 2)
        df <- data.frame(
          Tier = paste("Tier", seq_len(nt)),
          `Min Qty (Inclusive)` = mins,
          `Max Qty (Exclusive)` = maxs,
          `Unit Price ($)` = prices,
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
      }
      tiers_rv(df)
    }
    
    observe({
      if (is.null(tiers_rv())) init_tiers(3)
    })
    
    observeEvent(input$reset_tiers, {
      req(input$n_tiers)
      init_tiers(max(2, min(10, as.integer(input$n_tiers))))
    })
    
    observeEvent(input$n_tiers, {
      req(input$n_tiers)
      nt <- max(2, min(10, as.integer(input$n_tiers)))
      if (!is.null(tiers_rv()) && nrow(tiers_rv()) != nt) {
        init_tiers(nt)
      }
    })
    
    observeEvent(input$file1, {
      df_up <- read_inv_file(input$file1)
      req(df_up)
      num_cols <- names(df_up)[sapply(df_up, is.numeric)]
      validate(need(length(num_cols) >= 2, "Uploaded price break file must contain at least 2 numeric columns (Min Qty and Unit Price)."))
      
      if (length(num_cols) >= 3) {
        mins <- as.numeric(df_up[[num_cols[1]]])
        maxs <- as.numeric(df_up[[num_cols[2]]])
        prices <- as.numeric(df_up[[num_cols[3]]])
      } else {
        mins <- as.numeric(df_up[[num_cols[1]]])
        maxs <- c(mins[-1], Inf)
        prices <- as.numeric(df_up[[num_cols[2]]])
      }
      nt <- length(mins)
      updateNumericInput(session, "n_tiers", value = nt)
      tiers_rv(data.frame(
        Tier = paste("Tier", seq_len(nt)),
        `Min Qty (Inclusive)` = mins,
        `Max Qty (Exclusive)` = maxs,
        `Unit Price ($)` = prices,
        check.names = FALSE,
        stringsAsFactors = FALSE
      ))
    })
    
    output$tierInputTable <- renderDT({
      df <- tiers_rv()
      req(df)
      datatable(
        df,
        editable = list(target = "cell", disable = list(columns = 0)),
        options = list(dom = "t", pageLength = 15, ordering = FALSE),
        rownames = FALSE
      )
    })
    
    observeEvent(input$tierInputTable_cell_edit, {
      info <- input$tierInputTable_cell_edit
      df <- tiers_rv()
      req(df)
      r <- info$row
      c <- info$col + 1
      raw_str <- trimws(as.character(info$value))
      if (r >= 1 && r <= nrow(df) && c %in% c(2, 3, 4)) {
        if (c == 3 && tolower(raw_str) %in% c("inf", "unlimited", "infinity")) {
          df[r, c] <- Inf
        } else {
          val <- suppressWarnings(as.numeric(raw_str))
          if (!is.na(val)) {
            df[r, c] <- val
            if (c == 2 && r > 1) {
              df[r - 1, 3] <- val
            }
          }
        }
        tiers_rv(df)
      }
    })
    
    tier_validation <- reactive({
      df <- tiers_rv()
      if (is.null(df) || nrow(df) < 1) {
        return(list(valid = FALSE, msg = "Price break table cannot be empty."))
      }
      mins <- as.numeric(df$`Min Qty (Inclusive)`)
      maxs <- as.numeric(df$`Max Qty (Exclusive)`)
      prices <- as.numeric(df$`Unit Price ($)`)
      
      if (any(is.na(mins)) || any(is.na(maxs)) || any(is.na(prices))) {
        return(list(valid = FALSE, msg = "Warning: Price break table contains missing or non-numeric values."))
      }
      if (any(mins < 0) || any(prices <= 0)) {
        return(list(valid = FALSE, msg = "Warning: Minimum quantities must be >= 0 and unit prices must be > 0."))
      }
      if (length(mins) > 1 && any(diff(mins) <= 0)) {
        return(list(valid = FALSE, msg = "Warning: Price break quantities are NOT in strictly increasing order! Ensure Min Qty increases from row to row."))
      }
      if (any(maxs <= mins)) {
        return(list(valid = FALSE, msg = "Warning: Each tier's Max Qty (Exclusive) must be strictly greater than its Min Qty."))
      }
      list(valid = TRUE, msg = NULL)
    })
    
    output$discount_warning_ui <- renderUI({
      chk <- tier_validation()
      if (!chk$valid) {
        div(
          style = "background-color: #fadbd8; color: #922b21; padding: 12px 15px; border-left: 4px solid #c0392b; margin-bottom: 15px;",
          strong(chk$msg)
        )
      }
    })
    
    disc_results <- reactive({
      input$calculate
      chk <- tier_validation()
      validate(need(chk$valid, chk$msg))
      validate(
        need(!is.na(input$demand) && input$demand > 0, "Demand rate must be strictly positive."),
        need(!is.na(input$lead_time) && input$lead_time >= 0, "Lead time cannot be negative."),
        need(!is.na(input$work_days) && input$work_days >= 1, "Working days per year must be >= 1."),
        need(!is.na(input$order_cost) && input$order_cost > 0, "Ordering cost K must be strictly positive.")
      )
      
      wd <- as.numeric(input$work_days)
      lambda_yr <- convert_rate_to_annual(as.numeric(input$demand), input$demand_unit, wd)
      tau_yr <- convert_time_to_years(as.numeric(input$lead_time), input$lt_unit, wd)
      K <- as.numeric(input$order_cost)
      
      df <- tiers_rv()
      n_t <- nrow(df)
      mins <- as.numeric(df$`Min Qty (Inclusive)`)
      maxs <- as.numeric(df$`Max Qty (Exclusive)`)
      prices <- as.numeric(df$`Unit Price ($)`)
      
      rows_eval <- lapply(seq_len(n_t), function(j) {
        c_j <- prices[j]
        h_j <- get_annual_holding_cost(input, c_j)
        eoq_j <- sqrt((2 * K * lambda_yr) / h_j)
        
        lo <- max(1, mins[j])
        hi <- maxs[j]
        is_realizable <- (eoq_j >= mins[j] - 1e-9) && (is.infinite(hi) || eoq_j < hi - 1e-9)
        
        if (is_realizable) {
          cand_exact <- eoq_j
          cand_round <- ceiling(eoq_j - 1e-9)
          if (!is.infinite(hi) && cand_round >= hi) {
            cand_round <- max(ceiling(mins[j]), floor(hi - 1e-9))
          }
          status_txt <- "Yes (EOQ in range)"
        } else if (eoq_j < mins[j]) {
          cand_exact <- lo
          cand_round <- ceiling(lo - 1e-9)
          status_txt <- "No (Bumped up to Min Qty)"
        } else {
          cand_exact <- max(lo, floor(hi - 1e-9))
          cand_round <- cand_exact
          status_txt <- "No (EOQ above Max Qty)"
        }
        
        calc_tc <- function(Q_v) {
          ord_c <- K * (lambda_yr / Q_v)
          hold_c <- h_j * (Q_v / 2)
          purch_c <- c_j * lambda_yr
          list(ord = ord_c, hold = hold_c, purch = purch_c, tot = ord_c + hold_c + purch_c)
        }
        
        tc_ex <- calc_tc(cand_exact)
        tc_rd <- calc_tc(cand_round)
        
        data.frame(
          Tier = df$Tier[j],
          `Price Range` = paste0("[", mins[j], ", ", ifelse(is.infinite(hi), "Inf", hi), ")"),
          `Unit Price ($)` = round(c_j, 2),
          `Holding Cost h ($)` = round(h_j, 4),
          `EOQ (Exact)` = round(eoq_j, 2),
          Realizable = status_txt,
          `Candidate Q (Exact)` = round(cand_exact, 2),
          `Candidate Q (Rounded)` = cand_round,
          `Total Cost Exact ($)` = round(tc_ex$tot, 2),
          `Annual Ordering ($)` = round(tc_rd$ord, 2),
          `Annual Holding ($)` = round(tc_rd$hold, 2),
          `Annual Purchase ($)` = round(tc_rd$purch, 2),
          `Total Annual Cost ($)` = round(tc_rd$tot, 2),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
      })
      
      eval_df <- do.call(rbind, rows_eval)
      best_idx <- which.min(eval_df$`Total Annual Cost ($)`)
      eval_df$Selected <- ifelse(seq_len(n_t) == best_idx, "OPTIMAL", "")
      
      Q_star <- eval_df$`Candidate Q (Rounded)`[best_idx]
      c_star <- eval_df$`Unit Price ($)`[best_idx]
      tot_star <- eval_df$`Total Annual Cost ($)`[best_idx]
      
      T_yr <- Q_star / lambda_yr
      T_weeks <- round(T_yr * 52, 2)
      T_days <- round(T_yr * wd, 2)
      orders_on_way <- floor(tau_yr / T_yr + 1e-9)
      R_star <- ceiling(max(0, lambda_yr * tau_yr - orders_on_way * Q_star) - 1e-9)
      
      list(
        eval_df = eval_df,
        best_idx = best_idx,
        Q_star = Q_star,
        c_star = c_star,
        tot_star = tot_star,
        R_star = R_star,
        T_weeks = T_weeks,
        T_days = T_days,
        lambda_yr = lambda_yr,
        K = K,
        mins = mins,
        maxs = maxs,
        prices = prices
      )
    })
    
    output$policy_summary_ui <- renderUI({
      res <- disc_results()
      req(res)
      summary_sentence <- paste0(
        "Order ", res$Q_star, " units at $", format(res$c_star, nsmall = 2),
        " per unit (", res$eval_df$Tier[res$best_idx], ") when stock drops to ", res$R_star,
        " units; this happens about every ", res$T_weeks, " weeks (", res$T_days,
        " working days) for a minimum total annual cost of $", format(res$tot_star, big.mark = ","), "."
      )
      div(
        style = "background-color: #eaf2f8; padding: 12px 15px; border-left: 4px solid #2980b9; margin-bottom: 15px;",
        h4("Optimal Quantity Discount Policy", style = "margin-top: 0;"),
        p(strong(summary_sentence), style = "margin-bottom: 0; font-size: 15px;")
      )
    })
    
    output$discountPlot <- renderPlot({
      res <- disc_results()
      req(res)
      finite_maxs <- res$maxs[is.finite(res$maxs)]
      q_upper <- max(c(res$Q_star * 1.6, finite_maxs * 1.3, 200))
      q_lower <- max(1, min(c(res$mins[res$mins > 0], res$Q_star * 0.25)))
      q_grid <- seq(q_lower, q_upper, length.out = 300)
      
      curve_list <- lapply(seq_along(res$prices), function(j) {
        c_j <- res$prices[j]
        h_j <- get_annual_holding_cost(input, c_j)
        tc_vec <- c_j * res$lambda_yr + res$K * (res$lambda_yr / q_grid) + h_j * (q_grid / 2)
        in_range <- (q_grid >= res$mins[j]) & (is.infinite(res$maxs[j]) | q_grid < res$maxs[j])
        lbl <- paste0(res$eval_df$Tier[j], " ($", format(c_j, nsmall = 2), ")")
        data.frame(
          Q = q_grid,
          TotalCost = tc_vec,
          ValidCost = ifelse(in_range, tc_vec, NA_real_),
          Tier = lbl,
          stringsAsFactors = FALSE
        )
      })
      plot_df <- do.call(rbind, curve_list)
      opt_pt <- data.frame(Q = res$Q_star, TotalCost = res$tot_star)
      
      ggplot(plot_df, aes(x = Q, color = Tier)) +
        geom_line(aes(y = TotalCost), linetype = "dashed", alpha = 0.45, linewidth = 0.8) +
        geom_line(aes(y = ValidCost), linewidth = 1.3, na.rm = TRUE) +
        geom_point(data = opt_pt, aes(x = Q, y = TotalCost), inherit.aes = FALSE, color = "#c0392b", size = 4.5, shape = 18) +
        annotate(
          "text", x = res$Q_star, y = res$tot_star,
          label = paste0("Optimal: Q* = ", res$Q_star, " ($", format(res$tot_star, big.mark = ","), ")"),
          vjust = -1.1, fontface = "bold", color = "#c0392b"
        ) +
        labs(
          title = "Total Annual Cost Curves by Price Tier (Solid = Realizable Range, Dashed = Out-of-Range)",
          x = "Order Quantity Q (Units)",
          y = "Total Annual Cost ($)"
        ) +
        theme_bw() +
        theme(legend.position = "top", plot.title = element_text(face = "bold", size = 11.5, hjust = 0.5))
    })
    
    output$discountResultsTable <- renderDT({
      res <- disc_results()
      req(res)
      datatable(res$eval_df, options = list(dom = "t", pageLength = 15, ordering = FALSE, scrollX = TRUE), rownames = FALSE) %>%
        formatStyle(
          "Selected",
          target = "row",
          backgroundColor = styleEqual("OPTIMAL", "#d4efdf"),
          fontWeight = styleEqual("OPTIMAL", "bold")
        )
    })
    
    attach_download_handlers(output, "quantity_discount_results", reactive({
      res <- disc_results()
      req(res)
      res$eval_df
    }))
  })
}

# ------------------------------------------------------------------------------
# 2. Sub-Module: Single Period (Newsvendor)
# ------------------------------------------------------------------------------
inv_newsvendor_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h5("Unit Economics ($)"),
      numericInput(ns("unit_cost"), "Unit purchase / production cost c ($)", value = 12, min = 0.01, step = 1),
      numericInput(ns("sell_price"), "Selling price p ($)", value = 25, min = 0.01, step = 1),
      numericInput(ns("salvage_val"), "Salvage value v ($)", value = 4, min = 0, step = 1),
      numericInput(ns("penalty_cost"), "Optional lost-customer penalty B ($)", value = 0, min = 0, step = 1),
      numericInput(ns("start_inv"), "Starting on-hand inventory u (units)", value = 0, min = 0, step = 5),
      hr(),
      h5("Single-Period Demand Distribution"),
      radioButtons(
        ns("dist_type"),
        "Demand distribution type:",
        choices = c(
          "Normal Distribution (Mean & Std. Dev.)" = "normal",
          "Discrete Demand Table (Edit or Upload)" = "discrete"
        )
      ),
      conditionalPanel(
        condition = "input.dist_type == 'normal'",
        ns = ns,
        numericInput(ns("norm_mean"), "Mean demand (mu)", value = 200, min = 0.01, step = 10),
        numericInput(ns("norm_sd"), "Standard deviation (sigma)", value = 40, min = 0.01, step = 5)
      ),
      conditionalPanel(
        condition = "input.dist_type == 'discrete'",
        ns = ns,
        fileInput(ns("disc_file"), "Optional: Upload discrete demand (.xlsx, .xls, or .csv)", accept = c(".xlsx", ".xls", ".csv")),
        numericInput(ns("n_outcomes"), "Number of demand outcomes", value = 5, min = 2, max = 30, step = 1),
        actionButton(ns("reset_disc"), "Reset Sample Discrete Table", class = "btn-default")
      ),
      br(),
      actionButton(ns("calculate"), "Solve Newsvendor Model", class = "btn-primary", style = "margin-top: 8px;"),
      hr(),
      h5("Download Policy Table"),
      downloadButton(ns("download_xlsx"), "Download Excel (.xlsx)"),
      br(), br(),
      downloadButton(ns("download_csv"), "Download CSV (.csv)")
    ),
    mainPanel(
      uiOutput(ns("nv_warning_ui")),
      conditionalPanel(
        condition = "input.dist_type == 'discrete'",
        ns = ns,
        h4("Discrete Demand Distribution Table (Double-click cells to edit)"),
        DTOutput(ns("discInputTable")),
        br()
      ),
      uiOutput(ns("policy_summary_ui")),
      plotOutput(ns("nvPlot"), height = "370px"),
      br(),
      h4("Newsvendor Policy & Expected Performance Summary"),
      DTOutput(ns("nvResultsTable")),
      conditionalPanel(
        condition = "input.dist_type == 'discrete'",
        ns = ns,
        br(),
        h4("Discrete Cumulative Probability & Critical Ratio Evaluation"),
        DTOutput(ns("discCdfTable"))
      )
    )
  )
}

inv_newsvendor_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    disc_rv <- reactiveVal(NULL)
    
    init_discrete <- function(k) {
      if (k == 5) {
        df <- data.frame(
          Demand = c(100, 150, 200, 250, 300),
          Probability = c(0.10, 0.25, 0.35, 0.20, 0.10),
          stringsAsFactors = FALSE
        )
      } else {
        dems <- seq(100, by = 50, length.out = k)
        probs <- round(rep(1 / k, k), 4)
        probs[1] <- round(1 - sum(probs[-1]), 4)
        df <- data.frame(Demand = dems, Probability = probs, stringsAsFactors = FALSE)
      }
      disc_rv(df)
    }
    
    observe({
      if (is.null(disc_rv())) init_discrete(5)
    })
    
    observeEvent(input$reset_disc, {
      req(input$n_outcomes)
      init_discrete(max(2, min(30, as.integer(input$n_outcomes))))
    })
    
    observeEvent(input$n_outcomes, {
      req(input$n_outcomes)
      k <- max(2, min(30, as.integer(input$n_outcomes)))
      if (!is.null(disc_rv()) && nrow(disc_rv()) != k) {
        init_discrete(k)
      }
    })
    
    observeEvent(input$disc_file, {
      df_up <- read_inv_file(input$disc_file)
      req(df_up)
      num_cols <- names(df_up)[sapply(df_up, is.numeric)]
      validate(need(length(num_cols) >= 2, "Uploaded file must contain two numeric columns: Demand and Probability (or Frequency)."))
      dems <- as.numeric(df_up[[num_cols[1]]])
      probs <- as.numeric(df_up[[num_cols[2]]])
      valid <- !is.na(dems) & !is.na(probs) & probs > 0
      dems <- dems[valid]
      probs <- probs[valid]
      validate(need(length(dems) >= 1, "At least one valid demand outcome with positive probability is required."))
      updateNumericInput(session, "n_outcomes", value = length(dems))
      disc_rv(data.frame(Demand = dems, Probability = probs, stringsAsFactors = FALSE))
    })
    
    output$discInputTable <- renderDT({
      df <- disc_rv()
      req(df)
      datatable(df, editable = list(target = "cell"), options = list(dom = "t", pageLength = 30, ordering = FALSE), rownames = FALSE)
    })
    
    observeEvent(input$discInputTable_cell_edit, {
      info <- input$discInputTable_cell_edit
      df <- disc_rv()
      req(df)
      r <- info$row
      c <- info$col + 1
      val <- suppressWarnings(as.numeric(info$value))
      if (!is.na(val) && val >= 0 && r >= 1 && r <= nrow(df) && c %in% c(1, 2)) {
        df[r, c] <- val
        disc_rv(df)
      }
    })
    
    econ_check <- reactive({
      c_v <- as.numeric(input$unit_cost)
      p_v <- as.numeric(input$sell_price)
      v_v <- as.numeric(input$salvage_val)
      b_v <- as.numeric(input$penalty_cost)
      u_v <- as.numeric(input$start_inv)
      
      if (any(is.na(c(c_v, p_v, v_v, b_v, u_v))) || c_v <= 0 || p_v < 0 || v_v < 0 || b_v < 0 || u_v < 0) {
        return(list(valid = FALSE, msg = "Warning: Costs, prices, salvage value, and starting inventory must be non-negative (with unit cost > 0)."))
      }
      cu <- p_v - c_v + b_v
      co <- c_v - v_v
      if (cu <= 0 || co <= 0) {
        return(list(
          valid = FALSE,
          msg = paste0(
            "Warning: Underage cost c_u = p - c + B (", round(cu, 2), ") and overage cost c_o = c - v (", round(co, 2),
            ") must both be strictly positive (requires v < c < p + B)."
          )
        ))
      }
      list(valid = TRUE, msg = NULL, cu = cu, co = co)
    })
    
    output$nv_warning_ui <- renderUI({
      chk <- econ_check()
      if (!chk$valid) {
        div(
          style = "background-color: #fadbd8; color: #922b21; padding: 12px 15px; border-left: 4px solid #c0392b; margin-bottom: 15px;",
          strong(chk$msg)
        )
      }
    })
    
    nv_results <- reactive({
      input$calculate
      chk <- econ_check()
      validate(need(chk$valid, chk$msg))
      
      c_v <- as.numeric(input$unit_cost)
      p_v <- as.numeric(input$sell_price)
      v_v <- as.numeric(input$salvage_val)
      b_v <- as.numeric(input$penalty_cost)
      u_v <- as.numeric(input$start_inv)
      
      cu <- chk$cu
      co <- chk$co
      cr <- cu / (cu + co)
      
      if (input$dist_type == "normal") {
        validate(
          need(!is.na(input$norm_mean) && input$norm_mean > 0, "Mean demand must be strictly positive."),
          need(!is.na(input$norm_sd) && input$norm_sd > 0, "Standard deviation must be strictly positive.")
        )
        mu <- as.numeric(input$norm_mean)
        sd <- as.numeric(input$norm_sd)
        z_star <- stats::qnorm(cr)
        Q_exact <- max(0, mu + z_star * sd)
        Q_round <- ceiling(Q_exact - 1e-9)
        order_qty <- max(0, Q_round - ceiling(u_v - 1e-9))
        
        z_rd <- (Q_round - mu) / sd
        loss_z <- stats::dnorm(z_rd) - z_rd * (1 - stats::pnorm(z_rd))
        exp_lost <- sd * loss_z
        exp_leftover <- (Q_round - mu) + exp_lost
        exp_sales <- mu - exp_lost
        exp_profit <- p_v * exp_sales + v_v * exp_leftover - c_v * Q_round - b_v * exp_lost
        exp_mismatch <- cu * exp_lost + co * exp_leftover
        
        summary_tbl <- data.frame(
          Metric = c(
            "Underage Cost c_u = p - c + B ($/unit)",
            "Overage Cost c_o = c - v ($/unit)",
            "Critical Ratio CR = c_u / (c_u + c_o)",
            "Standard Normal z-value (z*)",
            "Optimal Order-Up-To Level Q* (Exact)",
            "Optimal Order-Up-To Level Q* (Rounded Up)",
            "Starting On-Hand Inventory u (units)",
            "Recommended Order Quantity max(0, Q* - u)",
            "Expected Sales (units)",
            "Expected Leftover Inventory (units)",
            "Expected Lost Sales (units)",
            "Expected Overage + Underage Cost ($)",
            "Expected Net Profit ($)"
          ),
          Value = c(
            round(cu, 4), round(co, 4), round(cr, 4), round(z_star, 4),
            round(Q_exact, 2), Q_round, u_v, order_qty,
            round(exp_sales, 2), round(exp_leftover, 2), round(exp_lost, 2),
            round(exp_mismatch, 2), round(exp_profit, 2)
          ),
          check.names = FALSE
        )
        
        list(
          mode = "normal",
          cu = round(cu, 2), co = round(co, 2), cr = round(cr, 4),
          Q_exact = round(Q_exact, 2), Q_round = Q_round,
          u_v = u_v, order_qty = order_qty,
          exp_profit = round(exp_profit, 2),
          exp_mismatch = round(exp_mismatch, 2),
          mu = mu, sd = sd,
          summary_tbl = summary_tbl,
          disc_cdf = NULL
        )
      } else {
        df <- disc_rv()
        req(df)
        dems <- as.numeric(df$Demand)
        probs <- as.numeric(df$Probability)
        validate(
          need(all(!is.na(dems)) && all(!is.na(probs)), "Discrete demand table contains missing values."),
          need(all(dems >= 0) && all(probs >= 0) && sum(probs) > 0, "Demands must be >= 0 and probabilities must sum to > 0.")
        )
        
        ord <- order(dems)
        dems <- dems[ord]
        probs <- probs[ord] / sum(probs)
        cdf_vals <- cumsum(probs)
        
        hit_idx <- which(cdf_vals >= cr - 1e-9)[1]
        if (is.na(hit_idx)) hit_idx <- length(dems)
        Q_exact <- dems[hit_idx]
        Q_round <- ceiling(Q_exact - 1e-9)
        order_qty <- max(0, Q_round - ceiling(u_v - 1e-9))
        
        sales_vec <- pmin(Q_round, dems)
        left_vec <- pmax(0, Q_round - dems)
        lost_vec <- pmax(0, dems - Q_round)
        
        exp_sales <- sum(probs * sales_vec)
        exp_leftover <- sum(probs * left_vec)
        exp_lost <- sum(probs * lost_vec)
        exp_profit <- p_v * exp_sales + v_v * exp_leftover - c_v * Q_round - b_v * exp_lost
        exp_mismatch <- cu * exp_lost + co * exp_leftover
        
        disc_cdf_df <- data.frame(
          Demand = dems,
          Probability = round(probs, 4),
          `Cumulative Prob F(D)` = round(cdf_vals, 4),
          `Critical Ratio` = round(cr, 4),
          Selected = ifelse(seq_along(dems) == hit_idx, "Optimal Q*", ""),
          check.names = FALSE
        )
        
        summary_tbl <- data.frame(
          Metric = c(
            "Underage Cost c_u = p - c + B ($/unit)",
            "Overage Cost c_o = c - v ($/unit)",
            "Critical Ratio CR = c_u / (c_u + c_o)",
            "Optimal Order-Up-To Level Q* (Exact)",
            "Optimal Order-Up-To Level Q* (Rounded Up)",
            "Starting On-Hand Inventory u (units)",
            "Recommended Order Quantity max(0, Q* - u)",
            "Expected Sales (units)",
            "Expected Leftover Inventory (units)",
            "Expected Lost Sales (units)",
            "Expected Overage + Underage Cost ($)",
            "Expected Net Profit ($)"
          ),
          Value = c(
            round(cu, 4), round(co, 4), round(cr, 4),
            round(Q_exact, 2), Q_round, u_v, order_qty,
            round(exp_sales, 2), round(exp_leftover, 2), round(exp_lost, 2),
            round(exp_mismatch, 2), round(exp_profit, 2)
          ),
          check.names = FALSE
        )
        
        list(
          mode = "discrete",
          cu = round(cu, 2), co = round(co, 2), cr = round(cr, 4),
          Q_exact = round(Q_exact, 2), Q_round = Q_round,
          u_v = u_v, order_qty = order_qty,
          exp_profit = round(exp_profit, 2),
          exp_mismatch = round(exp_mismatch, 2),
          summary_tbl = summary_tbl,
          disc_cdf = disc_cdf_df
        )
      }
    })
    
    output$policy_summary_ui <- renderUI({
      res <- nv_results()
      req(res)
      inv_txt <- if (res$u_v > 0) {
        paste0(" (place a new order for ", res$order_qty, " units given ", res$u_v, " units already on hand)")
      } else {
        paste0(" (order ", res$order_qty, " units)")
      }
      summary_sentence <- paste0(
        "Stock up to ", res$Q_round, " units", inv_txt, " at a critical ratio of ", res$cr,
        " (c_u = $", res$cu, ", c_o = $", res$co, "), yielding an expected profit of $",
        format(res$exp_profit, big.mark = ","), " and an expected mismatch cost of $",
        format(res$exp_mismatch, big.mark = ","), "."
      )
      div(
        style = "background-color: #eaf2f8; padding: 12px 15px; border-left: 4px solid #2980b9; margin-bottom: 15px;",
        h4("Recommended Single-Period Policy", style = "margin-top: 0;"),
        p(strong(summary_sentence), style = "margin-bottom: 0; font-size: 15px;")
      )
    })
    
    output$nvPlot <- renderPlot({
      res <- nv_results()
      req(res)
      if (res$mode == "normal") {
        x_min <- max(0, res$mu - 3.8 * res$sd)
        x_max <- res$mu + 3.8 * res$sd
        x_grid <- seq(x_min, x_max, length.out = 300)
        dens <- stats::dnorm(x_grid, mean = res$mu, sd = res$sd)
        df_p <- data.frame(Demand = x_grid, Density = dens)
        df_shade <- df_p[df_p$Demand <= res$Q_round, , drop = FALSE]
        
        ggplot(df_p, aes(x = Demand, y = Density)) +
          geom_area(data = df_shade, fill = "#2980b9", alpha = 0.28) +
          geom_line(color = "#2c3e50", linewidth = 1) +
          geom_vline(xintercept = res$mu, linetype = "dashed", color = "#7f8c8d", linewidth = 0.8) +
          geom_vline(xintercept = res$Q_round, color = "#c0392b", linewidth = 1.1) +
          annotate(
            "text", x = res$Q_round, y = max(dens) * 0.9,
            label = paste0("Q* = ", res$Q_round, " (CR = ", res$cr, ")"),
            hjust = -0.08, color = "#c0392b", fontface = "bold"
          ) +
          labs(
            title = paste0("Normal Demand Distribution & Newsvendor Stocking Level (Q* = ", res$Q_round, ")"),
            x = "Period Demand (Units)",
            y = "Probability Density"
          ) +
          theme_bw() +
          theme(plot.title = element_text(face = "bold", size = 12, hjust = 0.5))
      } else {
        cdf_df <- res$disc_cdf
        ggplot(cdf_df, aes(x = factor(Demand), y = `Cumulative Prob F(D)`)) +
          geom_col(aes(fill = Selected == "Optimal Q*"), width = 0.55, alpha = 0.85) +
          geom_hline(yintercept = res$cr, linetype = "dashed", color = "#c0392b", linewidth = 1) +
          scale_fill_manual(values = c("FALSE" = "#3498db", "TRUE" = "#27ae60"), guide = "none") +
          annotate(
            "text", x = 1, y = res$cr,
            label = paste0("Critical Ratio CR = ", res$cr),
            vjust = -0.6, hjust = 0, color = "#c0392b", fontface = "bold"
          ) +
          ylim(0, 1.08) +
          labs(
            title = paste0("Discrete Cumulative Probability F(D) vs. Critical Ratio (Optimal Q* = ", res$Q_round, ")"),
            x = "Demand Outcome (Units)",
            y = "Cumulative Probability F(D)"
          ) +
          theme_bw() +
          theme(plot.title = element_text(face = "bold", size = 12, hjust = 0.5))
      }
    })
    
    output$nvResultsTable <- renderDT({
      res <- nv_results()
      req(res)
      datatable(res$summary_tbl, options = list(dom = "t", pageLength = 20, ordering = FALSE), rownames = FALSE) %>%
        formatStyle(
          "Metric",
          target = "row",
          fontWeight = styleEqual(
            c("Critical Ratio CR = c_u / (c_u + c_o)", "Optimal Order-Up-To Level Q* (Rounded Up)", "Recommended Order Quantity max(0, Q* - u)", "Expected Net Profit ($)"),
            rep("bold", 4)
          ),
          backgroundColor = styleEqual(
            c("Optimal Order-Up-To Level Q* (Rounded Up)", "Recommended Order Quantity max(0, Q* - u)", "Expected Net Profit ($)"),
            c("#d4efdf", "#fcf3cf", "#eaf2f8")
          )
        )
    })
    
    output$discCdfTable <- renderDT({
      res <- nv_results()
      req(res, res$disc_cdf)
      datatable(res$disc_cdf, options = list(dom = "t", pageLength = 30, ordering = FALSE), rownames = FALSE) %>%
        formatStyle("Selected", target = "row", backgroundColor = styleEqual("Optimal Q*", "#d4efdf"), fontWeight = styleEqual("Optimal Q*", "bold"))
    })
    
    attach_download_handlers(output, "newsvendor_policy_table", reactive({
      res <- nv_results()
      req(res)
      res$summary_tbl
    }))
  })
}