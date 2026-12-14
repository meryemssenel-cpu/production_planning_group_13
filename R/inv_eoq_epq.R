# ==============================================================================
# Inventory Planning:
# 1. EOQ and Reorder Point Module (including Lead Time > Cycle Time)
# 2. Production Lot Size (EPQ) Module
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. Sub-Module: EOQ and Reorder Point
# ------------------------------------------------------------------------------
inv_eoq_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      fileInput(
        ns("file1"),
        "Optional: Upload item data (.xlsx, .xls, or .csv)",
        accept = c(".xlsx", ".xls", ".csv")
      ),
      uiOutput(ns("item_picker_ui")),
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
      h5("Cost Parameters ($)"),
      numericInput(ns("order_cost"), "Ordering cost per order K ($)", value = 50, min = 0.01, step = 5),
      numericInput(ns("unit_cost"), "Unit purchase cost c ($)", value = 20, min = 0, step = 1),
      inv_holding_ui(ns),
      actionButton(ns("calculate"), "Compute EOQ & Reorder Point", class = "btn-primary", style = "margin-top: 10px;"),
      hr(),
      h5("Download Policy Table"),
      downloadButton(ns("download_xlsx"), "Download Excel (.xlsx)"),
      br(), br(),
      downloadButton(ns("download_csv"), "Download CSV (.csv)")
    ),
    mainPanel(
      uiOutput(ns("policy_summary_ui")),
      plotOutput(ns("invPlot"), height = "370px"),
      br(),
      h4("EOQ & Reorder Point Policy Comparison (Exact vs. Rounded-Up Whole Units)"),
      DTOutput(ns("policyTable"))
    )
  )
}

inv_eoq_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    uploaded_df <- reactive({
      if (is.null(input$file1)) return(NULL)
      read_inv_file(input$file1)
    })
    
    output$item_picker_ui <- renderUI({
      df <- uploaded_df()
      if (is.null(df)) return(NULL)
      label_col <- names(df)[1]
      choices_vec <- setNames(seq_len(nrow(df)), as.character(df[[label_col]]))
      selectInput(ns("selected_row"), "Select item from uploaded file:", choices = choices_vec)
    })
    
    observeEvent(input$selected_row, {
      df <- uploaded_df()
      req(df, input$selected_row)
      r <- as.integer(input$selected_row)
      if (is.na(r) || r < 1 || r > nrow(df)) return()
      
      row_dat <- df[r, , drop = FALSE]
      nms <- tolower(names(row_dat))
      
      find_val <- function(patterns) {
        idx <- which(sapply(nms, function(nm) any(sapply(patterns, function(p) grepl(p, nm)))))
        if (length(idx) > 0) suppressWarnings(as.numeric(row_dat[[idx[1]]])) else NA_real_
      }
      
      d_v <- find_val(c("demand", "lambda"))
      lt_v <- find_val(c("lead", "tau"))
      k_v <- find_val(c("order_cost", "setup", "k"))
      c_v <- find_val(c("unit_cost", "price", "cost"))
      h_v <- find_val(c("holding", "^h$"))
      wd_v <- find_val(c("working_days", "days_per_year"))
      
      if (!is.na(d_v) && d_v > 0) updateNumericInput(session, "demand", value = d_v)
      if (!is.na(lt_v) && lt_v >= 0) updateNumericInput(session, "lead_time", value = lt_v)
      if (!is.na(k_v) && k_v > 0) updateNumericInput(session, "order_cost", value = k_v)
      if (!is.na(c_v) && c_v >= 0) updateNumericInput(session, "unit_cost", value = c_v)
      if (!is.na(wd_v) && wd_v >= 1) updateNumericInput(session, "work_days", value = wd_v)
      if (!is.na(h_v) && h_v > 0) {
        updateRadioButtons(session, "h_mode", selected = "direct")
        updateNumericInput(session, "h_direct", value = h_v)
      }
    })
    
    eoq_results <- reactive({
      input$calculate
      validate(
        need(!is.na(input$demand) && input$demand > 0, "Demand rate must be strictly greater than 0."),
        need(!is.na(input$lead_time) && input$lead_time >= 0, "Lead time cannot be negative."),
        need(!is.na(input$work_days) && input$work_days >= 1, "Working days per year must be at least 1."),
        need(!is.na(input$order_cost) && input$order_cost > 0, "Ordering cost K must be strictly greater than 0."),
        need(!is.na(input$unit_cost) && input$unit_cost >= 0, "Unit purchase cost c cannot be negative.")
      )
      
      wd <- as.numeric(input$work_days)
      lambda_yr <- convert_rate_to_annual(as.numeric(input$demand), input$demand_unit, wd)
      tau_yr <- convert_time_to_years(as.numeric(input$lead_time), input$lt_unit, wd)
      K <- as.numeric(input$order_cost)
      c_unit <- as.numeric(input$unit_cost)
      h <- get_annual_holding_cost(input, c_unit)
      
      Q_exact <- sqrt((2 * K * lambda_yr) / h)
      Q_round <- ceiling(Q_exact - 1e-9)
      
      calc_metrics <- function(Q_val, is_rounded) {
        n_orders <- lambda_yr / Q_val
        T_yr <- Q_val / lambda_yr
        T_days <- T_yr * wd
        T_weeks <- T_yr * 52
        
        lt_demand_raw <- lambda_yr * tau_yr
        orders_on_way <- floor(tau_yr / T_yr + 1e-9)
        R_eff_raw <- max(0, lt_demand_raw - orders_on_way * Q_val)
        
        if (is_rounded) {
          R_disp <- ceiling(R_eff_raw - 1e-9)
          lt_dem_disp <- ceiling(lt_demand_raw - 1e-9)
        } else {
          R_disp <- round(R_eff_raw, 2)
          lt_dem_disp <- round(lt_demand_raw, 2)
        }
        
        ann_ord_cost <- K * n_orders
        ann_hold_cost <- h * (Q_val / 2)
        ann_rel_cost <- ann_ord_cost + ann_hold_cost
        ann_purch_cost <- c_unit * lambda_yr
        ann_tot_cost <- ann_rel_cost + ann_purch_cost
        
        list(
          Q = if (is_rounded) Q_val else round(Q_val, 2),
          n_orders = round(n_orders, 2),
          T_yr = T_yr,
          T_days = round(T_days, 2),
          T_weeks = round(T_weeks, 2),
          lt_demand = lt_dem_disp,
          orders_on_way = orders_on_way,
          R = R_disp,
          ann_ord = round(ann_ord_cost, 2),
          ann_hold = round(ann_hold_cost, 2),
          ann_rel = round(ann_rel_cost, 2),
          ann_purch = round(ann_purch_cost, 2),
          ann_tot = round(ann_tot_cost, 2)
        )
      }
      
      ex <- calc_metrics(Q_exact, FALSE)
      rd <- calc_metrics(Q_round, TRUE)
      
      policy_df <- data.frame(
        Metric = c(
          "Annual Demand (units/year)",
          "Annual Holding Cost h ($/unit-year)",
          "Order Quantity Q (units)",
          "Number of Orders per Year",
          "Cycle Time Between Orders (working days)",
          "Cycle Time Between Orders (weeks)",
          "Total Lead-Time Demand (lambda x tau)",
          "Orders Already on the Way (m = floor(tau / T))",
          "Reorder Point R (on-hand trigger, units)",
          "Annual Ordering Cost ($)",
          "Annual Holding Cost ($)",
          "Annual Relevant Cost (Ordering + Holding) ($)",
          "Annual Purchase Cost ($)",
          "Total Annual Cost ($)"
        ),
        `Exact Solution` = c(
          round(lambda_yr, 2), round(h, 4),
          ex$Q, ex$n_orders, ex$T_days, ex$T_weeks,
          ex$lt_demand, ex$orders_on_way, ex$R,
          ex$ann_ord, ex$ann_hold, ex$ann_rel, ex$ann_purch, ex$ann_tot
        ),
        `Rounded-Up Whole-Unit Policy` = c(
          round(lambda_yr, 2), round(h, 4),
          rd$Q, rd$n_orders, rd$T_days, rd$T_weeks,
          rd$lt_demand, rd$orders_on_way, rd$R,
          rd$ann_ord, rd$ann_hold, rd$ann_rel, rd$ann_purch, rd$ann_tot
        ),
        check.names = FALSE
      )
      
      list(
        lambda_yr = lambda_yr,
        tau_yr = tau_yr,
        wd = wd,
        ex = ex,
        rd = rd,
        policy_df = policy_df
      )
    })
    
    output$policy_summary_ui <- renderUI({
      res <- eoq_results()
      req(res)
      rd <- res$rd
      on_way_txt <- if (rd$orders_on_way > 0) {
        paste0(" (with ", rd$orders_on_way, " order(s) already on the way)")
      } else {
        ""
      }
      summary_sentence <- paste0(
        "Order ", rd$Q, " units when on-hand stock falls to ", rd$R, " units", on_way_txt,
        "; this happens about every ", rd$T_weeks, " weeks (", rd$T_days,
        " working days) and costs $", format(rd$ann_rel, big.mark = ","),
        " per year in ordering and holding ($", format(rd$ann_tot, big.mark = ","), " including purchase cost)."
      )
      div(
        style = "background-color: #eaf2f8; padding: 12px 15px; border-left: 4px solid #2980b9; margin-bottom: 15px;",
        h4("Recommended Inventory Policy", style = "margin-top: 0;"),
        p(strong(summary_sentence), style = "margin-bottom: 0; font-size: 15px;")
      )
    })
    
    output$invPlot <- renderPlot({
      res <- eoq_results()
      req(res)
      rd <- res$rd
      Q <- rd$Q
      T_days <- rd$T_days
      R <- rd$R
      n_cycles <- 3
      
      pts <- list()
      for (k in 0:(n_cycles - 1)) {
        t0 <- k * T_days
        t1 <- (k + 1) * T_days
        pts[[length(pts) + 1]] <- data.frame(Day = t0, Inventory = Q)
        pts[[length(pts) + 1]] <- data.frame(Day = t1, Inventory = 0)
      }
      pts[[length(pts) + 1]] <- data.frame(Day = n_cycles * T_days, Inventory = Q)
      plot_df <- do.call(rbind, pts)
      
      p <- ggplot(plot_df, aes(x = Day, y = Inventory)) +
        geom_line(color = "#2980b9", linewidth = 1.1) +
        geom_hline(yintercept = Q / 2, linetype = "dotted", color = "#7f8c8d", linewidth = 0.8) +
        annotate("text", x = n_cycles * T_days * 0.96, y = Q / 2, label = paste0("Avg Inv = ", round(Q / 2, 1)), vjust = -0.6, color = "#555555") +
        labs(
          title = paste0("EOQ On-Hand Inventory Trajectory (Q = ", Q, " units, Cycle = ", T_days, " working days)"),
          x = "Time (Working Days)",
          y = "On-Hand Inventory (Units)"
        ) +
        theme_bw() +
        theme(plot.title = element_text(face = "bold", size = 12, hjust = 0.5))
      
      if (R > 0 && R <= Q) {
        p <- p +
          geom_hline(yintercept = R, linetype = "dashed", color = "#c0392b", linewidth = 0.9) +
          annotate("text", x = n_cycles * T_days * 0.15, y = R, label = paste0("Reorder Point R = ", R), vjust = -0.6, color = "#c0392b", fontface = "bold")
      }
      p
    })
    
    output$policyTable <- renderDT({
      res <- eoq_results()
      req(res)
      datatable(res$policy_df, options = list(dom = "t", pageLength = 20, ordering = FALSE), rownames = FALSE) %>%
        formatStyle(
          "Metric",
          target = "row",
          fontWeight = styleEqual(
            c("Order Quantity Q (units)", "Reorder Point R (on-hand trigger, units)", "Annual Relevant Cost (Ordering + Holding) ($)", "Total Annual Cost ($)"),
            rep("bold", 4)
          ),
          backgroundColor = styleEqual(
            c("Order Quantity Q (units)", "Reorder Point R (on-hand trigger, units)", "Annual Relevant Cost (Ordering + Holding) ($)"),
            c("#d4efdf", "#fcf3cf", "#eaf2f8")
          )
        )
    })
    
    attach_download_handlers(output, "eoq_policy_table", reactive({
      res <- eoq_results()
      req(res)
      res$policy_df
    }))
  })
}

# ------------------------------------------------------------------------------
# 2. Sub-Module: Production Lot Size (EPQ)
# ------------------------------------------------------------------------------
inv_epq_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      fileInput(
        ns("file1"),
        "Optional: Upload item data (.xlsx, .xls, or .csv)",
        accept = c(".xlsx", ".xls", ".csv")
      ),
      uiOutput(ns("item_picker_ui")),
      hr(),
      h5("Demand, Production Rate & Lead Time"),
      fluidRow(
        column(6, numericInput(ns("demand"), "Demand rate (lambda)", value = 20, min = 0.0001, step = 1)),
        column(6, selectInput(ns("demand_unit"), "Demand time unit", choices = c("day", "week", "month", "year"), selected = "day"))
      ),
      fluidRow(
        column(6, numericInput(ns("prod_rate"), "Production rate (P)", value = 50, min = 0.0001, step = 1)),
        column(6, selectInput(ns("prod_unit"), "Production time unit", choices = c("day", "week", "month", "year"), selected = "day"))
      ),
      fluidRow(
        column(6, numericInput(ns("lead_time"), "Lead time (tau)", value = 2, min = 0, step = 1)),
        column(6, selectInput(ns("lt_unit"), "Lead time unit", choices = c("day", "week", "month", "year"), selected = "day"))
      ),
      numericInput(ns("work_days"), "Working days per year", value = 250, min = 1, max = 366, step = 5),
      hr(),
      h5("Cost Parameters ($)"),
      numericInput(ns("setup_cost"), "Setup cost per run K ($)", value = 100, min = 0.01, step = 5),
      numericInput(ns("unit_cost"), "Unit production cost c ($)", value = 15, min = 0, step = 1),
      inv_holding_ui(ns),
      actionButton(ns("calculate"), "Compute Production Lot Size (EPQ)", class = "btn-primary", style = "margin-top: 10px;"),
      hr(),
      h5("Download Policy Table"),
      downloadButton(ns("download_xlsx"), "Download Excel (.xlsx)"),
      br(), br(),
      downloadButton(ns("download_csv"), "Download CSV (.csv)")
    ),
    mainPanel(
      uiOutput(ns("epq_warning_ui")),
      uiOutput(ns("policy_summary_ui")),
      plotOutput(ns("epqPlot"), height = "370px"),
      br(),
      h4("EPQ Policy Results (Exact vs. Rounded-Up Whole Units)"),
      DTOutput(ns("policyTable"))
    )
  )
}

inv_epq_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    uploaded_df <- reactive({
      if (is.null(input$file1)) return(NULL)
      read_inv_file(input$file1)
    })
    
    output$item_picker_ui <- renderUI({
      df <- uploaded_df()
      if (is.null(df)) return(NULL)
      label_col <- names(df)[1]
      choices_vec <- setNames(seq_len(nrow(df)), as.character(df[[label_col]]))
      selectInput(ns("selected_row"), "Select item from uploaded file:", choices = choices_vec)
    })
    
    observeEvent(input$selected_row, {
      df <- uploaded_df()
      req(df, input$selected_row)
      r <- as.integer(input$selected_row)
      if (is.na(r) || r < 1 || r > nrow(df)) return()
      
      row_dat <- df[r, , drop = FALSE]
      nms <- tolower(names(row_dat))
      find_val <- function(patterns) {
        idx <- which(sapply(nms, function(nm) any(sapply(patterns, function(p) grepl(p, nm)))))
        if (length(idx) > 0) suppressWarnings(as.numeric(row_dat[[idx[1]]])) else NA_real_
      }
      
      d_v <- find_val(c("demand", "lambda"))
      p_v <- find_val(c("prod", "^p$"))
      lt_v <- find_val(c("lead", "tau"))
      k_v <- find_val(c("setup", "order_cost", "k"))
      c_v <- find_val(c("unit_cost", "cost"))
      h_v <- find_val(c("holding", "^h$"))
      
      if (!is.na(d_v) && d_v > 0) updateNumericInput(session, "demand", value = d_v)
      if (!is.na(p_v) && p_v > 0) updateNumericInput(session, "prod_rate", value = p_v)
      if (!is.na(lt_v) && lt_v >= 0) updateNumericInput(session, "lead_time", value = lt_v)
      if (!is.na(k_v) && k_v > 0) updateNumericInput(session, "setup_cost", value = k_v)
      if (!is.na(c_v) && c_v >= 0) updateNumericInput(session, "unit_cost", value = c_v)
      if (!is.na(h_v) && h_v > 0) {
        updateRadioButtons(session, "h_mode", selected = "direct")
        updateNumericInput(session, "h_direct", value = h_v)
      }
    })
    
    rate_check <- reactive({
      wd <- as.numeric(input$work_days)
      d <- as.numeric(input$demand)
      p <- as.numeric(input$prod_rate)
      if (is.na(wd) || wd < 1 || is.na(d) || is.na(p) || d <= 0 || p <= 0) {
        return(list(valid = FALSE, msg = "Demand rate, production rate, and working days must be positive numbers."))
      }
      lam_yr <- convert_rate_to_annual(d, input$demand_unit, wd)
      p_yr <- convert_rate_to_annual(p, input$prod_unit, wd)
      if (p_yr <= lam_yr) {
        return(list(
          valid = FALSE,
          msg = paste0(
            "Warning: Production rate P (", round(p_yr, 2), " units/year) must be strictly greater than demand rate lambda (",
            round(lam_yr, 2), " units/year). If P <= lambda, inventory never accumulates."
          )
        ))
      }
      list(valid = TRUE, msg = NULL, lam_yr = lam_yr, p_yr = p_yr)
    })
    
    output$epq_warning_ui <- renderUI({
      chk <- rate_check()
      if (!chk$valid) {
        div(
          style = "background-color: #fadbd8; color: #922b21; padding: 12px 15px; border-left: 4px solid #c0392b; margin-bottom: 15px;",
          strong(chk$msg)
        )
      }
    })
    
    epq_results <- reactive({
      input$calculate
      chk <- rate_check()
      validate(need(chk$valid, chk$msg))
      validate(
        need(!is.na(input$lead_time) && input$lead_time >= 0, "Lead time cannot be negative."),
        need(!is.na(input$setup_cost) && input$setup_cost > 0, "Setup cost K must be strictly greater than 0."),
        need(!is.na(input$unit_cost) && input$unit_cost >= 0, "Unit production cost c cannot be negative.")
      )
      
      wd <- as.numeric(input$work_days)
      lambda_yr <- chk$lam_yr
      P_yr <- chk$p_yr
      tau_yr <- convert_time_to_years(as.numeric(input$lead_time), input$lt_unit, wd)
      K <- as.numeric(input$setup_cost)
      c_unit <- as.numeric(input$unit_cost)
      h <- get_annual_holding_cost(input, c_unit)
      
      factor_epq <- 1 - (lambda_yr / P_yr)
      Q_exact <- sqrt((2 * K * lambda_yr) / (h * factor_epq))
      Q_round <- ceiling(Q_exact - 1e-9)
      
      calc_epq_metrics <- function(Q_val, is_rounded) {
        n_runs <- lambda_yr / Q_val
        T_yr <- Q_val / lambda_yr
        uptime_yr <- Q_val / P_yr
        downtime_yr <- T_yr - uptime_yr
        
        T_days <- T_yr * wd
        T_weeks <- T_yr * 52
        up_days <- uptime_yr * wd
        down_days <- downtime_yr * wd
        
        I_max <- Q_val * factor_epq
        ann_setup <- K * n_runs
        ann_hold <- h * (I_max / 2)
        ann_rel <- ann_setup + ann_hold
        ann_prod <- c_unit * lambda_yr
        ann_tot <- ann_rel + ann_prod
        
        lt_dem <- lambda_yr * tau_yr
        orders_on_way <- floor(tau_yr / T_yr + 1e-9)
        R_raw <- max(0, lt_dem - orders_on_way * Q_val)
        R_val <- if (is_rounded) ceiling(R_raw - 1e-9) else round(R_raw, 2)
        
        list(
          Q = if (is_rounded) Q_val else round(Q_val, 2),
          n_runs = round(n_runs, 2),
          T_days = round(T_days, 2),
          T_weeks = round(T_weeks, 2),
          up_days = round(up_days, 2),
          down_days = round(down_days, 2),
          I_max = round(I_max, 2),
          R = R_val,
          ann_setup = round(ann_setup, 2),
          ann_hold = round(ann_hold, 2),
          ann_rel = round(ann_rel, 2),
          ann_prod = round(ann_prod, 2),
          ann_tot = round(ann_tot, 2)
        )
      }
      
      ex <- calc_epq_metrics(Q_exact, FALSE)
      rd <- calc_epq_metrics(Q_round, TRUE)
      
      policy_df <- data.frame(
        Metric = c(
          "Annual Demand lambda (units/year)",
          "Annual Production Rate P (units/year)",
          "Production Lot Size Q (units)",
          "Production Runs per Year",
          "Uptime per Cycle (working days)",
          "Downtime per Cycle (working days)",
          "Total Cycle Time T (working days)",
          "Total Cycle Time T (weeks)",
          "Maximum Inventory Level I_max (units)",
          "Reorder Point R (units)",
          "Annual Setup Cost ($)",
          "Annual Holding Cost ($)",
          "Annual Relevant Cost (Setup + Holding) ($)",
          "Annual Production Cost ($)",
          "Total Annual Cost ($)"
        ),
        `Exact Solution` = c(
          round(lambda_yr, 2), round(P_yr, 2),
          ex$Q, ex$n_runs, ex$up_days, ex$down_days, ex$T_days, ex$T_weeks,
          ex$I_max, ex$R, ex$ann_setup, ex$ann_hold, ex$ann_rel, ex$ann_prod, ex$ann_tot
        ),
        `Rounded-Up Whole-Unit Policy` = c(
          round(lambda_yr, 2), round(P_yr, 2),
          rd$Q, rd$n_runs, rd$up_days, rd$down_days, rd$T_days, rd$T_weeks,
          rd$I_max, rd$R, rd$ann_setup, rd$ann_hold, rd$ann_rel, rd$ann_prod, rd$ann_tot
        ),
        check.names = FALSE
      )
      
      list(ex = ex, rd = rd, policy_df = policy_df)
    })
    
    output$policy_summary_ui <- renderUI({
      res <- epq_results()
      req(res)
      rd <- res$rd
      summary_sentence <- paste0(
        "Produce a batch of ", rd$Q, " units when stock drops to ", rd$R, " units (running ",
        rd$up_days, " days uptime and ", rd$down_days, " days downtime per ", rd$T_weeks,
        "-week cycle), reaching a maximum inventory of ", rd$I_max, " units at an annual setup and holding cost of $",
        format(rd$ann_rel, big.mark = ","), "."
      )
      div(
        style = "background-color: #eaf2f8; padding: 12px 15px; border-left: 4px solid #2980b9; margin-bottom: 15px;",
        h4("Recommended Production Policy", style = "margin-top: 0;"),
        p(strong(summary_sentence), style = "margin-bottom: 0; font-size: 15px;")
      )
    })
    
    output$epqPlot <- renderPlot({
      res <- epq_results()
      req(res)
      rd <- res$rd
      T_days <- rd$T_days
      up_days <- rd$up_days
      I_max <- rd$I_max
      n_cycles <- 3
      
      pts <- list()
      for (k in 0:(n_cycles - 1)) {
        t0 <- k * T_days
        t_peak <- t0 + up_days
        t_end <- (k + 1) * T_days
        pts[[length(pts) + 1]] <- data.frame(Day = t0, Inventory = 0, Phase = "Uptime (Producing)")
        pts[[length(pts) + 1]] <- data.frame(Day = t_peak, Inventory = I_max, Phase = "Downtime (Depleting)")
        pts[[length(pts) + 1]] <- data.frame(Day = t_end, Inventory = 0, Phase = "Uptime (Producing)")
      }
      plot_df <- do.call(rbind, pts)
      
      ggplot(plot_df, aes(x = Day, y = Inventory)) +
        geom_line(color = "#27ae60", linewidth = 1.1) +
        geom_hline(yintercept = I_max, linetype = "dashed", color = "#2c3e50", linewidth = 0.8) +
        geom_hline(yintercept = I_max / 2, linetype = "dotted", color = "#7f8c8d", linewidth = 0.8) +
        annotate("text", x = up_days, y = I_max, label = paste0("Max Inv = ", I_max), vjust = -0.6, fontface = "bold") +
        labs(
          title = paste0("EPQ Inventory Trajectory (Q = ", rd$Q, " units, Uptime = ", up_days, " d, Downtime = ", rd$down_days, " d)"),
          x = "Time (Working Days)",
          y = "On-Hand Inventory (Units)"
        ) +
        theme_bw() +
        theme(plot.title = element_text(face = "bold", size = 12, hjust = 0.5))
    })
    
    output$policyTable <- renderDT({
      res <- epq_results()
      req(res)
      datatable(res$policy_df, options = list(dom = "t", pageLength = 20, ordering = FALSE), rownames = FALSE) %>%
        formatStyle(
          "Metric",
          target = "row",
          fontWeight = styleEqual(
            c("Production Lot Size Q (units)", "Maximum Inventory Level I_max (units)", "Annual Relevant Cost (Setup + Holding) ($)", "Total Annual Cost ($)"),
            rep("bold", 4)
          ),
          backgroundColor = styleEqual(
            c("Production Lot Size Q (units)", "Maximum Inventory Level I_max (units)", "Annual Relevant Cost (Setup + Holding) ($)"),
            c("#d4efdf", "#fcf3cf", "#eaf2f8")
          )
        )
    })
    
    attach_download_handlers(output, "epq_policy_table", reactive({
      res <- epq_results()
      req(res)
      res$policy_df
    }))
  })
}