# ==============================================================================
# Aggregate Planning: Transportation Method Module
# Sources: Beginning Inventory + Regular Time, Overtime, Subcontracting per Period
# Solutions: North-West Corner Starting Solution & Optimal (Cheapest Cell First)
# ==============================================================================

ap_transportation_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      ap_data_inputs_ui(ns),
      hr(),
      h5("Transportation Capacities & Workforce Rule"),
      radioButtons(
        ns("wf_rule"),
        "Regular workforce sizing:",
        choices = c(
          "Use starting workforce (W0 across all periods)" = "w0",
          "Average level workforce (Total Net Demand / Total Capacity)" = "avg"
        )
      ),
      numericInput(ns("ot_cap_pct"), "Overtime capacity (% of regular capacity)", value = 25, min = 0, max = 200, step = 5),
      numericInput(ns("sub_cap"), "Subcontracting capacity per period (units)", value = 800, min = 0, step = 50),
      actionButton(ns("calculate"), "Solve Transportation Model", class = "btn-primary", style = "margin-top: 15px;")
    ),
    mainPanel(
      h4("Input Data (Double-click any Period Name cell to edit)"),
      DTOutput(ns("editable_input_table")),
      br(),
      uiOutput(ns("trans_summary_ui")),
      plotOutput(ns("cumPlot"), height = "350px"),
      br(),
      h4("Cost Comparison: North-West Corner vs. Optimal (Original vs. Whole Workers)"),
      DTOutput(ns("costComparisonTable")),
      br(),
      h4("North-West Corner Starting Solution — Transportation Tableau (Allocations)"),
      DTOutput(ns("nwTableauTable")),
      br(),
      h4("Optimal Solution (Cheapest Cell First) — Transportation Tableau (Allocations)"),
      DTOutput(ns("optTableauTable")),
      br(),
      h4("Optimal Aggregate Plan Schedule (Original Workers)"),
      DTOutput(ns("origPlanTable")),
      br(),
      h4("Optimal Aggregate Plan Schedule (Whole Workers Rounded Up)"),
      DTOutput(ns("intPlanTable"))
    )
  )
}

ap_transportation_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    shared <- ap_setup_data_server(input, output, session)
    
    solve_transport_instance <- function(periods, demand, days, workers, K, params, ot_pct, sub_cap) {
      T_per <- length(demand)
      eff_demand <- demand
      eff_demand[T_per] <- eff_demand[T_per] + params$iT
      
      src_names <- character(0)
      src_period <- integer(0)
      src_type <- character(0)
      src_supply <- numeric(0)
      src_base_cost <- numeric(0)
      
      if (params$i0 > 0) {
        src_names <- c(src_names, "Beginning Inventory (I0)")
        src_period <- c(src_period, 1L)
        src_type <- c(src_type, "init")
        src_supply <- c(src_supply, params$i0)
        src_base_cost <- c(src_base_cost, 0)
      }
      
      for (i in seq_len(T_per)) {
        reg_cap <- K * days[i] * workers[i]
        ot_cap <- (ot_pct / 100) * reg_cap
        
        src_names <- c(src_names, paste0(periods[i], " - Regular"))
        src_period <- c(src_period, i)
        src_type <- c(src_type, "reg")
        src_supply <- c(src_supply, reg_cap)
        src_base_cost <- c(src_base_cost, params$c_reg)
        
        src_names <- c(src_names, paste0(periods[i], " - Overtime"))
        src_period <- c(src_period, i)
        src_type <- c(src_type, "ot")
        src_supply <- c(src_supply, ot_cap)
        src_base_cost <- c(src_base_cost, params$c_ot)
        
        src_names <- c(src_names, paste0(periods[i], " - Subcontract"))
        src_period <- c(src_period, i)
        src_type <- c(src_type, "sub")
        src_supply <- c(src_supply, sub_cap)
        src_base_cost <- c(src_base_cost, params$c_sub)
      }
      
      tot_supply <- sum(src_supply)
      tot_demand <- sum(eff_demand)
      if (tot_supply + 1e-6 < tot_demand) {
        return(NULL)
      }
      
      unused_dem <- max(0, tot_supply - tot_demand)
      dest_names <- c(periods, "Unused Capacity")
      dest_demand <- c(eff_demand, unused_dem)
      
      n_src <- length(src_names)
      n_dest <- length(dest_names)
      
      cost_mat <- matrix(Inf, nrow = n_src, ncol = n_dest, dimnames = list(src_names, dest_names))
      for (r in seq_len(n_src)) {
        for (c in seq_len(T_per)) {
          if (c >= src_period[r]) {
            cost_mat[r, c] <- src_base_cost[r] + (c - src_period[r]) * params$c_hold
          }
        }
        cost_mat[r, T_per + 1L] <- 0
      }
      
      # 1. North-West Corner Starting Solution
      nw_alloc <- matrix(0, nrow = n_src, ncol = n_dest, dimnames = list(src_names, dest_names))
      rem_s <- src_supply
      rem_d <- dest_demand
      r <- 1L
      c <- 1L
      while (r <= n_src && c <= n_dest) {
        if (c <= T_per && c < src_period[r]) {
          c <- c + 1L
          next
        }
        if (rem_s[r] <= 1e-9) {
          r <- r + 1L
          next
        }
        if (rem_d[c] <= 1e-9) {
          c <- c + 1L
          next
        }
        q <- min(rem_s[r], rem_d[c])
        nw_alloc[r, c] <- q
        rem_s[r] <- rem_s[r] - q
        rem_d[c] <- rem_d[c] - q
        if (rem_s[r] <= 1e-9) r <- r + 1L
        if (rem_d[c] <= 1e-9) c <- c + 1L
      }
      nw_feasible <- all(rem_d[1:T_per] <= 1e-6)
      
      # 2. Optimal Solution (Cheapest Cell First across valid demand cells)
      opt_alloc <- matrix(0, nrow = n_src, ncol = n_dest, dimnames = list(src_names, dest_names))
      rem_s2 <- src_supply
      rem_d2 <- dest_demand
      
      valid_cells <- expand.grid(r = seq_len(n_src), c = seq_len(T_per))
      valid_cells <- valid_cells[valid_cells$c >= src_period[valid_cells$r], ]
      valid_cells$unit_cost <- mapply(function(rr, cc) cost_mat[rr, cc], valid_cells$r, valid_cells$c)
      valid_cells <- valid_cells[order(valid_cells$unit_cost, valid_cells$r, valid_cells$c), ]
      
      for (k in seq_len(nrow(valid_cells))) {
        rr <- valid_cells$r[k]
        cc <- valid_cells$c[k]
        if (rem_s2[rr] > 1e-9 && rem_d2[cc] > 1e-9) {
          q <- min(rem_s2[rr], rem_d2[cc])
          opt_alloc[rr, cc] <- q
          rem_s2[rr] <- rem_s2[rr] - q
          rem_d2[cc] <- rem_d2[cc] - q
        }
      }
      for (rr in seq_len(n_src)) {
        if (rem_s2[rr] > 1e-9) {
          opt_alloc[rr, T_per + 1L] <- rem_s2[rr]
        }
      }
      
      extract_plan <- function(alloc_m) {
        prod_reg <- numeric(T_per)
        prod_ot <- numeric(T_per)
        prod_sub <- numeric(T_per)
        for (i in seq_len(T_per)) {
          r_reg <- which(src_period == i & src_type == "reg")
          r_ot <- which(src_period == i & src_type == "ot")
          r_sub <- which(src_period == i & src_type == "sub")
          prod_reg[i] <- sum(alloc_m[r_reg, 1:T_per])
          prod_ot[i] <- sum(alloc_m[r_ot, 1:T_per])
          prod_sub[i] <- sum(alloc_m[r_sub, 1:T_per])
        }
        nd <- compute_net_demand(demand, params$i0, params$iT)
        build_plan_summary(
          periods, days, demand, nd$net_demand,
          workers, prod_reg, params,
          overtime = prod_ot,
          subcontract = prod_sub
        )
      }
      
      format_tableau <- function(alloc_m) {
        disp <- matrix("", nrow = n_src, ncol = n_dest, dimnames = list(src_names, dest_names))
        for (rr in seq_len(n_src)) {
          for (cc in seq_len(n_dest)) {
            if (cc <= T_per && cc < src_period[rr]) {
              disp[rr, cc] <- "---"
            } else {
              disp[rr, cc] <- paste0(round(alloc_m[rr, cc], 1), " ($", round(cost_mat[rr, cc], 1), ")")
            }
          }
        }
        df_out <- cbind(
          Source = src_names,
          `Available Capacity` = round(src_supply, 1),
          as.data.frame(disp, check.names = FALSE)
        )
        dem_row <- data.frame(
          Source = "Period Requirement",
          `Available Capacity` = round(tot_supply, 1),
          as.list(as.character(round(dest_demand, 1))),
          check.names = FALSE
        )
        rbind(df_out, dem_row)
      }
      
      list(
        nw_feasible = nw_feasible,
        nw_summary = extract_plan(nw_alloc),
        opt_summary = extract_plan(opt_alloc),
        nw_tableau = format_tableau(nw_alloc),
        opt_tableau = format_tableau(opt_alloc)
      )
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
      if (input$wf_rule == "w0") {
        w_orig <- rep(params$w0, n)
      } else {
        w_orig <- rep(sum(nd$net_demand) / (K * sum(days)), n)
      }
      w_int <- ceiling(w_orig - 1e-9)
      
      ot_pct <- max(0, as.numeric(input$ot_cap_pct))
      sub_cap <- max(0, as.numeric(input$sub_cap))
      
      res_orig <- solve_transport_instance(periods, demand, days, w_orig, K, params, ot_pct, sub_cap)
      validate(need(!is.null(res_orig), "Total supply capacity is less than total net demand. Increase workforce, overtime %, or subcontracting capacity."))
      
      res_int <- solve_transport_instance(periods, demand, days, w_int, K, params, ot_pct, sub_cap)
      validate(need(!is.null(res_int), "Insufficient capacity for whole-worker transportation model."))
      
      list(
        K = round(K, 4),
        periods = periods,
        cum_net_d = nd$cum_net_demand,
        orig = res_orig,
        int = res_int
      )
    })
    
    output$trans_summary_ui <- renderUI({
      res <- calc_results()
      req(res)
      nw_txt <- if (res$orig$nw_feasible) {
        paste0("$", format(res$orig$nw_summary$costs["Total Cost"], big.mark = ","))
      } else {
        "Infeasible (allocates future supply to earlier demand)"
      }
      tagList(
        h4(paste0("Transportation Method Results (Productivity K = ", res$K, " units/worker-day)")),
        p(paste0(
          "North-West Corner Cost: ", nw_txt,
          " | Optimal (Cheapest Cell First) Cost: $", format(res$orig$opt_summary$costs["Total Cost"], big.mark = ","),
          " | Whole-Worker Optimal Cost: $", format(res$int$opt_summary$costs["Total Cost"], big.mark = ",")
        ))
      )
    })
    
    output$cumPlot <- renderPlot({
      res <- calc_results()
      req(res)
      plot_cumulative_ap(
        res$periods,
        res$cum_net_d,
        res$orig$opt_summary$cum_prod,
        res$int$opt_summary$cum_prod,
        "Transportation Optimal Plan — Cumulative Production vs. Cumulative Net Demand"
      )
    })
    
    output$costComparisonTable <- renderDT({
      res <- calc_results()
      req(res)
      items <- c(
        "Hiring Cost", "Firing Cost", "Inventory Holding Cost",
        "Regular Time Production Cost", "Overtime Cost", "Subcontracting Cost", "Total Cost"
      )
      cost_df <- data.frame(
        `Cost Component` = items,
        `North-West Corner ($)` = as.numeric(res$orig$nw_summary$costs[items]),
        `Optimal Original ($)` = as.numeric(res$orig$opt_summary$costs[items]),
        `Optimal Whole-Worker ($)` = as.numeric(res$int$opt_summary$costs[items]),
        check.names = FALSE
      )
      datatable(cost_df, options = list(dom = "t", pageLength = 10, ordering = FALSE), rownames = FALSE) %>%
        formatStyle("Cost Component", target = "row", fontWeight = styleEqual("Total Cost", "bold"))
    })
    
    output$nwTableauTable <- renderDT({
      res <- calc_results()
      req(res)
      datatable(res$orig$nw_tableau, options = list(dom = "t", pageLength = 40, ordering = FALSE, scrollX = TRUE), rownames = FALSE)
    })
    
    output$optTableauTable <- renderDT({
      res <- calc_results()
      req(res)
      datatable(res$orig$opt_tableau, options = list(dom = "t", pageLength = 40, ordering = FALSE, scrollX = TRUE), rownames = FALSE)
    })
    
    output$origPlanTable <- renderDT({
      res <- calc_results()
      req(res)
      cols_show <- c("Period", "Working Days", "Demand", "Net Demand", "Workers", "Hired", "Fired", "Regular Prod.", "Overtime", "Subcontract", "Ending Inv.")
      datatable(res$orig$opt_summary$table[, cols_show], options = list(dom = "t", pageLength = 50, ordering = FALSE), rownames = FALSE)
    })
    
    output$intPlanTable <- renderDT({
      res <- calc_results()
      req(res)
      cols_show <- c("Period", "Working Days", "Demand", "Net Demand", "Workers", "Hired", "Fired", "Regular Prod.", "Overtime", "Subcontract", "Ending Inv.")
      datatable(res$int$opt_summary$table[, cols_show], options = list(dom = "t", pageLength = 50, ordering = FALSE), rownames = FALSE)
    })
  })
}