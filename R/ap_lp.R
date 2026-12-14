# ==============================================================================
# Aggregate Planning: Linear Programming (LP) Module
# Supports Overtime, Idle Time, Subcontracting & Whole-Worker Rounding
# ==============================================================================

solve_lp_simplex <- function(c_vec, A_eq = NULL, b_eq = NULL, A_ub = NULL, b_ub = NULL) {
  n_vars <- length(c_vec)
  rows_list <- list()
  rhs_vec <- numeric(0)
  row_types <- character(0)
  
  if (!is.null(A_eq) && nrow(A_eq) > 0) {
    for (i in seq_len(nrow(A_eq))) {
      r <- A_eq[i, ]
      b <- b_eq[i]
      if (b < 0) {
        r <- -r
        b <- -b
      }
      rows_list[[length(rows_list) + 1]] <- r
      rhs_vec <- c(rhs_vec, b)
      row_types <- c(row_types, "eq")
    }
  }
  
  if (!is.null(A_ub) && nrow(A_ub) > 0) {
    for (i in seq_len(nrow(A_ub))) {
      r <- A_ub[i, ]
      b <- b_ub[i]
      if (b >= 0) {
        rows_list[[length(rows_list) + 1]] <- r
        rhs_vec <- c(rhs_vec, b)
        row_types <- c(row_types, "le")
      } else {
        rows_list[[length(rows_list) + 1]] <- -r
        rhs_vec <- c(rhs_vec, -b)
        row_types <- c(row_types, "ge")
      }
    }
  }
  
  m <- length(rows_list)
  A_core <- do.call(rbind, rows_list)
  
  n_le <- sum(row_types == "le")
  n_ge <- sum(row_types == "ge")
  slack_mat <- matrix(0, nrow = m, ncol = n_le + n_ge)
  basis <- integer(m)
  
  s_idx <- 0L
  need_art <- integer(0)
  for (i in seq_len(m)) {
    if (row_types[i] == "le") {
      s_idx <- s_idx + 1L
      slack_mat[i, s_idx] <- 1
      basis[i] <- n_vars + s_idx
    } else if (row_types[i] == "ge") {
      s_idx <- s_idx + 1L
      slack_mat[i, s_idx] <- -1
      need_art <- c(need_art, i)
    } else {
      need_art <- c(need_art, i)
    }
  }
  
  n_real <- n_vars + ncol(slack_mat)
  n_art <- length(need_art)
  art_mat <- matrix(0, nrow = m, ncol = n_art)
  for (k in seq_along(need_art)) {
    r_i <- need_art[k]
    art_mat[r_i, k] <- 1
    basis[r_i] <- n_real + k
  }
  
  n_tot <- n_real + n_art
  rhs_col <- n_tot + 1L
  tab <- matrix(0, nrow = m + 1L, ncol = rhs_col)
  tab[2:(m + 1L), 1:n_vars] <- A_core
  if (ncol(slack_mat) > 0) tab[2:(m + 1L), (n_vars + 1L):n_real] <- slack_mat
  if (n_art > 0) tab[2:(m + 1L), (n_real + 1L):n_tot] <- art_mat
  tab[2:(m + 1L), rhs_col] <- rhs_vec
  
  run_simplex <- function(active_cols) {
    max_iter <- 5000L
    for (iter in seq_len(max_iter)) {
      rc <- tab[1L, active_cols]
      neg_idx <- which(rc < -1e-9)
      if (length(neg_idx) == 0L) return("optimal")
      enter_col <- active_cols[neg_idx[1L]]
      
      col_vals <- tab[2:(m + 1L), enter_col]
      pos_rows <- which(col_vals > 1e-9)
      if (length(pos_rows) == 0L) return("unbounded")
      
      ratios <- tab[pos_rows + 1L, rhs_col] / col_vals[pos_rows]
      min_ratio <- min(ratios)
      cand_rows <- pos_rows[abs(ratios - min_ratio) <= 1e-11]
      leave_r <- cand_rows[which.min(basis[cand_rows])]
      
      piv_row <- leave_r + 1L
      piv_val <- tab[piv_row, enter_col]
      tab[piv_row, ] <<- tab[piv_row, ] / piv_val
      for (r in seq_len(m + 1L)) {
        if (r != piv_row && abs(tab[r, enter_col]) > 1e-13) {
          tab[r, ] <<- tab[r, ] - tab[r, enter_col] * tab[piv_row, ]
        }
      }
      basis[leave_r] <<- enter_col
    }
    "max_iter"
  }
  
  if (n_art > 0L) {
    c_p1 <- c(rep(0, n_real), rep(1, n_art))
    tab[1L, 1:n_tot] <- c_p1
    for (r in seq_len(m)) {
      b_col <- basis[r]
      if (b_col > n_real) {
        tab[1L, ] <- tab[1L, ] - tab[r + 1L, ]
      }
    }
    st1 <- run_simplex(seq_len(n_tot))
    if (st1 != "optimal" || -tab[1L, rhs_col] > 1e-5) {
      return(list(status = "infeasible", x = NULL, obj = NA_real_))
    }
    for (r in seq_len(m)) {
      if (basis[r] > n_real) {
        real_nz <- which(abs(tab[r + 1L, 1:n_real]) > 1e-8)
        if (length(real_nz) > 0L) {
          ec <- real_nz[1L]
          piv_row <- r + 1L
          tab[piv_row, ] <- tab[piv_row, ] / tab[piv_row, ec]
          for (rr in seq_len(m + 1L)) {
            if (rr != piv_row && abs(tab[rr, ec]) > 1e-13) {
              tab[rr, ] <- tab[rr, ] - tab[rr, ec] * tab[piv_row, ]
            }
          }
          basis[r] <- ec
        }
      }
    }
  }
  
  c_p2 <- c(c_vec, rep(0, ncol(slack_mat)))
  tab[1L, ] <- 0
  tab[1L, 1:n_real] <- c_p2
  for (r in seq_len(m)) {
    b_col <- basis[r]
    if (b_col <= n_real && abs(tab[1L, b_col]) > 1e-13) {
      tab[1L, ] <- tab[1L, ] - tab[1L, b_col] * tab[r + 1L, ]
    }
  }
  
  st2 <- run_simplex(seq_len(n_real))
  if (st2 != "optimal") {
    return(list(status = st2, x = NULL, obj = NA_real_))
  }
  
  x_sol <- numeric(n_vars)
  for (r in seq_len(m)) {
    if (basis[r] <= n_vars) {
      x_sol[basis[r]] <- max(0, tab[r + 1L, rhs_col])
    }
  }
  
  list(status = "optimal", x = x_sol, obj = -tab[1L, rhs_col])
}

ap_lp_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      ap_data_inputs_ui(ns),
      hr(),
      h5("LP Model Options"),
      checkboxInput(ns("allow_ot"), "Allow Overtime", value = TRUE),
      conditionalPanel(
        condition = "input.allow_ot == true",
        ns = ns,
        numericInput(ns("ot_max_pct"), "Max overtime (% of regular capacity)", value = 25, min = 0, max = 200, step = 5)
      ),
      checkboxInput(ns("allow_idle"), "Allow Idle Time (under-utilization of regular capacity)", value = TRUE),
      conditionalPanel(
        condition = "input.allow_idle == true",
        ns = ns,
        numericInput(ns("c_idle"), "Idle time penalty cost ($ / unused unit)", value = 0, min = 0, step = 1)
      ),
      checkboxInput(ns("allow_sub"), "Allow Subcontracting", value = TRUE),
      conditionalPanel(
        condition = "input.allow_sub == true",
        ns = ns,
        numericInput(ns("sub_max"), "Max subcontracting per period (units)", value = 1000, min = 0, step = 50)
      ),
      actionButton(ns("calculate"), "Solve Linear Programming Model", class = "btn-primary", style = "margin-top: 15px;")
    ),
    mainPanel(
      h4("Input Data (Double-click any Period Name cell to edit)"),
      DTOutput(ns("editable_input_table")),
      br(),
      uiOutput(ns("lp_summary_ui")),
      plotOutput(ns("cumPlot"), height = "350px"),
      br(),
      h4("Cost Breakdown: LP Optimal vs. Whole Workers (Rounded Up)"),
      DTOutput(ns("costComparisonTable")),
      br(),
      h4("LP Optimal Aggregate Plan (Exact / Fractional Workers)"),
      DTOutput(ns("origPlanTable")),
      br(),
      h4("Whole-Worker Aggregate Plan (Workers Rounded Up & Re-optimized)"),
      DTOutput(ns("intPlanTable"))
    )
  )
}

ap_lp_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    shared <- ap_setup_data_server(input, output, session)
    
    solve_ap_lp_instance <- function(demand, days, K, params, allow_ot, ot_max_pct,
                                     allow_idle, c_idle, allow_sub, sub_max, fixed_workers = NULL) {
      T_per <- length(demand)
      # Variables per period t (7 blocks of T_per):
      # 1..T: W_t, T+1..2T: H_t, 2T+1..3T: F_t, 3T+1..4T: P_t,
      # 4T+1..5T: O_t, 5T+1..6T: S_t, 6T+1..7T: I_t, 7T+1..8T: U_t (idle)
      n_vars <- 8 * T_per
      idx_W <- function(t) t
      idx_H <- function(t) T_per + t
      idx_F <- function(t) 2 * T_per + t
      idx_P <- function(t) 3 * T_per + t
      idx_O <- function(t) 4 * T_per + t
      idx_S <- function(t) 5 * T_per + t
      idx_I <- function(t) 6 * T_per + t
      idx_U <- function(t) 7 * T_per + t
      
      c_vec <- numeric(n_vars)
      for (t in seq_len(T_per)) {
        c_vec[idx_H(t)] <- params$c_hire
        c_vec[idx_F(t)] <- params$c_fire
        c_vec[idx_P(t)] <- params$c_reg
        c_vec[idx_O(t)] <- params$c_ot
        c_vec[idx_S(t)] <- params$c_sub
        c_vec[idx_I(t)] <- params$c_hold
        c_vec[idx_U(t)] <- if (allow_idle) c_idle else 0
      }
      
      eq_rows <- list()
      eq_rhs <- numeric(0)
      
      for (t in seq_len(T_per)) {
        # 1. Inventory balance: I_{t-1} + P_t + O_t + S_t - I_t = D_t
        r_inv <- numeric(n_vars)
        r_inv[idx_P(t)] <- 1
        r_inv[idx_O(t)] <- 1
        r_inv[idx_S(t)] <- 1
        r_inv[idx_I(t)] <- -1
        if (t == 1) {
          rhs_inv <- demand[t] - params$i0
        } else {
          r_inv[idx_I(t - 1)] <- 1
          rhs_inv <- demand[t]
        }
        eq_rows[[length(eq_rows) + 1]] <- r_inv
        eq_rhs <- c(eq_rhs, rhs_inv)
        
        # 2. Workforce balance: W_{t-1} + H_t - F_t - W_t = 0
        r_wf <- numeric(n_vars)
        r_wf[idx_H(t)] <- 1
        r_wf[idx_F(t)] <- -1
        r_wf[idx_W(t)] <- -1
        if (t == 1) {
          rhs_wf <- -params$w0
        } else {
          r_wf[idx_W(t - 1)] <- 1
          rhs_wf <- 0
        }
        eq_rows[[length(eq_rows) + 1]] <- r_wf
        eq_rhs <- c(eq_rhs, rhs_wf)
        
        # 3. Regular capacity: P_t + U_t - K*d_t*W_t = 0
        r_cap <- numeric(n_vars)
        r_cap[idx_P(t)] <- 1
        r_cap[idx_U(t)] <- 1
        r_cap[idx_W(t)] <- -K * days[t]
        eq_rows[[length(eq_rows) + 1]] <- r_cap
        eq_rhs <- c(eq_rhs, 0)
        
        # Fix disabled options to 0
        if (!allow_idle) {
          r_u0 <- numeric(n_vars)
          r_u0[idx_U(t)] <- 1
          eq_rows[[length(eq_rows) + 1]] <- r_u0
          eq_rhs <- c(eq_rhs, 0)
        }
        if (!allow_ot) {
          r_o0 <- numeric(n_vars)
          r_o0[idx_O(t)] <- 1
          eq_rows[[length(eq_rows) + 1]] <- r_o0
          eq_rhs <- c(eq_rhs, 0)
        }
        if (!allow_sub) {
          r_s0 <- numeric(n_vars)
          r_s0[idx_S(t)] <- 1
          eq_rows[[length(eq_rows) + 1]] <- r_s0
          eq_rhs <- c(eq_rhs, 0)
        }
        if (!is.null(fixed_workers)) {
          r_wfix <- numeric(n_vars)
          r_wfix[idx_W(t)] <- 1
          eq_rows[[length(eq_rows) + 1]] <- r_wfix
          eq_rhs <- c(eq_rhs, fixed_workers[t])
        }
      }
      
      ub_rows <- list()
      ub_rhs <- numeric(0)
      
      for (t in seq_len(T_per)) {
        if (allow_ot) {
          r_ot <- numeric(n_vars)
          r_ot[idx_O(t)] <- 1
          r_ot[idx_W(t)] <- -(ot_max_pct / 100) * K * days[t]
          ub_rows[[length(ub_rows) + 1]] <- r_ot
          ub_rhs <- c(ub_rhs, 0)
        }
        if (allow_sub) {
          r_sub <- numeric(n_vars)
          r_sub[idx_S(t)] <- 1
          ub_rows[[length(ub_rows) + 1]] <- r_sub
          ub_rhs <- c(ub_rhs, sub_max)
        }
      }
      
      # Ending inventory target: I_T >= iT => -I_T <= -iT
      r_end <- numeric(n_vars)
      r_end[idx_I(T_per)] <- -1
      ub_rows[[length(ub_rows) + 1]] <- r_end
      ub_rhs <- c(ub_rhs, -params$iT)
      
      A_eq <- do.call(rbind, eq_rows)
      A_ub <- do.call(rbind, ub_rows)
      
      sol <- solve_lp_simplex(c_vec, A_eq, eq_rhs, A_ub, ub_rhs)
      if (sol$status != "optimal") return(NULL)
      
      x <- sol$x
      list(
        workers = x[seq_len(T_per)],
        hired = x[(T_per + 1):(2 * T_per)],
        fired = x[(2 * T_per + 1):(3 * T_per)],
        prod_reg = x[(3 * T_per + 1):(4 * T_per)],
        overtime = x[(4 * T_per + 1):(5 * T_per)],
        subcontract = x[(5 * T_per + 1):(6 * T_per)],
        inv = x[(6 * T_per + 1):(7 * T_per)],
        idle = x[(7 * T_per + 1):(8 * T_per)]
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
      validate(need(all(days > 0), "Working days must be positive in all periods."))
      
      ot_pct <- if (isTRUE(input$allow_ot)) max(0, as.numeric(input$ot_max_pct)) else 0
      idle_c <- if (isTRUE(input$allow_idle)) max(0, as.numeric(input$c_idle)) else 0
      sub_cap <- if (isTRUE(input$allow_sub)) max(0, as.numeric(input$sub_max)) else 0
      
      orig_lp <- solve_ap_lp_instance(
        demand, days, K, params,
        isTRUE(input$allow_ot), ot_pct,
        isTRUE(input$allow_idle), idle_c,
        isTRUE(input$allow_sub), sub_cap,
        fixed_workers = NULL
      )
      validate(need(!is.null(orig_lp), "No feasible LP solution found. Try increasing overtime/subcontracting limits or enabling idle time."))
      
      workers_int <- ceiling(orig_lp$workers - 1e-9)
      int_lp <- solve_ap_lp_instance(
        demand, days, K, params,
        isTRUE(input$allow_ot), ot_pct,
        isTRUE(input$allow_idle), idle_c,
        isTRUE(input$allow_sub), sub_cap,
        fixed_workers = workers_int
      )
      validate(need(!is.null(int_lp), "No feasible whole-worker LP solution found. Try enabling idle time."))
      
      nd <- compute_net_demand(demand, params$i0, params$iT)
      orig_summary <- build_plan_summary(
        periods, days, demand, nd$net_demand,
        orig_lp$workers, orig_lp$prod_reg, params,
        overtime = orig_lp$overtime,
        subcontract = orig_lp$subcontract,
        idle_cost_unit = idle_c,
        K = K
      )
      int_summary <- build_plan_summary(
        periods, days, demand, nd$net_demand,
        int_lp$workers, int_lp$prod_reg, params,
        overtime = int_lp$overtime,
        subcontract = int_lp$subcontract,
        idle_cost_unit = idle_c,
        K = K
      )
      
      list(
        K = round(K, 4),
        periods = periods,
        cum_net_d = nd$cum_net_demand,
        orig = orig_summary,
        int = int_summary
      )
    })
    
    output$lp_summary_ui <- renderUI({
      res <- calc_results()
      req(res)
      tagList(
        h4(paste0("Linear Programming Optimal Plan (Productivity K = ", res$K, " units/worker-day)")),
        p(paste0(
          "LP Optimal Total Cost: $", format(res$orig$costs["Total Cost"], big.mark = ","),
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
        "Linear Programming Plan — Cumulative Production vs. Cumulative Net Demand"
      )
    })
    
    output$costComparisonTable <- renderDT({
      res <- calc_results()
      req(res)
      items <- names(res$orig$costs)
      cost_df <- data.frame(
        `Cost Component` = items,
        `LP Optimal ($)` = as.numeric(res$orig$costs[items]),
        `Whole-Worker Plan ($)` = as.numeric(res$int$costs[items]),
        `Difference ($)` = round(as.numeric(res$int$costs[items]) - as.numeric(res$orig$costs[items]), 2),
        check.names = FALSE
      )
      datatable(cost_df, options = list(dom = "t", pageLength = 12, ordering = FALSE), rownames = FALSE) %>%
        formatStyle("Cost Component", target = "row", fontWeight = styleEqual("Total Cost", "bold"))
    })
    
    output$origPlanTable <- renderDT({
      res <- calc_results()
      req(res)
      cols_show <- c("Period", "Working Days", "Demand", "Net Demand", "Workers", "Hired", "Fired", "Regular Prod.", "Overtime", "Subcontract", "Ending Inv.")
      datatable(res$orig$table[, cols_show], options = list(dom = "t", pageLength = 50, ordering = FALSE), rownames = FALSE)
    })
    
    output$intPlanTable <- renderDT({
      res <- calc_results()
      req(res)
      cols_show <- c("Period", "Working Days", "Demand", "Net Demand", "Workers", "Hired", "Fired", "Regular Prod.", "Overtime", "Subcontract", "Ending Inv.")
      datatable(res$int$table[, cols_show], options = list(dom = "t", pageLength = 50, ordering = FALSE), rownames = FALSE)
    })
  })
}