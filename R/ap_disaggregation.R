# ==============================================================================
# Aggregate Planning: Disaggregation Module (Square-Root Rule)
# Splits Aggregate Production Plan across Product Families
# ==============================================================================

ap_disaggregation_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      ap_data_inputs_ui(ns),
      hr(),
      h5("Aggregate Plan & Product Families"),
      selectInput(
        ns("base_plan"),
        "Aggregate plan to disaggregate:",
        choices = c(
          "Constant-Workforce (Level Plan - No Stockouts)" = "level",
          "Zero-Inventory (Chase Plan)" = "chase"
        )
      ),
      numericInput(ns("n_families"), "Number of product families", value = 3, min = 2, max = 8, step = 1),
      radioButtons(
        ns("sqrt_formula"),
        "Square-root weight formula:",
        choices = c(
          "Economic Lot Size Rule: sqrt(A_i * D_i / h_i)" = "eoq",
          "Pure Demand Rule: sqrt(D_i)" = "demand_only"
        )
      ),
      actionButton(ns("reset_fam"), "Reset Product Families", class = "btn-default"),
      br(), br(),
      actionButton(ns("calculate"), "Disaggregate Plan (Square-Root Rule)", class = "btn-primary")
    ),
    mainPanel(
      h4("1. Aggregate Period Data (Double-click Period Name to edit)"),
      DTOutput(ns("editable_input_table")),
      br(),
      h4("2. Product Families Parameters (Double-click cells to edit)"),
      DTOutput(ns("familyInputTable")),
      hr(),
      uiOutput(ns("disagg_summary_ui")),
      plotOutput(ns("cumPlot"), height = "340px"),
      br(),
      h4("Aggregate Cost Comparison: Original vs. Whole Workers (Rounded Up)"),
      DTOutput(ns("costComparisonTable")),
      br(),
      h4("Square-Root Rule Allocation Shares by Period"),
      DTOutput(ns("sharesTable")),
      br(),
      h4("Disaggregated Family Production & Inventory Schedule (Original Workers)"),
      DTOutput(ns("origFamilyTable")),
      br(),
      h4("Disaggregated Family Production & Inventory Schedule (Whole Workers Rounded Up)"),
      DTOutput(ns("intFamilyTable"))
    )
  )
}

ap_disaggregation_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    shared <- ap_setup_data_server(input, output, session)
    fam_rv <- reactiveVal(NULL)
    
    init_families <- function(nf) {
      if (nf == 3) {
        df <- data.frame(
          Family = c("Family A", "Family B", "Family C"),
          `Demand Share (%)` = c(50, 30, 20),
          `Initial Inv.` = c(0, 0, 0),
          `Setup Cost A ($)` = c(120, 100, 80),
          `Holding Cost h ($)` = c(6, 5, 4),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
      } else {
        sh <- round(rep(100 / nf, nf), 2)
        sh[1] <- round(100 - sum(sh[-1]), 2)
        df <- data.frame(
          Family = paste("Family", LETTERS[seq_len(nf)]),
          `Demand Share (%)` = sh,
          `Initial Inv.` = rep(0, nf),
          `Setup Cost A ($)` = rep(100, nf),
          `Holding Cost h ($)` = rep(5, nf),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
      }
      fam_rv(df)
    }
    
    observe({
      if (is.null(fam_rv())) init_families(3)
    })
    
    observeEvent(input$reset_fam, {
      req(input$n_families)
      init_families(max(2, min(8, as.integer(input$n_families))))
    })
    
    observeEvent(input$n_families, {
      req(input$n_families)
      nf <- max(2, min(8, as.integer(input$n_families)))
      if (!is.null(fam_rv()) && nrow(fam_rv()) != nf) {
        init_families(nf)
      }
    })
    
    output$familyInputTable <- renderDT({
      df <- fam_rv()
      req(df)
      datatable(df, editable = list(target = "cell"), options = list(dom = "t", pageLength = 15, ordering = FALSE), rownames = FALSE)
    })
    
    observeEvent(input$familyInputTable_cell_edit, {
      info <- input$familyInputTable_cell_edit
      df <- fam_rv()
      req(df)
      r <- info$row
      c <- info$col + 1
      if (r >= 1 && r <= nrow(df) && c >= 1 && c <= ncol(df)) {
        if (c == 1) {
          txt <- trimws(as.character(info$value))
          if (nzchar(txt)) df[r, c] <- txt
        } else {
          val <- suppressWarnings(as.numeric(info$value))
          if (!is.na(val) && ((c == 3 && val >= 0) || (c != 3 && val > 0))) {
            df[r, c] <- val
          }
        }
        fam_rv(df)
      }
    })
    
    disagg_series <- function(periods, agg_demand, agg_prod, fam_df, use_eoq) {
      T_per <- length(periods)
      m <- nrow(fam_df)
      shares_raw <- as.numeric(fam_df$`Demand Share (%)`)
      shares <- shares_raw / sum(shares_raw)
      inv_curr <- as.numeric(fam_df$`Initial Inv.`)
      A_vec <- as.numeric(fam_df$`Setup Cost A ($)`)
      h_vec <- as.numeric(fam_df$`Holding Cost h ($)`)
      
      share_rows <- list()
      sched_rows <- list()
      
      for (t in seq_len(T_per)) {
        P_t <- agg_prod[t]
        D_fam <- agg_demand[t] * shares
        NR_fam <- pmax(0, D_fam - inv_curr)
        
        if (use_eoq) {
          w_sqrt <- sqrt((A_vec * pmax(D_fam, 1e-6)) / h_vec)
        } else {
          w_sqrt <- sqrt(pmax(D_fam, 1e-6))
        }
        alpha <- w_sqrt / sum(w_sqrt)
        
        surplus <- P_t - sum(NR_fam)
        P_fam <- NR_fam + alpha * surplus
        
        # Non-negativity adjustment preserving sum(P_fam) == P_t
        if (any(P_fam < 0)) {
          P_fam <- pmax(0, P_fam)
          if (sum(P_fam) > 0) {
            P_fam <- P_fam * (P_t / sum(P_fam))
          } else {
            P_fam <- alpha * P_t
          }
        }
        
        inv_next <- inv_curr + P_fam - D_fam
        
        share_rows[[t]] <- data.frame(
          Period = periods[t],
          `Aggregate Prod.` = round(P_t, 2),
          as.list(setNames(round(alpha * 100, 2), paste0(fam_df$Family, " Share (%)"))),
          check.names = FALSE
        )
        
        for (i in seq_len(m)) {
          sched_rows[[length(sched_rows) + 1]] <- data.frame(
            Period = periods[t],
            Family = fam_df$Family[i],
            `Family Demand` = round(D_fam[i], 2),
            `Sqrt Weight` = round(w_sqrt[i], 3),
            `Allocation Share (%)` = round(alpha[i] * 100, 2),
            `Allocated Prod.` = round(P_fam[i], 2),
            `Ending Inv.` = round(inv_next[i], 2),
            check.names = FALSE
          )
        }
        inv_curr <- inv_next
      }
      
      list(
        shares_df = do.call(rbind, share_rows),
        sched_df = do.call(rbind, sched_rows)
      )
    }
    
    calc_results <- eventReactive(input$calculate, {
      df <- shared$plan_data()
      fdf <- fam_rv()
      req(df, fdf)
      K <- shared$k_value()
      params <- shared$params()
      
      periods <- df$Period
      demand <- df$Demand
      days <- df$WorkingDays
      n <- length(demand)
      validate(
        need(all(days > 0), "Working days must be positive in all periods."),
        need(sum(fdf$`Demand Share (%)`) > 0, "Sum of family demand shares must be > 0.")
      )
      
      nd <- compute_net_demand(demand, params$i0, params$iT)
      if (input$base_plan == "chase") {
        w_orig <- nd$net_demand / (K * days)
      } else {
        w_const <- max(nd$cum_net_demand / (K * cumsum(days)))
        w_orig <- rep(w_const, n)
      }
      
      prod_orig <- K * days * w_orig
      w_int <- ceiling(w_orig - 1e-9)
      prod_int <- K * days * w_int
      
      orig_sum <- build_plan_summary(periods, days, demand, nd$net_demand, w_orig, prod_orig, params)
      int_sum <- build_plan_summary(periods, days, demand, nd$net_demand, w_int, prod_int, params)
      
      use_eoq <- (input$sqrt_formula == "eoq")
      dis_orig <- disagg_series(periods, demand, prod_orig, fdf, use_eoq)
      dis_int <- disagg_series(periods, demand, prod_int, fdf, use_eoq)
      
      list(
        K = round(K, 4),
        periods = periods,
        cum_net_d = nd$cum_net_demand,
        orig = orig_sum,
        int = int_sum,
        dis_orig = dis_orig,
        dis_int = dis_int
      )
    })
    
    output$disagg_summary_ui <- renderUI({
      res <- calc_results()
      req(res)
      tagList(
        h4(paste0("Square-Root Rule Disaggregation (Productivity K = ", res$K, " units/worker-day)")),
        p(paste0(
          "Original Aggregate Cost: $", format(res$orig$costs["Total Cost"], big.mark = ","),
          " | Whole-Worker Aggregate Cost: $", format(res$int$costs["Total Cost"], big.mark = ",")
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
        "Aggregate Plan — Cumulative Production vs. Cumulative Net Demand"
      )
    })
    
    output$costComparisonTable <- renderDT({
      res <- calc_results()
      req(res)
      items <- c("Hiring Cost", "Firing Cost", "Inventory Holding Cost", "Regular Time Production Cost", "Total Cost")
      cost_df <- data.frame(
        `Cost Component` = items,
        `Original Plan ($)` = as.numeric(res$orig$costs[items]),
        `Whole-Worker Plan ($)` = as.numeric(res$int$costs[items]),
        `Difference ($)` = round(as.numeric(res$int$costs[items]) - as.numeric(res$orig$costs[items]), 2),
        check.names = FALSE
      )
      datatable(cost_df, options = list(dom = "t", pageLength = 10, ordering = FALSE), rownames = FALSE) %>%
        formatStyle("Cost Component", target = "row", fontWeight = styleEqual("Total Cost", "bold"))
    })
    
    output$sharesTable <- renderDT({
      res <- calc_results()
      req(res)
      datatable(res$dis_orig$shares_df, options = list(dom = "t", pageLength = 50, ordering = FALSE), rownames = FALSE)
    })
    
    output$origFamilyTable <- renderDT({
      res <- calc_results()
      req(res)
      datatable(res$dis_orig$sched_df, options = list(pageLength = 15, dom = "tp", ordering = FALSE), rownames = FALSE)
    })
    
    output$intFamilyTable <- renderDT({
      res <- calc_results()
      req(res)
      datatable(res$dis_int$sched_df, options = list(pageLength = 15, dom = "tp", ordering = FALSE), rownames = FALSE)
    })
  })
}