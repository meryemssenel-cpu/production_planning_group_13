# ==============================================================================
# Facility Location Module:
# 1. Weighted Factor Rating & Break-Even Analysis
# 2. Load-Distance & Centre of Gravity
# 3. Single New Facility (Rectilinear Weighted Median & Euclidean Weiszfeld)
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. Sub-Module: Weighted Factor Rating & Break-Even Analysis
# ------------------------------------------------------------------------------
loc_factor_be_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h5("Candidate Sites & Factors"),
      numericInput(ns("n_sites"), "Number of candidate sites", value = 3, min = 2, max = 8, step = 1),
      numericInput(ns("n_factors"), "Number of rating factors", value = 5, min = 2, max = 12, step = 1),
      hr(),
      h5("Break-Even Evaluation"),
      numericInput(ns("target_vol"), "Given production volume (units)", value = 15000, min = 0, step = 500),
      actionButton(ns("reset_data"), "Reset / Load Sample Data", class = "btn-default"),
      br(), br(),
      actionButton(ns("calculate"), "Compute Factor Rating & Break-Even", class = "btn-primary"),
      hr(),
      helpText("Double-click cells in the Factor Rating or Site Cost tables to edit names, weights, scores, fixed costs, and variable costs.")
    ),
    mainPanel(
      h4("(i) Weighted Factor Rating — Input Table (Weights & Site Scores)"),
      DTOutput(ns("factorInputTable")),
      br(),
      h4("(ii) Break-Even Analysis — Fixed & Variable Cost Input Table"),
      DTOutput(ns("costInputTable")),
      hr(),
      uiOutput(ns("factor_summary_ui")),
      h4("Weighted Scores & Candidate Site Ranking"),
      DTOutput(ns("weightedScoreTable")),
      br(),
      uiOutput(ns("be_summary_ui")),
      plotOutput(ns("bePlot"), height = "360px"),
      br(),
      fluidRow(
        column(6, h4("Total Cost at Given Volume"), DTOutput(ns("volCostTable"))),
        column(6, h4("Pairwise Crossover Volumes"), DTOutput(ns("crossoverTable")))
      ),
      br(),
      h4("Optimal (Cheapest) Site by Production Volume Range"),
      DTOutput(ns("rangeTable"))
    )
  )
}

loc_factor_be_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    factor_df_rv <- reactiveVal(NULL)
    cost_df_rv <- reactiveVal(NULL)
    
    init_sample <- function(n_s, n_f) {
      sites <- paste("Site", LETTERS[seq_len(n_s)])
      if (n_s == 3 && n_f == 5) {
        fdf <- data.frame(
          Factor = c("Labor Availability", "Proximity to Suppliers", "Transportation Access", "Tax Incentives", "Utility Infrastructure"),
          Weight = c(0.30, 0.25, 0.20, 0.15, 0.10),
          `Site A` = c(80, 70, 85, 60, 75),
          `Site B` = c(75, 90, 70, 80, 85),
          `Site C` = c(90, 65, 80, 75, 70),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
        cdf <- data.frame(
          Site = sites,
          `Fixed Cost ($)` = c(250000, 400000, 600000),
          `Variable Cost ($/unit)` = c(32, 20, 12),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
      } else {
        w_vec <- round(rep(1 / n_f, n_f), 3)
        fdf <- data.frame(
          Factor = paste("Factor", seq_len(n_f)),
          Weight = w_vec,
          stringsAsFactors = FALSE
        )
        set.seed(101)
        for (s in sites) {
          fdf[[s]] <- sample(60:95, n_f, replace = TRUE)
        }
        cdf <- data.frame(
          Site = sites,
          `Fixed Cost ($)` = seq(200000, by = 150000, length.out = n_s),
          `Variable Cost ($/unit)` = round(seq(35, 10, length.out = n_s), 2),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
      }
      factor_df_rv(fdf)
      cost_df_rv(cdf)
    }
    
    observe({
      if (is.null(factor_df_rv())) init_sample(3, 5)
    })
    
    observeEvent(input$reset_data, {
      req(input$n_sites, input$n_factors)
      n_s <- max(2, min(8, as.integer(input$n_sites)))
      n_f <- max(2, min(12, as.integer(input$n_factors)))
      init_sample(n_s, n_f)
    })
    
    observeEvent(list(input$n_sites, input$n_factors), {
      req(input$n_sites, input$n_factors)
      n_s <- max(2, min(8, as.integer(input$n_sites)))
      n_f <- max(2, min(12, as.integer(input$n_factors)))
      cur_f <- factor_df_rv()
      cur_c <- cost_df_rv()
      if (!is.null(cur_f) && (nrow(cur_f) != n_f || (ncol(cur_f) - 2) != n_s)) {
        init_sample(n_s, n_f)
      } else if (!is.null(cur_c) && nrow(cur_c) != n_s) {
        init_sample(n_s, n_f)
      }
    })
    
    output$factorInputTable <- renderDT({
      df <- factor_df_rv()
      req(df)
      datatable(
        df,
        editable = list(target = "cell"),
        options = list(dom = "t", pageLength = 20, ordering = FALSE),
        rownames = FALSE
      )
    })
    
    observeEvent(input$factorInputTable_cell_edit, {
      info <- input$factorInputTable_cell_edit
      df <- factor_df_rv()
      req(df)
      r <- info$row
      c <- info$col + 1
      if (r >= 1 && r <= nrow(df) && c >= 1 && c <= ncol(df)) {
        if (c == 1) {
          txt <- trimws(as.character(info$value))
          if (nzchar(txt)) df[r, c] <- txt
        } else {
          val <- suppressWarnings(as.numeric(info$value))
          if (!is.na(val) && val >= 0) df[r, c] <- val
        }
        factor_df_rv(df)
      }
    })
    
    output$costInputTable <- renderDT({
      df <- cost_df_rv()
      req(df)
      datatable(
        df,
        editable = list(target = "cell"),
        options = list(dom = "t", pageLength = 15, ordering = FALSE),
        rownames = FALSE
      )
    })
    
    observeEvent(input$costInputTable_cell_edit, {
      info <- input$costInputTable_cell_edit
      df <- cost_df_rv()
      req(df)
      r <- info$row
      c <- info$col + 1
      if (r >= 1 && r <= nrow(df) && c >= 1 && c <= ncol(df)) {
        if (c == 1) {
          txt <- trimws(as.character(info$value))
          if (nzchar(txt)) {
            old_name <- df[r, 1]
            df[r, 1] <- txt
            fdf <- factor_df_rv()
            if (!is.null(fdf) && old_name %in% names(fdf)) {
              names(fdf)[names(fdf) == old_name] <- txt
              factor_df_rv(fdf)
            }
          }
        } else {
          val <- suppressWarnings(as.numeric(info$value))
          if (!is.na(val) && val >= 0) df[r, c] <- val
        }
        cost_df_rv(df)
      }
    })
    
    res_calc <- eventReactive(input$calculate, {
      fdf <- factor_df_rv()
      cdf <- cost_df_rv()
      req(fdf, cdf, input$target_vol)
      validate(
        need(input$target_vol >= 0, "Given production volume must be >= 0."),
        need(sum(fdf$Weight) > 0, "Sum of factor weights must be greater than 0.")
      )
      
      site_cols <- names(fdf)[3:ncol(fdf)]
      weights <- as.numeric(fdf$Weight)
      w_sum <- sum(weights)
      
      w_scores_mat <- sapply(site_cols, function(sc) round(weights * as.numeric(fdf[[sc]]), 3))
      if (is.null(dim(w_scores_mat))) {
        w_scores_mat <- matrix(w_scores_mat, nrow = 1, dimnames = list(NULL, site_cols))
      }
      
      tot_weighted <- colSums(w_scores_mat)
      norm_weighted <- tot_weighted / w_sum
      ranks <- rank(-tot_weighted, ties.method = "min")
      
      detail_df <- cbind(
        Factor = fdf$Factor,
        Weight = weights,
        as.data.frame(w_scores_mat, check.names = FALSE)
      )
      tot_row <- data.frame(
        Factor = "Total Weighted Score",
        Weight = round(w_sum, 4),
        as.list(round(tot_weighted, 3)),
        check.names = FALSE
      )
      norm_row <- data.frame(
        Factor = "Normalized Score (if weights != 1)",
        Weight = 1,
        as.list(round(norm_weighted, 3)),
        check.names = FALSE
      )
      rank_row <- data.frame(
        Factor = "Site Rank (1 = Best)",
        Weight = NA,
        as.list(ranks),
        check.names = FALSE
      )
      full_factor_table <- rbind(detail_df, tot_row, norm_row, rank_row)
      best_factor_site <- site_cols[which.max(tot_weighted)]
      
      # Break-Even calculations
      sites <- cdf$Site
      fc <- as.numeric(cdf$`Fixed Cost ($)`)
      vc <- as.numeric(cdf$`Variable Cost ($/unit)`)
      q_given <- as.numeric(input$target_vol)
      n_s <- length(sites)
      
      tc_given <- fc + vc * q_given
      vol_cost_df <- data.frame(
        Site = sites,
        `Fixed Cost ($)` = round(fc, 2),
        `Variable Cost ($/unit)` = round(vc, 2),
        `Total Cost at Given Volume ($)` = round(tc_given, 2),
        Rank = rank(tc_given, ties.method = "min"),
        check.names = FALSE
      )
      cheapest_given <- sites[which.min(tc_given)]
      
      cross_list <- list()
      pos_cross_vols <- numeric(0)
      for (i in seq_len(n_s - 1)) {
        for (j in (i + 1):n_s) {
          dv <- vc[i] - vc[j]
          df_cost <- fc[j] - fc[i]
          if (abs(dv) > 1e-9) {
            q_cross <- df_cost / dv
            if (q_cross > 1e-6) {
              pos_cross_vols <- c(pos_cross_vols, q_cross)
              c_at_cross <- fc[i] + vc[i] * q_cross
              cross_list[[length(cross_list) + 1]] <- data.frame(
                `Site Pair` = paste(sites[i], "vs.", sites[j]),
                `Crossover Volume (Units)` = round(q_cross, 2),
                `Total Cost at Crossover ($)` = round(c_at_cross, 2),
                check.names = FALSE
              )
            }
          }
        }
      }
      
      if (length(cross_list) > 0) {
        cross_df <- do.call(rbind, cross_list)
        cross_df <- cross_df[order(cross_df$`Crossover Volume (Units)`), , drop = FALSE]
      } else {
        cross_df <- data.frame(
          `Site Pair` = "No positive crossover volume",
          `Crossover Volume (Units)` = NA,
          `Total Cost at Crossover ($)` = NA,
          check.names = FALSE
        )
      }
      
      # Lower envelope intervals
      pts <- sort(unique(round(pos_cross_vols, 6)))
      q_max_plot <- max(c(q_given * 1.25, pts * 1.25, 1000))
      bounds <- c(0, pts, Inf)
      range_rows <- list()
      for (k in seq_len(length(bounds) - 1)) {
        lo <- bounds[k]
        hi <- bounds[k + 1]
        q_test <- if (is.finite(hi)) (lo + hi) / 2 else lo + 1000
        winner <- sites[which.min(fc + vc * q_test)]
        range_label <- if (is.finite(hi)) {
          paste0(format(round(lo, 2), big.mark = ","), " to ", format(round(hi, 2), big.mark = ","))
        } else {
          paste0("Above ", format(round(lo, 2), big.mark = ","))
        }
        if (length(range_rows) > 0 && range_rows[[length(range_rows)]]$`Cheapest Site` == winner) {
          prev_lo <- range_rows[[length(range_rows)]]$lo_val
          range_rows[[length(range_rows)]]$`Volume Range (Units)` <- if (is.finite(hi)) {
            paste0(format(round(prev_lo, 2), big.mark = ","), " to ", format(round(hi, 2), big.mark = ","))
          } else {
            paste0("Above ", format(round(prev_lo, 2), big.mark = ","))
          }
        } else {
          range_rows[[length(range_rows) + 1]] <- data.frame(
            `Volume Range (Units)` = range_label,
            `Cheapest Site` = winner,
            lo_val = lo,
            check.names = FALSE
          )
        }
      }
      range_df <- do.call(rbind, range_rows)[, c("Volume Range (Units)", "Cheapest Site"), drop = FALSE]
      
      list(
        full_factor_table = full_factor_table,
        best_factor_site = best_factor_site,
        best_factor_score = round(max(tot_weighted), 3),
        w_sum = round(w_sum, 4),
        sites = sites,
        fc = fc,
        vc = vc,
        q_given = q_given,
        cheapest_given = cheapest_given,
        min_tc_given = round(min(tc_given), 2),
        vol_cost_df = vol_cost_df,
        cross_df = cross_df,
        range_df = range_df,
        q_max_plot = q_max_plot
      )
    })
    
    output$factor_summary_ui <- renderUI({
      res <- res_calc()
      req(res)
      tagList(
        h4(paste0("Factor Rating Winner: ", res$best_factor_site, " (Total Weighted Score = ", res$best_factor_score, ")")),
        if (abs(res$w_sum - 1) > 1e-4) {
          p(strong("Note: "), paste0("Factor weights sum to ", res$w_sum, " (both raw and normalized scores are shown below)."))
        }
      )
    })
    
    output$weightedScoreTable <- renderDT({
      res <- res_calc()
      req(res)
      datatable(res$full_factor_table, options = list(dom = "t", pageLength = 25, ordering = FALSE), rownames = FALSE) %>%
        formatStyle(
          "Factor",
          target = "row",
          fontWeight = styleEqual(c("Total Weighted Score", "Site Rank (1 = Best)"), c("bold", "bold")),
          backgroundColor = styleEqual(c("Total Weighted Score", "Site Rank (1 = Best)"), c("#eaf2f8", "#d4efdf"))
        )
    })
    
    output$be_summary_ui <- renderUI({
      res <- res_calc()
      req(res)
      h4(paste0(
        "Break-Even Winner at Volume = ", format(res$q_given, big.mark = ","), " units: ",
        res$cheapest_given, " (Total Cost = $", format(res$min_tc_given, big.mark = ","), ")"
      ))
    })
    
    output$bePlot <- renderPlot({
      res <- res_calc()
      req(res)
      q_grid <- seq(0, res$q_max_plot, length.out = 200)
      line_df <- do.call(rbind, lapply(seq_along(res$sites), function(i) {
        data.frame(
          Volume = q_grid,
          TotalCost = res$fc[i] + res$vc[i] * q_grid,
          Site = res$sites[i],
          stringsAsFactors = FALSE
        )
      }))
      
      p <- ggplot(line_df, aes(x = Volume, y = TotalCost, color = Site)) +
        geom_line(linewidth = 1) +
        geom_vline(xintercept = res$q_given, linetype = "dashed", color = "#333333", linewidth = 0.7) +
        labs(
          title = "Break-Even Total Cost Lines (Dashed Line = Given Production Volume)",
          x = "Production Volume (Units)",
          y = "Total Cost ($)"
        ) +
        theme_bw() +
        theme(legend.position = "top", plot.title = element_text(face = "bold", size = 12, hjust = 0.5))
      
      valid_cross <- res$cross_df[!is.na(res$cross_df$`Crossover Volume (Units)`), , drop = FALSE]
      if (nrow(valid_cross) > 0) {
        p <- p + geom_point(
          data = valid_cross,
          aes(x = `Crossover Volume (Units)`, y = `Total Cost at Crossover ($)`),
          inherit.aes = FALSE,
          color = "black",
          size = 3,
          shape = 18
        )
      }
      p
    })
    
    output$volCostTable <- renderDT({
      res <- res_calc()
      req(res)
      datatable(res$vol_cost_df, options = list(dom = "t", pageLength = 15, ordering = FALSE), rownames = FALSE) %>%
        formatStyle(
          "Rank",
          target = "row",
          backgroundColor = styleEqual(1, "#d4efdf"),
          fontWeight = styleEqual(1, "bold")
        )
    })
    
    output$crossoverTable <- renderDT({
      res <- res_calc()
      req(res)
      datatable(res$cross_df, options = list(dom = "t", pageLength = 15, ordering = FALSE), rownames = FALSE)
    })
    
    output$rangeTable <- renderDT({
      res <- res_calc()
      req(res)
      datatable(res$range_df, options = list(dom = "t", pageLength = 15, ordering = FALSE), rownames = FALSE)
    })
  })
}

# ------------------------------------------------------------------------------
# 2. Sub-Module: Load-Distance & Centre of Gravity
# ------------------------------------------------------------------------------
loc_cog_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      numericInput(ns("n_points"), "Number of existing points", value = 4, min = 2, max = 15, step = 1),
      numericInput(ns("n_cand"), "Number of candidate sites", value = 3, min = 1, max = 10, step = 1),
      radioButtons(
        ns("dist_metric"),
        "Distance metric for Load-Distance score:",
        choices = c(
          "Rectilinear (|x1 - x2| + |y1 - y2|)" = "rectilinear",
          "Euclidean (sqrt((x1 - x2)^2 + (y1 - y2)^2))" = "euclidean"
        )
      ),
      actionButton(ns("reset_cog"), "Reset / Load Sample Data", class = "btn-default"),
      br(), br(),
      actionButton(ns("calculate"), "Compute Load-Distance & Centre of Gravity", class = "btn-primary"),
      hr(),
      helpText("Double-click cells in Existing Points or Candidate Sites tables to edit coordinates and loads.")
    ),
    mainPanel(
      fluidRow(
        column(7, h4("Existing Facilities / Demand Points"), DTOutput(ns("existingTable"))),
        column(5, h4("Candidate Locations"), DTOutput(ns("candTable")))
      ),
      hr(),
      uiOutput(ns("cog_summary_ui")),
      plotOutput(ns("cogPlot"), height = "360px"),
      br(),
      h4("Candidate Sites & Centre of Gravity — Load-Distance Evaluation"),
      DTOutput(ns("candResultsTable")),
      br(),
      h4("Distance Breakdown (Candidate Sites to Each Existing Point)"),
      DTOutput(ns("distBreakdownTable"))
    )
  )
}

loc_cog_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    exist_rv <- reactiveVal(NULL)
    cand_rv <- reactiveVal(NULL)
    
    init_cog_data <- function(np, nc) {
      if (np == 4 && nc == 3) {
        edf <- data.frame(
          Point = c("Supplier 1", "Supplier 2", "Market A", "Market B"),
          X = c(2, 8, 5, 9),
          Y = c(3, 2, 8, 7),
          Load = c(120, 80, 150, 100),
          stringsAsFactors = FALSE
        )
        cdf <- data.frame(
          Candidate = c("Candidate 1", "Candidate 2", "Candidate 3"),
          X = c(4, 6, 7),
          Y = c(5, 6, 4),
          stringsAsFactors = FALSE
        )
      } else {
        set.seed(202)
        edf <- data.frame(
          Point = paste("Point", seq_len(np)),
          X = sample(1:15, np, replace = TRUE),
          Y = sample(1:15, np, replace = TRUE),
          Load = sample(50:200, np, replace = TRUE),
          stringsAsFactors = FALSE
        )
        cdf <- data.frame(
          Candidate = paste("Candidate", seq_len(nc)),
          X = sample(2:14, nc, replace = TRUE),
          Y = sample(2:14, nc, replace = TRUE),
          stringsAsFactors = FALSE
        )
      }
      exist_rv(edf)
      cand_rv(cdf)
    }
    
    observe({
      if (is.null(exist_rv())) init_cog_data(4, 3)
    })
    
    observeEvent(input$reset_cog, {
      req(input$n_points, input$n_cand)
      init_cog_data(max(2, min(15, as.integer(input$n_points))), max(1, min(10, as.integer(input$n_cand))))
    })
    
    observeEvent(list(input$n_points, input$n_cand), {
      req(input$n_points, input$n_cand)
      np <- max(2, min(15, as.integer(input$n_points)))
      nc <- max(1, min(10, as.integer(input$n_cand)))
      if (!is.null(exist_rv()) && (nrow(exist_rv()) != np || nrow(cand_rv()) != nc)) {
        init_cog_data(np, nc)
      }
    })
    
    output$existingTable <- renderDT({
      df <- exist_rv()
      req(df)
      datatable(df, editable = list(target = "cell"), options = list(dom = "t", pageLength = 20, ordering = FALSE), rownames = FALSE)
    })
    
    observeEvent(input$existingTable_cell_edit, {
      info <- input$existingTable_cell_edit
      df <- exist_rv()
      req(df)
      r <- info$row
      c <- info$col + 1
      if (r >= 1 && r <= nrow(df) && c >= 1 && c <= ncol(df)) {
        if (c == 1) {
          txt <- trimws(as.character(info$value))
          if (nzchar(txt)) df[r, c] <- txt
        } else {
          val <- suppressWarnings(as.numeric(info$value))
          if (!is.na(val) && (c %in% c(2, 3) || val >= 0)) df[r, c] <- val
        }
        exist_rv(df)
      }
    })
    
    output$candTable <- renderDT({
      df <- cand_rv()
      req(df)
      datatable(df, editable = list(target = "cell"), options = list(dom = "t", pageLength = 15, ordering = FALSE), rownames = FALSE)
    })
    
    observeEvent(input$candTable_cell_edit, {
      info <- input$candTable_cell_edit
      df <- cand_rv()
      req(df)
      r <- info$row
      c <- info$col + 1
      if (r >= 1 && r <= nrow(df) && c >= 1 && c <= ncol(df)) {
        if (c == 1) {
          txt <- trimws(as.character(info$value))
          if (nzchar(txt)) df[r, c] <- txt
        } else {
          val <- suppressWarnings(as.numeric(info$value))
          if (!is.na(val)) df[r, c] <- val
        }
        cand_rv(df)
      }
    })
    
    cog_results <- eventReactive(input$calculate, {
      edf <- exist_rv()
      cdf <- cand_rv()
      req(edf, cdf)
      validate(need(sum(edf$Load) > 0, "Total load across existing points must be greater than 0."))
      
      tot_load <- sum(edf$Load)
      cog_x <- sum(edf$Load * edf$X) / tot_load
      cog_y <- sum(edf$Load * edf$Y) / tot_load
      
      calc_dist <- function(x0, y0, x_vec, y_vec) {
        if (input$dist_metric == "rectilinear") {
          abs(x0 - x_vec) + abs(y0 - y_vec)
        } else {
          sqrt((x0 - x_vec)^2 + (y0 - y_vec)^2)
        }
      }
      
      cand_scores <- numeric(nrow(cdf))
      dist_mat <- matrix(0, nrow = nrow(cdf), ncol = nrow(edf), dimnames = list(cdf$Candidate, edf$Point))
      for (k in seq_len(nrow(cdf))) {
        d_vec <- calc_dist(cdf$X[k], cdf$Y[k], edf$X, edf$Y)
        dist_mat[k, ] <- round(d_vec, 3)
        cand_scores[k] <- sum(edf$Load * d_vec)
      }
      
      cog_d <- calc_dist(cog_x, cog_y, edf$X, edf$Y)
      cog_score <- sum(edf$Load * cog_d)
      
      cand_ranks <- rank(cand_scores, ties.method = "min")
      best_cand <- cdf$Candidate[which.min(cand_scores)]
      
      res_df <- data.frame(
        Location = c(cdf$Candidate, "Centre of Gravity (CoG)"),
        X = round(c(cdf$X, cog_x), 4),
        Y = round(c(cdf$Y, cog_y), 4),
        `Load-Distance Score` = round(c(cand_scores, cog_score), 2),
        `Candidate Rank` = c(as.character(cand_ranks), "Reference"),
        check.names = FALSE
      )
      
      breakdown_df <- cbind(Candidate = cdf$Candidate, as.data.frame(dist_mat, check.names = FALSE))
      
      list(
        cog_x = round(cog_x, 4),
        cog_y = round(cog_y, 4),
        cog_score = round(cog_score, 2),
        best_cand = best_cand,
        best_cand_score = round(min(cand_scores), 2),
        metric_label = ifelse(input$dist_metric == "rectilinear", "Rectilinear", "Euclidean"),
        edf = edf,
        cdf = cdf,
        res_df = res_df,
        breakdown_df = breakdown_df
      )
    })
    
    output$cog_summary_ui <- renderUI({
      res <- cog_results()
      req(res)
      tagList(
        h4(paste0(
          "Centre of Gravity: (X* = ", res$cog_x, ", Y* = ", res$cog_y, ") | ",
          res$metric_label, " Load-Distance = ", format(res$cog_score, big.mark = ",")
        )),
        p(strong("Best Candidate Site: "), paste0(
          res$best_cand, " (", res$metric_label, " Load-Distance Score = ", format(res$best_cand_score, big.mark = ","), ")"
        ))
      )
    })
    
    output$cogPlot <- renderPlot({
      res <- cog_results()
      req(res)
      edf <- res$edf
      cdf <- res$cdf
      cog_pt <- data.frame(Label = "Centre of Gravity", X = res$cog_x, Y = res$cog_y)
      
      ggplot() +
        geom_point(data = edf, aes(x = X, y = Y, size = Load), color = "#2c3e50", alpha = 0.8) +
        geom_text(data = edf, aes(x = X, y = Y, label = paste0(Point, " (L=", Load, ")")), vjust = -1.2, size = 3.5) +
        geom_point(data = cdf, aes(x = X, y = Y), color = "#2980b9", shape = 17, size = 4.5) +
        geom_text(data = cdf, aes(x = X, y = Y, label = Candidate), color = "#2980b9", vjust = 1.8, fontface = "bold", size = 3.8) +
        geom_point(data = cog_pt, aes(x = X, y = Y), color = "#c0392b", shape = 18, size = 6) +
        geom_text(data = cog_pt, aes(x = X, y = Y, label = Label), color = "#c0392b", vjust = -1.3, fontface = "bold", size = 4) +
        scale_size_continuous(range = c(3, 9), name = "Load") +
        expand_limits(
          x = c(min(c(edf$X, cdf$X, res$cog_x)) - 1.5, max(c(edf$X, cdf$X, res$cog_x)) + 1.5),
          y = c(min(c(edf$Y, cdf$Y, res$cog_y)) - 1.5, max(c(edf$Y, cdf$Y, res$cog_y)) + 1.5)
        ) +
        labs(title = "Existing Points, Candidate Sites & Centre of Gravity", x = "X Coordinate", y = "Y Coordinate") +
        theme_bw() +
        theme(plot.title = element_text(face = "bold", size = 12, hjust = 0.5))
    })
    
    output$candResultsTable <- renderDT({
      res <- cog_results()
      req(res)
      datatable(res$res_df, options = list(dom = "t", pageLength = 15, ordering = FALSE), rownames = FALSE) %>%
        formatStyle(
          "Candidate Rank",
          target = "row",
          backgroundColor = styleEqual(c("1", "Reference"), c("#d4efdf", "#fcf3cf")),
          fontWeight = styleEqual(c("1", "Reference"), c("bold", "bold"))
        )
    })
    
    output$distBreakdownTable <- renderDT({
      res <- cog_results()
      req(res)
      datatable(res$breakdown_df, options = list(dom = "t", pageLength = 15, ordering = FALSE), rownames = FALSE)
    })
  })
}

# ------------------------------------------------------------------------------
# 3. Sub-Module: Single New Facility (Weighted Median & Weiszfeld Method)
# ------------------------------------------------------------------------------
loc_single_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      numericInput(ns("n_fac"), "Number of existing facilities", value = 5, min = 2, max = 15, step = 1),
      numericInput(ns("tol"), "Weiszfeld convergence tolerance", value = 1e-6, min = 1e-10, max = 1e-1, step = 1e-6),
      numericInput(ns("max_iter"), "Maximum Weiszfeld iterations", value = 100, min = 5, max = 500, step = 10),
      actionButton(ns("reset_single"), "Reset / Load Sample Data", class = "btn-default"),
      br(), br(),
      actionButton(ns("calculate"), "Solve Single New Facility", class = "btn-primary"),
      hr(),
      helpText("Double-click cells in Existing Facilities to edit coordinates (X, Y) and weights (loads).")
    ),
    mainPanel(
      h4("Existing Facilities & Weights"),
      DTOutput(ns("facInputTable")),
      hr(),
      uiOutput(ns("single_summary_ui")),
      plotOutput(ns("singlePlot"), height = "360px"),
      br(),
      h4("1. Rectilinear Minisum Solution — Weighted Median Rule"),
      fluidRow(
        column(6, h5("Sorted X-Coordinates & Cumulative Weights"), DTOutput(ns("medianXTable"))),
        column(6, h5("Sorted Y-Coordinates & Cumulative Weights"), DTOutput(ns("medianYTable")))
      ),
      br(),
      h4("2. Euclidean Minisum Solution — Iterative Weiszfeld Method (from Centre of Gravity)"),
      DTOutput(ns("weiszfeldTable"))
    )
  )
}

loc_single_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    fac_rv <- reactiveVal(NULL)
    
    init_single_data <- function(nf) {
      if (nf == 5) {
        df <- data.frame(
          Facility = c("Facility 1", "Facility 2", "Facility 3", "Facility 4", "Facility 5"),
          X = c(2, 4, 7, 10, 12),
          Y = c(8, 3, 6, 2, 9),
          Weight = c(10, 25, 15, 30, 20),
          stringsAsFactors = FALSE
        )
      } else {
        set.seed(303)
        df <- data.frame(
          Facility = paste("Facility", seq_len(nf)),
          X = sample(1:20, nf, replace = TRUE),
          Y = sample(1:20, nf, replace = TRUE),
          Weight = sample(10:50, nf, replace = TRUE),
          stringsAsFactors = FALSE
        )
      }
      fac_rv(df)
    }
    
    observe({
      if (is.null(fac_rv())) init_single_data(5)
    })
    
    observeEvent(input$reset_single, {
      req(input$n_fac)
      init_single_data(max(2, min(15, as.integer(input$n_fac))))
    })
    
    observeEvent(input$n_fac, {
      req(input$n_fac)
      nf <- max(2, min(15, as.integer(input$n_fac)))
      if (!is.null(fac_rv()) && nrow(fac_rv()) != nf) {
        init_single_data(nf)
      }
    })
    
    output$facInputTable <- renderDT({
      df <- fac_rv()
      req(df)
      datatable(df, editable = list(target = "cell"), options = list(dom = "t", pageLength = 20, ordering = FALSE), rownames = FALSE)
    })
    
    observeEvent(input$facInputTable_cell_edit, {
      info <- input$facInputTable_cell_edit
      df <- fac_rv()
      req(df)
      r <- info$row
      c <- info$col + 1
      if (r >= 1 && r <= nrow(df) && c >= 1 && c <= ncol(df)) {
        if (c == 1) {
          txt <- trimws(as.character(info$value))
          if (nzchar(txt)) df[r, c] <- txt
        } else {
          val <- suppressWarnings(as.numeric(info$value))
          if (!is.na(val) && (c %in% c(2, 3) || val > 0)) df[r, c] <- val
        }
        fac_rv(df)
      }
    })
    
    single_results <- eventReactive(input$calculate, {
      df <- fac_rv()
      req(df, input$tol, input$max_iter)
      validate(
        need(all(df$Weight > 0), "All facility weights must be strictly positive."),
        need(input$tol > 0, "Convergence tolerance must be positive.")
      )
      
      W_tot <- sum(df$Weight)
      half_W <- W_tot / 2
      
      # 1. Rectilinear Weighted Median
      ord_x <- order(df$X)
      df_x <- df[ord_x, ]
      cum_wx <- cumsum(df_x$Weight)
      med_idx_x <- which(cum_wx >= half_W - 1e-9)[1]
      x_rect <- df_x$X[med_idx_x]
      tie_x <- abs(cum_wx[med_idx_x] - half_W) < 1e-9 && med_idx_x < nrow(df_x)
      x_rect_note <- if (tie_x) {
        paste0(x_rect, " (any X in [", x_rect, ", ", df_x$X[med_idx_x + 1], "] is optimal)")
      } else {
        as.character(x_rect)
      }
      
      med_x_table <- data.frame(
        Facility = df_x$Facility,
        X = df_x$X,
        Weight = df_x$Weight,
        `Cumulative Weight` = round(cum_wx, 2),
        `Half-Weight (W/2)` = round(half_W, 2),
        Selected = ifelse(seq_len(nrow(df_x)) == med_idx_x, "Median (X*)", ""),
        check.names = FALSE
      )
      
      ord_y <- order(df$Y)
      df_y <- df[ord_y, ]
      cum_wy <- cumsum(df_y$Weight)
      med_idx_y <- which(cum_wy >= half_W - 1e-9)[1]
      y_rect <- df_y$Y[med_idx_y]
      tie_y <- abs(cum_wy[med_idx_y] - half_W) < 1e-9 && med_idx_y < nrow(df_y)
      y_rect_note <- if (tie_y) {
        paste0(y_rect, " (any Y in [", y_rect, ", ", df_y$Y[med_idx_y + 1], "] is optimal)")
      } else {
        as.character(y_rect)
      }
      
      med_y_table <- data.frame(
        Facility = df_y$Facility,
        Y = df_y$Y,
        Weight = df_y$Weight,
        `Cumulative Weight` = round(cum_wy, 2),
        `Half-Weight (W/2)` = round(half_W, 2),
        Selected = ifelse(seq_len(nrow(df_y)) == med_idx_y, "Median (Y*)", ""),
        check.names = FALSE
      )
      
      rect_cost <- sum(df$Weight * (abs(x_rect - df$X) + abs(y_rect - df$Y)))
      
      # 2. Euclidean Weiszfeld Method starting from Centre of Gravity
      x_curr <- sum(df$Weight * df$X) / W_tot
      y_curr <- sum(df$Weight * df$Y) / W_tot
      cog_x <- x_curr
      cog_y <- y_curr
      
      eucl_cost_fn <- function(x0, y0) {
        sum(df$Weight * sqrt((x0 - df$X)^2 + (y0 - df$Y)^2))
      }
      
      iter_rows <- list()
      iter_rows[[1]] <- data.frame(
        Iteration = 0,
        Note = "Centre of Gravity (Start)",
        X = round(x_curr, 6),
        Y = round(y_curr, 6),
        `Euclidean Weighted Distance` = round(eucl_cost_fn(x_curr, y_curr), 4),
        `Step Change` = NA_real_,
        check.names = FALSE
      )
      
      max_it <- as.integer(input$max_iter)
      tol <- as.numeric(input$tol)
      
      for (k in seq_len(max_it)) {
        dists <- sqrt((x_curr - df$X)^2 + (y_curr - df$Y)^2)
        coincident <- which(dists < 1e-10)
        if (length(coincident) > 0) {
          idx_c <- coincident[1]
          others <- setdiff(seq_len(nrow(df)), idx_c)
          rx <- sum(df$Weight[others] * (df$X[others] - df$X[idx_c]) / dists[others])
          ry <- sum(df$Weight[others] * (df$Y[others] - df$Y[idx_c]) / dists[others])
          r_norm <- sqrt(rx^2 + ry^2)
          if (r_norm <= df$Weight[idx_c] + 1e-10) {
            x_next <- df$X[idx_c]
            y_next <- df$Y[idx_c]
          } else {
            step_len <- (r_norm - df$Weight[idx_c]) / sum(df$Weight[others] / dists[others])
            x_next <- df$X[idx_c] + step_len * (rx / r_norm)
            y_next <- df$Y[idx_c] + step_len * (ry / r_norm)
          }
        } else {
          w_over_d <- df$Weight / dists
          x_next <- sum(w_over_d * df$X) / sum(w_over_d)
          y_next <- sum(w_over_d * df$Y) / sum(w_over_d)
        }
        
        delta <- sqrt((x_next - x_curr)^2 + (y_next - y_curr)^2)
        iter_rows[[length(iter_rows) + 1]] <- data.frame(
          Iteration = k,
          Note = if (delta < tol) "Converged" else "",
          X = round(x_next, 6),
          Y = round(y_next, 6),
          `Euclidean Weighted Distance` = round(eucl_cost_fn(x_next, y_next), 4),
          `Step Change` = round(delta, 8),
          check.names = FALSE
        )
        
        x_curr <- x_next
        y_curr <- y_next
        if (delta < tol) break
      }
      
      weiszfeld_df <- do.call(rbind, iter_rows)
      
      list(
        df = df,
        x_rect = x_rect,
        y_rect = y_rect,
        x_rect_note = x_rect_note,
        y_rect_note = y_rect_note,
        rect_cost = round(rect_cost, 4),
        med_x_table = med_x_table,
        med_y_table = med_y_table,
        cog_x = round(cog_x, 4),
        cog_y = round(cog_y, 4),
        x_eucl = round(x_curr, 4),
        y_eucl = round(y_curr, 4),
        eucl_cost = round(eucl_cost_fn(x_curr, y_curr), 4),
        weiszfeld_df = weiszfeld_df
      )
    })
    
    output$single_summary_ui <- renderUI({
      res <- single_results()
      req(res)
      tagList(
        h4(paste0(
          "Rectilinear Optimum (Weighted Median): X* = ", res$x_rect_note,
          ", Y* = ", res$y_rect_note, " | Minisum Cost = ", format(res$rect_cost, big.mark = ",")
        )),
        h4(paste0(
          "Euclidean Optimum (Weiszfeld): (X* = ", res$x_eucl, ", Y* = ", res$y_eucl,
          ") | Minisum Cost = ", format(res$eucl_cost, big.mark = ","),
          " [Started from Gravity: (", res$cog_x, ", ", res$cog_y, ")]"
        ))
      )
    })
    
    output$singlePlot <- renderPlot({
      res <- single_results()
      req(res)
      df <- res$df
      wdf <- res$weiszfeld_df
      
      sol_pts <- data.frame(
        Solution = c("Centre of Gravity (Start)", "Euclidean Optimum (Weiszfeld)", "Rectilinear Optimum (Median)"),
        X = c(res$cog_x, res$x_eucl, res$x_rect),
        Y = c(res$cog_y, res$y_eucl, res$y_rect),
        stringsAsFactors = FALSE
      )
      
      ggplot() +
        geom_point(data = df, aes(x = X, y = Y, size = Weight), color = "#34495e", alpha = 0.8) +
        geom_text(data = df, aes(x = X, y = Y, label = paste0(Facility, " (w=", Weight, ")")), vjust = -1.2, size = 3.5) +
        geom_path(data = wdf, aes(x = X, y = Y), color = "#c0392b", linetype = "dotted", linewidth = 0.8) +
        geom_point(data = sol_pts, aes(x = X, y = Y, color = Solution, shape = Solution), size = 5) +
        scale_size_continuous(range = c(3, 9), name = "Weight") +
        scale_color_manual(
          name = NULL,
          values = c(
            "Centre of Gravity (Start)" = "#f39c12",
            "Euclidean Optimum (Weiszfeld)" = "#c0392b",
            "Rectilinear Optimum (Median)" = "#27ae60"
          )
        ) +
        scale_shape_manual(
          name = NULL,
          values = c(
            "Centre of Gravity (Start)" = 18,
            "Euclidean Optimum (Weiszfeld)" = 16,
            "Rectilinear Optimum (Median)" = 15
          )
        ) +
        expand_limits(
          x = c(min(c(df$X, sol_pts$X)) - 1.5, max(c(df$X, sol_pts$X)) + 1.5),
          y = c(min(c(df$Y, sol_pts$Y)) - 1.5, max(c(df$Y, sol_pts$Y)) + 1.5)
        ) +
        labs(title = "Single New Facility Locations & Weiszfeld Path", x = "X Coordinate", y = "Y Coordinate") +
        theme_bw() +
        theme(legend.position = "top", plot.title = element_text(face = "bold", size = 12, hjust = 0.5))
    })
    
    output$medianXTable <- renderDT({
      res <- single_results()
      req(res)
      datatable(res$med_x_table, options = list(dom = "t", pageLength = 20, ordering = FALSE), rownames = FALSE) %>%
        formatStyle("Selected", target = "row", backgroundColor = styleEqual("Median (X*)", "#d4efdf"), fontWeight = styleEqual("Median (X*)", "bold"))
    })
    
    output$medianYTable <- renderDT({
      res <- single_results()
      req(res)
      datatable(res$med_y_table, options = list(dom = "t", pageLength = 20, ordering = FALSE), rownames = FALSE) %>%
        formatStyle("Selected", target = "row", backgroundColor = styleEqual("Median (Y*)", "#d4efdf"), fontWeight = styleEqual("Median (Y*)", "bold"))
    })
    
    output$weiszfeldTable <- renderDT({
      res <- single_results()
      req(res)
      datatable(res$weiszfeld_df, options = list(pageLength = 15, dom = "tp", ordering = FALSE), rownames = FALSE) %>%
        formatStyle(
          "Note",
          target = "row",
          backgroundColor = styleEqual(c("Centre of Gravity (Start)", "Converged"), c("#fcf3cf", "#d4efdf")),
          fontWeight = styleEqual(c("Centre of Gravity (Start)", "Converged"), c("bold", "bold"))
        )
    })
  })
}