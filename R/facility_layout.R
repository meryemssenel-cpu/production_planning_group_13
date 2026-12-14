# ==============================================================================
# Facility Layout Module:
# 1. From-To Chart
# 2. Assignment Model (Hungarian Method)
# 3. Pairwise Exchange (CRAFT Idea)
# ==============================================================================

solve_hungarian <- function(cost_mat) {
  n <- nrow(cost_mat)
  u <- numeric(n + 1)
  v <- numeric(n + 1)
  p <- integer(n + 1)
  way <- integer(n + 1)
  
  for (i in seq_len(n)) {
    p[1] <- i
    j0 <- 1L
    minv <- rep(Inf, n + 1)
    used <- rep(FALSE, n + 1)
    repeat {
      used[j0] <- TRUE
      i0 <- p[j0]
      delta <- Inf
      j1 <- 1L
      for (j in 2:(n + 1)) {
        if (!used[j]) {
          cur <- cost_mat[i0, j - 1] - u[i0 + 1] - v[j]
          if (cur < minv[j]) {
            minv[j] <- cur
            way[j] <- j0
          }
          if (minv[j] < delta) {
            delta <- minv[j]
            j1 <- j
          }
        }
      }
      for (j in seq_len(n + 1)) {
        if (used[j]) {
          u[p[j] + 1] <- u[p[j] + 1] + delta
          v[j] <- v[j] - delta
        } else {
          minv[j] <- minv[j] - delta
        }
      }
      j0 <- j1
      if (p[j0] == 0L) break
    }
    repeat {
      j1 <- way[j0]
      p[j0] <- p[j1]
      j0 <- j1
      if (j0 == 1L) break
    }
  }
  
  assign_col <- integer(n)
  for (j in 2:(n + 1)) {
    assign_col[p[j]] <- j - 1L
  }
  assign_col
}

# ------------------------------------------------------------------------------
# 1. Sub-Module: From-To Chart
# ------------------------------------------------------------------------------
fl_from_to_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      numericInput(ns("n_dept"), "Number of departments", value = 4, min = 2, max = 10, step = 1),
      numericInput(ns("unit_cost"), "Cost per unit distance ($)", value = 1, min = 0.01, step = 0.5),
      actionButton(ns("reset_tables"), "Reset / Load Sample Data", class = "btn-default"),
      br(), br(),
      actionButton(ns("calculate"), "Compute From-To Cost Matrix", class = "btn-primary"),
      hr(),
      helpText("Double-click any numeric cell in the Trips or Distance tables to edit values directly.")
    ),
    mainPanel(
      fluidRow(
        column(6, h4("Trips Matrix (From -> To)"), DTOutput(ns("tripsTable"))),
        column(6, h4("Distance Matrix (Units)"), DTOutput(ns("distTable")))
      ),
      br(),
      uiOutput(ns("total_cost_ui")),
      h4("Cost Matrix (Trips x Distance x Unit Cost) — Largest Cells Highlighted"),
      DTOutput(ns("costMatrixTable"))
    )
  )
}

fl_from_to_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    trips_mat <- reactiveVal(NULL)
    dist_mat <- reactiveVal(NULL)
    
    init_matrices <- function(n) {
      depts <- paste("Dept", LETTERS[seq_len(n)])
      if (n == 4) {
        tr <- matrix(c(
          0, 20, 5, 10,
          0, 0, 30, 15,
          10, 5, 0, 25,
          5, 10, 0, 0
        ), nrow = 4, byrow = TRUE, dimnames = list(depts, depts))
        ds <- matrix(c(
          0, 10, 20, 30,
          10, 0, 10, 20,
          20, 10, 0, 10,
          30, 20, 10, 0
        ), nrow = 4, byrow = TRUE, dimnames = list(depts, depts))
      } else {
        tr <- matrix(10, nrow = n, ncol = n, dimnames = list(depts, depts))
        diag(tr) <- 0
        ds <- abs(outer(seq_len(n), seq_len(n), "-")) * 10
        dimnames(ds) <- list(depts, depts)
      }
      trips_mat(tr)
      dist_mat(ds)
    }
    
    observe({
      if (is.null(trips_mat())) init_matrices(4)
    })
    
    observeEvent(input$reset_tables, {
      req(input$n_dept)
      n <- max(2, min(10, as.integer(input$n_dept)))
      init_matrices(n)
    })
    
    observeEvent(input$n_dept, {
      req(input$n_dept)
      n <- max(2, min(10, as.integer(input$n_dept)))
      if (!is.null(trips_mat()) && nrow(trips_mat()) != n) {
        init_matrices(n)
      }
    })
    
    output$tripsTable <- renderDT({
      m <- trips_mat()
      req(m)
      df <- cbind(From = rownames(m), as.data.frame(m))
      datatable(
        df,
        editable = list(target = "cell", disable = list(columns = 0)),
        options = list(dom = "t", pageLength = 15, ordering = FALSE),
        rownames = FALSE
      )
    })
    
    observeEvent(input$tripsTable_cell_edit, {
      info <- input$tripsTable_cell_edit
      m <- trips_mat()
      req(m)
      r <- info$row
      c <- info$col
      val <- suppressWarnings(as.numeric(info$value))
      if (!is.na(val) && val >= 0 && r >= 1 && r <= nrow(m) && c >= 1 && c <= ncol(m)) {
        m[r, c] <- val
        trips_mat(m)
      }
    })
    
    output$distTable <- renderDT({
      m <- dist_mat()
      req(m)
      df <- cbind(From = rownames(m), as.data.frame(m))
      datatable(
        df,
        editable = list(target = "cell", disable = list(columns = 0)),
        options = list(dom = "t", pageLength = 15, ordering = FALSE),
        rownames = FALSE
      )
    })
    
    observeEvent(input$distTable_cell_edit, {
      info <- input$distTable_cell_edit
      m <- dist_mat()
      req(m)
      r <- info$row
      c <- info$col
      val <- suppressWarnings(as.numeric(info$value))
      if (!is.na(val) && val >= 0 && r >= 1 && r <= nrow(m) && c >= 1 && c <= ncol(m)) {
        m[r, c] <- val
        dist_mat(m)
      }
    })
    
    ft_results <- eventReactive(input$calculate, {
      tr <- trips_mat()
      ds <- dist_mat()
      req(tr, ds, input$unit_cost)
      validate(need(input$unit_cost > 0, "Cost per unit distance must be greater than 0."))
      
      cost_m <- round(tr * ds * as.numeric(input$unit_cost), 2)
      row_tot <- round(rowSums(cost_m), 2)
      col_tot <- round(colSums(cost_m), 2)
      grand_tot <- round(sum(cost_m), 2)
      
      full_m <- cbind(cost_m, `Row Total` = row_tot)
      full_m <- rbind(full_m, `Column Total` = c(col_tot, grand_tot))
      
      pos_vals <- sort(unique(as.numeric(cost_m[cost_m > 0])), decreasing = TRUE)
      top_vals <- head(pos_vals, 3)
      
      list(
        full_df = cbind(`From \\ To` = rownames(full_m), as.data.frame(full_m, check.names = FALSE)),
        dept_cols = colnames(cost_m),
        top_vals = top_vals,
        grand_total = grand_tot
      )
    })
    
    output$total_cost_ui <- renderUI({
      res <- ft_results()
      req(res)
      h4(paste0("Total Material Handling Cost: $", format(res$grand_total, big.mark = ",")))
    })
    
    output$costMatrixTable <- renderDT({
      res <- ft_results()
      req(res)
      dt <- datatable(
        res$full_df,
        options = list(dom = "t", pageLength = 15, ordering = FALSE),
        rownames = FALSE
      ) %>%
        formatStyle(
          "Row Total",
          fontWeight = "bold",
          backgroundColor = "#f4f6f7"
        ) %>%
        formatStyle(
          "From \\ To",
          target = "row",
          fontWeight = styleEqual("Column Total", "bold"),
          backgroundColor = styleEqual("Column Total", "#f4f6f7")
        )
      
      if (length(res$top_vals) > 0) {
        dt <- dt %>%
          formatStyle(
            res$dept_cols,
            backgroundColor = styleEqual(res$top_vals, rep("#fadbd8", length(res$top_vals))),
            fontWeight = styleEqual(res$top_vals, rep("bold", length(res$top_vals)))
          )
      }
      dt
    })
  })
}

# ------------------------------------------------------------------------------
# 2. Sub-Module: Assignment Model (Hungarian Method)
# ------------------------------------------------------------------------------
fl_assignment_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      numericInput(ns("n_machines"), "Number of machines", value = 3, min = 1, max = 10, step = 1),
      numericInput(ns("n_locs"), "Number of locations", value = 4, min = 1, max = 10, step = 1),
      actionButton(ns("reset_mat"), "Reset / Load Sample Data", class = "btn-default"),
      br(), br(),
      actionButton(ns("calculate"), "Solve Assignment (Hungarian)", class = "btn-primary"),
      hr(),
      helpText("Double-click any cell to edit cost. Enter 'M' for disallowed machine-location pairs. Dummy machines are added automatically if Locations > Machines.")
    ),
    mainPanel(
      h4("Machine-Location Cost Matrix (Enter numbers or 'M' for forbidden pairs)"),
      DTOutput(ns("assignInputTable")),
      br(),
      uiOutput(ns("assign_summary_ui")),
      h4("Optimal Assignment Schedule"),
      DTOutput(ns("optimalAssignTable")),
      br(),
      h4("Balanced Cost Matrix (Including Any Dummy Rows/Columns)"),
      DTOutput(ns("balancedMatTable"))
    )
  )
}

fl_assignment_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    cost_grid <- reactiveVal(NULL)
    
    init_assign_grid <- function(m, n) {
      r_names <- paste("Machine", seq_len(m))
      c_names <- paste("Location", seq_len(n))
      if (m == 3 && n == 4) {
        mat <- matrix(c(
          "14", "5", "8", "7",
          "2", "M", "6", "5",
          "7", "8", "3", "9"
        ), nrow = 3, byrow = TRUE, dimnames = list(r_names, c_names))
      } else {
        set.seed(42)
        vals <- as.character(sample(4:20, m * n, replace = TRUE))
        mat <- matrix(vals, nrow = m, ncol = n, dimnames = list(r_names, c_names))
      }
      cost_grid(mat)
    }
    
    observe({
      if (is.null(cost_grid())) init_assign_grid(3, 4)
    })
    
    observeEvent(input$reset_mat, {
      req(input$n_machines, input$n_locs)
      m <- max(1, min(10, as.integer(input$n_machines)))
      n <- max(1, min(10, as.integer(input$n_locs)))
      init_assign_grid(m, n)
    })
    
    observeEvent(list(input$n_machines, input$n_locs), {
      req(input$n_machines, input$n_locs)
      m <- max(1, min(10, as.integer(input$n_machines)))
      n <- max(1, min(10, as.integer(input$n_locs)))
      cur <- cost_grid()
      if (!is.null(cur) && (nrow(cur) != m || ncol(cur) != n)) {
        init_assign_grid(m, n)
      }
    })
    
    output$assignInputTable <- renderDT({
      mat <- cost_grid()
      req(mat)
      df <- cbind(Machine = rownames(mat), as.data.frame(mat, stringsAsFactors = FALSE))
      datatable(
        df,
        editable = list(target = "cell", disable = list(columns = 0)),
        options = list(dom = "t", pageLength = 15, ordering = FALSE),
        rownames = FALSE
      )
    })
    
    observeEvent(input$assignInputTable_cell_edit, {
      info <- input$assignInputTable_cell_edit
      mat <- cost_grid()
      req(mat)
      r <- info$row
      c <- info$col
      raw_v <- trimws(as.character(info$value))
      if (r >= 1 && r <= nrow(mat) && c >= 1 && c <= ncol(mat)) {
        if (toupper(raw_v) == "M") {
          mat[r, c] <- "M"
          cost_grid(mat)
        } else {
          num_v <- suppressWarnings(as.numeric(raw_v))
          if (!is.na(num_v) && num_v >= 0) {
            mat[r, c] <- as.character(num_v)
            cost_grid(mat)
          }
        }
      }
    })
    
    assign_results <- eventReactive(input$calculate, {
      mat <- cost_grid()
      req(mat)
      m <- nrow(mat)
      n <- ncol(mat)
      BIG_M <- 1e9
      
      num_mat <- matrix(0, nrow = m, ncol = n)
      for (i in seq_len(m)) {
        for (j in seq_len(n)) {
          cell_str <- trimws(toupper(mat[i, j]))
          if (cell_str == "M" || cell_str == "INF" || cell_str == "") {
            num_mat[i, j] <- BIG_M
          } else {
            v <- suppressWarnings(as.numeric(cell_str))
            validate(need(!is.na(v) && v >= 0, "All cells must be non-negative numbers or 'M'."))
            num_mat[i, j] <- v
          }
        }
      }
      
      r_names <- rownames(mat)
      c_names <- colnames(mat)
      dummy_note <- NULL
      
      if (n > m) {
        n_dummy <- n - m
        dummy_rows <- matrix(0, nrow = n_dummy, ncol = n)
        num_mat <- rbind(num_mat, dummy_rows)
        r_names <- c(r_names, paste("Dummy Machine", seq_len(n_dummy)))
        dummy_note <- paste0("Added ", n_dummy, " dummy machine(s) with 0 assignment cost to balance the matrix.")
      } else if (m > n) {
        n_dummy <- m - n
        dummy_cols <- matrix(0, nrow = m, ncol = n_dummy)
        num_mat <- cbind(num_mat, dummy_cols)
        c_names <- c(c_names, paste("Dummy Location", seq_len(n_dummy)))
        dummy_note <- paste0("Added ", n_dummy, " dummy location(s) with 0 assignment cost to balance the matrix.")
      }
      
      dimnames(num_mat) <- list(r_names, c_names)
      matched_cols <- solve_hungarian(num_mat)
      
      assigned_locs <- c_names[matched_cols]
      assigned_costs <- numeric(length(r_names))
      for (i in seq_along(r_names)) {
        assigned_costs[i] <- num_mat[i, matched_cols[i]]
      }
      
      feasible <- all(assigned_costs < BIG_M / 2)
      total_cost <- if (feasible) round(sum(assigned_costs), 2) else NA_real_
      
      opt_df <- data.frame(
        Machine = r_names,
        `Assigned Location` = assigned_locs,
        `Assignment Cost ($)` = ifelse(assigned_costs >= BIG_M / 2, "M (Infeasible)", round(assigned_costs, 2)),
        check.names = FALSE
      )
      
      disp_mat <- apply(num_mat, c(1, 2), function(x) if (x >= BIG_M / 2) "M" else as.character(round(x, 2)))
      bal_df <- cbind(Machine = r_names, as.data.frame(disp_mat, stringsAsFactors = FALSE))
      
      list(
        feasible = feasible,
        total_cost = total_cost,
        dummy_note = dummy_note,
        opt_df = opt_df,
        bal_df = bal_df
      )
    })
    
    output$assign_summary_ui <- renderUI({
      res <- assign_results()
      req(res)
      tagList(
        if (!is.null(res$dummy_note)) p(strong("Note: "), res$dummy_note),
        if (res$feasible) {
          h4(paste0("Optimal Total Assignment Cost: $", format(res$total_cost, big.mark = ",")))
        } else {
          h4("Warning: No feasible assignment exists without using a forbidden ('M') pair!", style = "color: #c0392b;")
        }
      )
    })
    
    output$optimalAssignTable <- renderDT({
      res <- assign_results()
      req(res)
      datatable(res$opt_df, options = list(dom = "t", pageLength = 15, ordering = FALSE), rownames = FALSE)
    })
    
    output$balancedMatTable <- renderDT({
      res <- assign_results()
      req(res)
      datatable(res$bal_df, options = list(dom = "t", pageLength = 15, ordering = FALSE), rownames = FALSE)
    })
  })
}

# ------------------------------------------------------------------------------
# 3. Sub-Module: Pairwise Exchange (CRAFT Idea)
# ------------------------------------------------------------------------------
compute_craft_cost <- function(coords_df, flow_mat) {
  n <- nrow(coords_df)
  total <- 0
  for (i in seq_len(n)) {
    for (j in seq_len(n)) {
      if (i != j && flow_mat[i, j] != 0) {
        d_rect <- abs(coords_df$X[i] - coords_df$X[j]) + abs(coords_df$Y[i] - coords_df$Y[j])
        total <- total + flow_mat[i, j] * d_rect
      }
    }
  }
  total
}

fl_craft_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      numericInput(ns("n_dept"), "Number of departments", value = 4, min = 2, max = 10, step = 1),
      actionButton(ns("reset_craft"), "Reset / Load Sample Data", class = "btn-default"),
      br(), br(),
      actionButton(ns("calculate"), "Run Pairwise Exchange (CRAFT)", class = "btn-primary"),
      hr(),
      helpText("Double-click cells in Centroids (X, Y) or Flow Matrix to edit. Swaps pairs until no exchange reduces total flow x rectilinear distance.")
    ),
    mainPanel(
      fluidRow(
        column(5, h4("Department Centroids (X, Y)"), DTOutput(ns("coordTable"))),
        column(7, h4("Flow Matrix (From -> To)"), DTOutput(ns("flowTable")))
      ),
      br(),
      uiOutput(ns("craft_summary_ui")),
      fluidRow(
        column(6, h4("Final Department Coordinates"), DTOutput(ns("finalCoordTable"))),
        column(6, plotOutput(ns("layoutPlot"), height = "280px"))
      ),
      br(),
      h4("Candidate Pairwise Exchanges by Iteration"),
      DTOutput(ns("iterDetailsTable"))
    )
  )
}

fl_craft_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    coords_rv <- reactiveVal(NULL)
    flow_rv <- reactiveVal(NULL)
    
    init_craft_data <- function(n) {
      depts <- paste("Dept", LETTERS[seq_len(n)])
      if (n == 4) {
        cdf <- data.frame(
          Department = depts,
          X = c(0, 10, 0, 10),
          Y = c(0, 0, 10, 10),
          stringsAsFactors = FALSE
        )
        fmat <- matrix(c(
          0, 5, 5, 50,
          5, 0, 40, 5,
          5, 40, 0, 5,
          50, 5, 5, 0
        ), nrow = 4, byrow = TRUE, dimnames = list(depts, depts))
      } else {
        cols <- ceiling(sqrt(n))
        cdf <- data.frame(
          Department = depts,
          X = ((seq_len(n) - 1) %% cols) * 10,
          Y = ((seq_len(n) - 1) %/% cols) * 10,
          stringsAsFactors = FALSE
        )
        set.seed(123)
        fmat <- matrix(sample(5:30, n * n, replace = TRUE), nrow = n, dimnames = list(depts, depts))
        diag(fmat) <- 0
      }
      coords_rv(cdf)
      flow_rv(fmat)
    }
    
    observe({
      if (is.null(coords_rv())) init_craft_data(4)
    })
    
    observeEvent(input$reset_craft, {
      req(input$n_dept)
      n <- max(2, min(10, as.integer(input$n_dept)))
      init_craft_data(n)
    })
    
    observeEvent(input$n_dept, {
      req(input$n_dept)
      n <- max(2, min(10, as.integer(input$n_dept)))
      if (!is.null(coords_rv()) && nrow(coords_rv()) != n) {
        init_craft_data(n)
      }
    })
    
    output$coordTable <- renderDT({
      cdf <- coords_rv()
      req(cdf)
      datatable(
        cdf,
        editable = list(target = "cell", disable = list(columns = 0)),
        options = list(dom = "t", pageLength = 15, ordering = FALSE),
        rownames = FALSE
      )
    })
    
    observeEvent(input$coordTable_cell_edit, {
      info <- input$coordTable_cell_edit
      cdf <- coords_rv()
      req(cdf)
      r <- info$row
      c <- info$col + 1
      val <- suppressWarnings(as.numeric(info$value))
      if (!is.na(val) && r >= 1 && r <= nrow(cdf) && c %in% c(2, 3)) {
        cdf[r, c] <- val
        coords_rv(cdf)
      }
    })
    
    output$flowTable <- renderDT({
      fm <- flow_rv()
      req(fm)
      df <- cbind(From = rownames(fm), as.data.frame(fm))
      datatable(
        df,
        editable = list(target = "cell", disable = list(columns = 0)),
        options = list(dom = "t", pageLength = 15, ordering = FALSE),
        rownames = FALSE
      )
    })
    
    observeEvent(input$flowTable_cell_edit, {
      info <- input$flowTable_cell_edit
      fm <- flow_rv()
      req(fm)
      r <- info$row
      c <- info$col
      val <- suppressWarnings(as.numeric(info$value))
      if (!is.na(val) && val >= 0 && r >= 1 && r <= nrow(fm) && c >= 1 && c <= ncol(fm)) {
        fm[r, c] <- val
        flow_rv(fm)
      }
    })
    
    craft_results <- eventReactive(input$calculate, {
      cdf <- coords_rv()
      fm <- flow_rv()
      req(cdf, fm)
      n <- nrow(cdf)
      validate(need(n >= 2, "At least 2 departments are required."))
      
      curr_coords <- cdf
      init_cost <- compute_craft_cost(curr_coords, fm)
      curr_cost <- init_cost
      
      iter_records <- list()
      iter_num <- 0
      
      repeat {
        iter_num <- iter_num + 1
        best_cost <- curr_cost
        best_pair <- NULL
        best_coords <- curr_coords
        
        pairs <- combn(seq_len(n), 2, simplify = FALSE)
        cand_rows <- lapply(pairs, function(pr) {
          i <- pr[1]
          j <- pr[2]
          cand_coords <- curr_coords
          cand_coords[c(i, j), c("X", "Y")] <- curr_coords[c(j, i), c("X", "Y")]
          cand_cost <- compute_craft_cost(cand_coords, fm)
          saving <- round(curr_cost - cand_cost, 2)
          list(
            i = i,
            j = j,
            pair_name = paste(curr_coords$Department[i], "<->", curr_coords$Department[j]),
            cand_cost = round(cand_cost, 2),
            saving = saving,
            coords = cand_coords
          )
        })
        
        for (item in cand_rows) {
          if (item$cand_cost < best_cost - 1e-9) {
            best_cost <- item$cand_cost
            best_pair <- item$pair_name
            best_coords <- item$coords
          }
        }
        
        for (item in cand_rows) {
          selected_flag <- if (!is.null(best_pair) && item$pair_name == best_pair) "Applied (Best)" else "Evaluated"
          iter_records[[length(iter_records) + 1]] <- data.frame(
            Iteration = iter_num,
            `Candidate Pair` = item$pair_name,
            `Current Cost` = round(curr_cost, 2),
            `Cost After Swap` = item$cand_cost,
            `Cost Reduction` = item$saving,
            Status = selected_flag,
            check.names = FALSE
          )
        }
        
        if (is.null(best_pair) || iter_num >= 50) {
          break
        } else {
          curr_cost <- best_cost
          curr_coords <- best_coords
        }
      }
      
      iter_df <- do.call(rbind, iter_records)
      
      list(
        init_cost = round(init_cost, 2),
        final_cost = round(curr_cost, 2),
        iterations = iter_num - 1,
        final_coords = curr_coords,
        iter_df = iter_df
      )
    })
    
    output$craft_summary_ui <- renderUI({
      res <- craft_results()
      req(res)
      h4(paste0(
        "Initial Cost: ", format(res$init_cost, big.mark = ","),
        " -> Final Cost: ", format(res$final_cost, big.mark = ","),
        " (Swaps applied: ", res$iterations, ")"
      ))
    })
    
    output$finalCoordTable <- renderDT({
      res <- craft_results()
      req(res)
      datatable(res$final_coords, options = list(dom = "t", pageLength = 15, ordering = FALSE), rownames = FALSE)
    })
    
    output$layoutPlot <- renderPlot({
      res <- craft_results()
      req(res)
      df <- res$final_coords
      ggplot(df, aes(x = X, y = Y, label = Department)) +
        geom_point(color = "#2980b9", size = 5) +
        geom_text(vjust = -1.1, fontface = "bold", size = 4) +
        expand_limits(
          x = c(min(df$X) - 2, max(df$X) + 2),
          y = c(min(df$Y) - 2, max(df$Y) + 3)
        ) +
        labs(title = "Final Department Centroid Layout", x = "X Coordinate", y = "Y Coordinate") +
        theme_bw() +
        theme(plot.title = element_text(face = "bold", size = 11, hjust = 0.5))
    })
    
    output$iterDetailsTable <- renderDT({
      res <- craft_results()
      req(res)
      datatable(
        res$iter_df,
        options = list(pageLength = 12, dom = "tp", ordering = FALSE),
        rownames = FALSE
      ) %>%
        formatStyle(
          "Status",
          target = "row",
          backgroundColor = styleEqual("Applied (Best)", "#d4efdf"),
          fontWeight = styleEqual("Applied (Best)", "bold")
        )
    })
  })
}