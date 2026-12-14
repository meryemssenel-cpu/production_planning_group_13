ap_data_inputs_ui <- function(ns) {
  tagList(
    fileInput(
      ns("file1"),
      "Upload data file (.xlsx, .xls, or .csv)",
      accept = c(".xlsx", ".xls", ".csv")
    ),
    uiOutput(ns("col_mapping_ui")),
    hr(),
    h5("Productivity (K: units per worker per day)"),
    radioButtons(
      ns("k_mode"),
      NULL,
      choices = c(
        "Enter K directly" = "direct",
        "Compute K from past data" = "past"
      ),
      inline = TRUE
    ),
    conditionalPanel(
      condition = "input.k_mode == 'direct'",
      ns = ns,
      numericInput(ns("k_direct"), "K (units / worker-day)", value = 20, min = 0.01, step = 1)
    ),
    conditionalPanel(
      condition = "input.k_mode == 'past'",
      ns = ns,
      numericInput(ns("past_units"), "Past units produced", value = 4000, min = 1, step = 100),
      numericInput(ns("past_workers"), "Past number of workers", value = 10, min = 1, step = 1),
      numericInput(ns("past_days"), "Past working days", value = 20, min = 1, step = 1)
    ),
    hr(),
    h5("Plant & Inventory Parameters"),
    numericInput(ns("w0"), "Starting workforce (workers)", value = 10, min = 0, step = 1),
    numericInput(ns("i0"), "Starting inventory (units)", value = 0, min = 0, step = 10),
    numericInput(ns("iT"), "Ending inventory target (units)", value = 0, min = 0, step = 10),
    hr(),
    h5("Unit Cost Parameters ($)"),
    numericInput(ns("c_hire"), "Hiring cost ($ / worker)", value = 500, min = 0, step = 10),
    numericInput(ns("c_fire"), "Firing cost ($ / worker)", value = 750, min = 0, step = 10),
    numericInput(ns("c_hold"), "Holding cost ($ / unit-period)", value = 5, min = 0, step = 0.5),
    numericInput(ns("c_reg"), "Regular time cost ($ / unit)", value = 20, min = 0, step = 1),
    numericInput(ns("c_ot"), "Overtime cost ($ / unit)", value = 30, min = 0, step = 1),
    numericInput(ns("c_sub"), "Subcontracting cost ($ / unit)", value = 35, min = 0, step = 1)
  )
}

ap_setup_data_server <- function(input, output, session) {
  ns <- session$ns
  
  raw_data <- reactive({
    read_demand_file(input$file1)
  })
  
  output$col_mapping_ui <- renderUI({
    df <- raw_data()
    req(df)
    all_cols <- names(df)
    num_cols <- all_cols[sapply(df, is.numeric)]
    non_num_cols <- setdiff(all_cols, num_cols)
    
    default_period <- if (length(non_num_cols) > 0) non_num_cols[1] else all_cols[1]
    default_demand <- if (length(num_cols) >= 1) num_cols[1] else all_cols[min(2, length(all_cols))]
    default_days <- if (length(num_cols) >= 2) num_cols[2] else default_demand
    
    tagList(
      selectInput(ns("period_col"), "Period names column",
                  choices = c("Auto-generate (Period 1..T)" = ".auto", all_cols),
                  selected = default_period),
      selectInput(ns("demand_col"), "Demand forecast column",
                  choices = num_cols, selected = default_demand),
      selectInput(ns("days_col"), "Working days column",
                  choices = num_cols, selected = default_days)
    )
  })
  
  plan_data <- reactiveVal(NULL)
  
  observeEvent(list(raw_data(), input$period_col, input$demand_col, input$days_col), {
    df <- raw_data()
    req(df, input$demand_col, input$days_col)
    req(input$demand_col %in% names(df), input$days_col %in% names(df))
    
    dem <- as.numeric(df[[input$demand_col]])
    days <- as.numeric(df[[input$days_col]])
    valid_rows <- !is.na(dem) & !is.na(days)
    dem <- dem[valid_rows]
    days <- days[valid_rows]
    n <- length(dem)
    req(n >= 1)
    
    if (!is.null(input$period_col) && input$period_col != ".auto" && input$period_col %in% names(df)) {
      per <- as.character(df[[input$period_col]])[valid_rows]
    } else {
      per <- paste("Period", seq_len(n))
    }
    
    plan_data(data.frame(
      Period = per,
      Demand = dem,
      WorkingDays = days,
      stringsAsFactors = FALSE
    ))
  })
  
  output$editable_input_table <- renderDT({
    df <- plan_data()
    req(df)
    colnames(df) <- c("Period Name (double-click to edit)", "Demand Forecast", "Working Days")
    datatable(
      df,
      editable = list(target = "cell", disable = list(columns = c(1, 2))),
      options = list(dom = "t", pageLength = 50, ordering = FALSE),
      rownames = FALSE
    )
  })
  
  observeEvent(input$editable_input_table_cell_edit, {
    info <- input$editable_input_table_cell_edit
    df <- plan_data()
    req(df)
    row_idx <- info$row
    col_idx <- info$col + 1
    if (col_idx == 1 && row_idx >= 1 && row_idx <= nrow(df)) {
      new_val <- trimws(as.character(info$value))
      if (nzchar(new_val)) {
        df[row_idx, 1] <- new_val
        plan_data(df)
      }
    }
  })
  
  k_value <- reactive({
    if (input$k_mode == "direct") {
      validate(need(!is.na(input$k_direct) && input$k_direct > 0, "Productivity K must be greater than 0."))
      as.numeric(input$k_direct)
    } else {
      validate(
        need(!is.na(input$past_units) && input$past_units > 0, "Past units produced must be > 0."),
        need(!is.na(input$past_workers) && input$past_workers > 0, "Past workers must be > 0."),
        need(!is.na(input$past_days) && input$past_days > 0, "Past working days must be > 0.")
      )
      as.numeric(input$past_units) / (as.numeric(input$past_workers) * as.numeric(input$past_days))
    }
  })
  
  costs_and_plant <- reactive({
    validate(
      need(!is.na(input$w0) && input$w0 >= 0, "Starting workforce must be >= 0."),
      need(!is.na(input$i0) && input$i0 >= 0, "Starting inventory must be >= 0."),
      need(!is.na(input$iT) && input$iT >= 0, "Ending inventory target must be >= 0."),
      need(!is.na(input$c_hire) && input$c_hire >= 0, "Hiring cost must be >= 0."),
      need(!is.na(input$c_fire) && input$c_fire >= 0, "Firing cost must be >= 0."),
      need(!is.na(input$c_hold) && input$c_hold >= 0, "Holding cost must be >= 0."),
      need(!is.na(input$c_reg) && input$c_reg >= 0, "Regular time cost must be >= 0."),
      need(!is.na(input$c_ot) && input$c_ot >= 0, "Overtime cost must be >= 0."),
      need(!is.na(input$c_sub) && input$c_sub >= 0, "Subcontracting cost must be >= 0.")
    )
    list(
      w0 = as.numeric(input$w0),
      i0 = as.numeric(input$i0),
      iT = as.numeric(input$iT),
      c_hire = as.numeric(input$c_hire),
      c_fire = as.numeric(input$c_fire),
      c_hold = as.numeric(input$c_hold),
      c_reg = as.numeric(input$c_reg),
      c_ot = as.numeric(input$c_ot),
      c_sub = as.numeric(input$c_sub)
    )
  })
  
  list(
    plan_data = plan_data,
    k_value = k_value,
    params = costs_and_plant
  )
}

compute_net_demand <- function(demand, i0, iT) {
  n <- length(demand)
  cum_gross <- cumsum(demand)
  cum_net <- pmax(0, cum_gross - i0)
  cum_net[n] <- max(0, cum_gross[n] - i0 + iT)
  net_d <- c(cum_net[1], diff(cum_net))
  list(net_demand = net_d, cum_net_demand = cum_net)
}

build_plan_summary <- function(periods, days, demand, net_demand, workers, prod_reg, params,
                               overtime = NULL, subcontract = NULL, idle_cost_unit = 0, K = NULL) {
  n <- length(demand)
  if (is.null(overtime)) overtime <- rep(0, n)
  if (is.null(subcontract)) subcontract <- rep(0, n)
  
  prev_w <- c(params$w0, workers[-n])
  hired <- pmax(0, workers - prev_w)
  fired <- pmax(0, prev_w - workers)
  
  total_supply <- prod_reg + overtime + subcontract
  inv <- numeric(n)
  curr_inv <- params$i0
  for (t in seq_len(n)) {
    curr_inv <- curr_inv + total_supply[t] - demand[t]
    inv[t] <- curr_inv
  }
  
  cost_hiring <- sum(hired) * params$c_hire
  cost_firing <- sum(fired) * params$c_fire
  cost_holding <- sum(pmax(0, inv)) * params$c_hold
  cost_regular <- sum(prod_reg) * params$c_reg
  cost_overtime <- sum(overtime) * params$c_ot
  cost_subcontract <- sum(subcontract) * params$c_sub
  
  idle_units <- if (!is.null(K) && idle_cost_unit > 0) {
    pmax(0, K * days * workers - prod_reg)
  } else {
    rep(0, n)
  }
  cost_idle <- sum(idle_units) * idle_cost_unit
  
  total_cost <- cost_hiring + cost_firing + cost_holding + cost_regular +
    cost_overtime + cost_subcontract + cost_idle
  
  plan_df <- data.frame(
    Period = periods,
    `Working Days` = days,
    Demand = round(demand, 2),
    `Net Demand` = round(net_demand, 2),
    Workers = round(workers, 2),
    Hired = round(hired, 2),
    Fired = round(fired, 2),
    `Regular Prod.` = round(prod_reg, 2),
    Overtime = round(overtime, 2),
    Subcontract = round(subcontract, 2),
    `Ending Inv.` = round(inv, 2),
    `Cum. Prod.` = round(cumsum(total_supply), 2),
    check.names = FALSE
  )
  
  cost_breakdown <- c(
    "Hiring Cost" = round(cost_hiring, 2),
    "Firing Cost" = round(cost_firing, 2),
    "Inventory Holding Cost" = round(cost_holding, 2),
    "Regular Time Production Cost" = round(cost_regular, 2),
    "Overtime Cost" = round(cost_overtime, 2),
    "Subcontracting Cost" = round(cost_subcontract, 2),
    "Idle Time Cost" = round(cost_idle, 2),
    "Total Cost" = round(total_cost, 2)
  )
  
  list(
    table = plan_df,
    costs = cost_breakdown,
    cum_prod = cumsum(total_supply)
  )
}

plot_cumulative_ap <- function(periods, cum_net_demand, cum_prod_orig, cum_prod_int, title_text) {
  n <- length(periods)
  idx <- seq_len(n)
  
  df_plot <- rbind(
    data.frame(Idx = idx, Value = cum_net_demand, Series = "Cumulative Net Demand"),
    data.frame(Idx = idx, Value = cum_prod_orig, Series = "Cumulative Production (Original)"),
    data.frame(Idx = idx, Value = cum_prod_int, Series = "Cumulative Production (Whole Workers)")
  )
  
  ggplot(df_plot, aes(x = Idx, y = Value, color = Series, linetype = Series, shape = Series)) +
    geom_line(linewidth = 0.9) +
    geom_point(size = 2.5) +
    scale_x_continuous(breaks = idx, labels = periods) +
    scale_color_manual(
      name = NULL,
      values = c(
        "Cumulative Net Demand" = "#555555",
        "Cumulative Production (Original)" = "#2980b9",
        "Cumulative Production (Whole Workers)" = "#d35400"
      )
    ) +
    scale_linetype_manual(
      name = NULL,
      values = c(
        "Cumulative Net Demand" = "solid",
        "Cumulative Production (Original)" = "dashed",
        "Cumulative Production (Whole Workers)" = "dotdash"
      )
    ) +
    scale_shape_manual(
      name = NULL,
      values = c(
        "Cumulative Net Demand" = 16,
        "Cumulative Production (Original)" = 17,
        "Cumulative Production (Whole Workers)" = 15
      )
    ) +
    labs(
      title = title_text,
      x = "Period",
      y = "Cumulative Units"
    ) +
    theme_bw() +
    theme(
      legend.position = "top",
      plot.title = element_text(face = "bold", size = 12, hjust = 0.5),
      axis.text.x = element_text(angle = if (n > 8) 30 else 0, hjust = if (n > 8) 1 else 0.5)
    )
}