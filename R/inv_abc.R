# ==============================================================================
# Inventory Planning: ABC Analysis Module
# Computes Annual $ Volume, Sorts Items, Assigns A/B/C Classes & Pareto Chart
# ==============================================================================

inv_abc_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      fileInput(
        ns("file1"),
        "Upload item list (.xlsx, .xls, or .csv)",
        accept = c(".xlsx", ".xls", ".csv")
      ),
      uiOutput(ns("abc_col_ui")),
      hr(),
      h5("ABC Classification Thresholds (% of Annual $ Volume)"),
      numericInput(ns("limit_a"), "Class A upper limit (%)", value = 80, min = 1, max = 99, step = 1),
      numericInput(ns("limit_b"), "Class B upper limit (%)", value = 95, min = 2, max = 99.9, step = 1),
      actionButton(ns("calculate"), "Run ABC Analysis", class = "btn-primary"),
      hr(),
      h5("Download Results"),
      downloadButton(ns("download_xlsx"), "Download Excel (.xlsx)"),
      br(), br(),
      downloadButton(ns("download_csv"), "Download CSV (.csv)"),
      hr(),
      helpText("If no file is uploaded, a built-in 10-item sample dataset is loaded automatically so you can test immediately.")
    ),
    mainPanel(
      uiOutput(ns("abc_summary_ui")),
      plotOutput(ns("paretoPlot"), height = "380px"),
      br(),
      h4("Class Summary Breakdown"),
      DTOutput(ns("classSummaryTable")),
      br(),
      h4("Sorted Item Classification Table"),
      DTOutput(ns("abcResultsTable"))
    )
  )
}

inv_abc_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    sample_items <- data.frame(
      Item_Code = paste0("SKU-", sprintf("%03d", 1:10)),
      Annual_Demand = c(1200, 450, 5000, 800, 3200, 150, 6000, 950, 2400, 300),
      Unit_Cost = c(85.0, 190.0, 4.5, 42.0, 6.0, 110.0, 1.2, 18.0, 2.5, 14.0),
      stringsAsFactors = FALSE
    )
    
    uploaded_df <- reactive({
      if (is.null(input$file1)) return(NULL)
      read_inv_file(input$file1)
    })
    
    output$abc_col_ui <- renderUI({
      df <- uploaded_df()
      if (is.null(df)) return(NULL)
      all_cols <- names(df)
      num_cols <- all_cols[sapply(df, is.numeric)]
      non_num <- setdiff(all_cols, num_cols)
      
      def_code <- if (length(non_num) >= 1) non_num[1] else all_cols[1]
      def_dem <- if (length(num_cols) >= 1) num_cols[1] else all_cols[min(2, length(all_cols))]
      def_cost <- if (length(num_cols) >= 2) num_cols[2] else def_dem
      
      tagList(
        selectInput(ns("code_col"), "Item code column", choices = all_cols, selected = def_code),
        selectInput(ns("dem_col"), "Annual demand column", choices = num_cols, selected = def_dem),
        selectInput(ns("cost_col"), "Unit cost column", choices = num_cols, selected = def_cost)
      )
    })
    
    abc_results <- reactive({
      input$calculate
      lim_a <- as.numeric(input$limit_a)
      lim_b <- as.numeric(input$limit_b)
      validate(
        need(!is.na(lim_a) && !is.na(lim_b) && lim_a > 0 && lim_b < 100 && lim_a < lim_b,
             "Class limits must satisfy 0 < Class A Limit < Class B Limit < 100.")
      )
      
      df_in <- uploaded_df()
      if (is.null(df_in)) {
        codes <- sample_items$Item_Code
        dem <- sample_items$Annual_Demand
        ucost <- sample_items$Unit_Cost
      } else {
        req(input$code_col, input$dem_col, input$cost_col)
        codes <- as.character(df_in[[input$code_col]])
        dem <- as.numeric(df_in[[input$dem_col]])
        ucost <- as.numeric(df_in[[input$cost_col]])
      }
      
      validate(
        need(length(codes) >= 1, "At least one item is required."),
        need(all(!is.na(dem)) && all(!is.na(ucost)), "Demand and unit cost cannot contain missing values."),
        need(all(dem >= 0) && all(ucost >= 0), "Annual demand and unit cost must be non-negative.")
      )
      
      ann_vol <- dem * ucost
      tot_vol <- sum(ann_vol)
      validate(need(tot_vol > 0, "Total annual dollar volume must be greater than 0."))
      
      ord <- order(ann_vol, decreasing = TRUE)
      codes <- codes[ord]
      dem <- dem[ord]
      ucost <- ucost[ord]
      ann_vol <- ann_vol[ord]
      
      pct_vol <- (ann_vol / tot_vol) * 100
      cum_vol <- cumsum(ann_vol)
      cum_pct <- (cum_vol / tot_vol) * 100
      prev_cum_pct <- c(0, head(cum_pct, -1))
      
      classes <- ifelse(
        prev_cum_pct < lim_a - 1e-9, "A",
        ifelse(prev_cum_pct < lim_b - 1e-9, "B", "C")
      )
      
      res_df <- data.frame(
        Rank = seq_along(codes),
        `Item Code` = codes,
        `Annual Demand` = round(dem, 2),
        `Unit Cost ($)` = round(ucost, 2),
        `Annual $ Volume` = round(ann_vol, 2),
        `% of $ Volume` = round(pct_vol, 2),
        `Cumulative $ Volume` = round(cum_vol, 2),
        `Cumulative %` = round(cum_pct, 2),
        Class = classes,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      
      n_tot <- nrow(res_df)
      class_levels <- c("A", "B", "C")
      sum_rows <- lapply(class_levels, function(cl) {
        sub <- res_df[res_df$Class == cl, , drop = FALSE]
        cnt <- nrow(sub)
        vol <- sum(sub$`Annual $ Volume`)
        data.frame(
          Class = cl,
          `Item Count` = cnt,
          `% of Items` = round((cnt / n_tot) * 100, 2),
          `Annual $ Volume` = round(vol, 2),
          `% of Annual $ Volume` = round((vol / tot_vol) * 100, 2),
          check.names = FALSE
        )
      })
      sum_df <- do.call(rbind, sum_rows)
      
      list(
        table = res_df,
        summary_table = sum_df,
        total_vol = round(tot_vol, 2),
        lim_a = lim_a,
        lim_b = lim_b
      )
    })
    
    output$abc_summary_ui <- renderUI({
      res <- abc_results()
      req(res)
      st <- res$summary_table
      a_cnt <- st$`Item Count`[st$Class == "A"]
      a_pct <- st$`% of Annual $ Volume`[st$Class == "A"]
      b_cnt <- st$`Item Count`[st$Class == "B"]
      c_cnt <- st$`Item Count`[st$Class == "C"]
      
      tagList(
        h4(paste0("ABC Classification Summary (Total Annual Volume: $", format(res$total_vol, big.mark = ","), ")")),
        p(strong("Policy Summary: "), paste0(
          "Out of ", nrow(res$table), " items, ", a_cnt, " Class A items account for ", a_pct,
          "% of annual dollar volume (followed by ", b_cnt, " Class B and ", c_cnt, " Class C items)."
        ))
      )
    })
    
    output$paretoPlot <- renderPlot({
      res <- abc_results()
      req(res)
      df <- res$table
      df$ItemFactor <- factor(df$`Item Code`, levels = df$`Item Code`)
      max_vol <- max(df$`Annual $ Volume`)
      
      ggplot(df, aes(x = ItemFactor)) +
        geom_col(aes(y = `Annual $ Volume`, fill = Class), alpha = 0.85, width = 0.65) +
        geom_line(aes(y = (`Cumulative %` / 100) * max_vol, group = 1), color = "#2c3e50", linewidth = 1) +
        geom_point(aes(y = (`Cumulative %` / 100) * max_vol), color = "#2c3e50", size = 2.8) +
        geom_hline(yintercept = (res$lim_a / 100) * max_vol, linetype = "dashed", color = "#c0392b", linewidth = 0.7) +
        geom_hline(yintercept = (res$lim_b / 100) * max_vol, linetype = "dotted", color = "#d35400", linewidth = 0.7) +
        scale_fill_manual(values = c("A" = "#e74c3c", "B" = "#f39c12", "C" = "#3498db")) +
        scale_y_continuous(
          name = "Annual $ Volume ($)",
          sec.axis = sec_axis(~ (. / max_vol) * 100, name = "Cumulative % of $ Volume")
        ) +
        labs(
          title = paste0("ABC Pareto Chart (Thresholds: A <= ", res$lim_a, "%, B <= ", res$lim_b, "%)"),
          x = "Item Code (Sorted by Annual $ Volume)"
        ) +
        theme_bw() +
        theme(
          legend.position = "top",
          plot.title = element_text(face = "bold", size = 12, hjust = 0.5),
          axis.text.x = element_text(angle = if (nrow(df) > 8) 35 else 0, hjust = if (nrow(df) > 8) 1 else 0.5)
        )
    })
    
    output$classSummaryTable <- renderDT({
      res <- abc_results()
      req(res)
      datatable(res$summary_table, options = list(dom = "t", pageLength = 5, ordering = FALSE), rownames = FALSE)
    })
    
    output$abcResultsTable <- renderDT({
      res <- abc_results()
      req(res)
      datatable(res$table, options = list(pageLength = 20, dom = "tp", ordering = FALSE), rownames = FALSE) %>%
        formatStyle(
          "Class",
          target = "row",
          backgroundColor = styleEqual(c("A", "B", "C"), c("#fadbd8", "#fcf3cf", "#ebf5fb")),
          fontWeight = styleEqual("A", "bold")
        )
    })
    
    attach_download_handlers(output, "abc_analysis_results", reactive({
      res <- abc_results()
      req(res)
      res$table
    }))
  })
}