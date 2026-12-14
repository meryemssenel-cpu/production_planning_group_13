# ==============================================================================
# Inventory Planning Shared Utilities
# File Reading, Time Unit Conversions, Holding Cost & Excel/CSV Export
# ==============================================================================

read_inv_file <- function(file_input) {
  req(file_input)
  ext <- tolower(tools::file_ext(file_input$name))
  validate(need(ext %in% c("xlsx", "xls", "csv"), "Please upload an .xlsx, .xls, or .csv file."))
  
  if (ext %in% c("xlsx", "xls")) {
    df <- as.data.frame(readxl::read_excel(file_input$datapath), stringsAsFactors = FALSE)
  } else {
    first_line <- readLines(file_input$datapath, n = 1, warn = FALSE)
    sep_char <- if (length(first_line) > 0 && grepl(";", first_line) && !grepl(",", first_line)) ";" else ","
    df <- read.csv(file_input$datapath, sep = sep_char, stringsAsFactors = FALSE, check.names = FALSE)
  }
  validate(need(is.data.frame(df) && nrow(df) >= 1, "Uploaded file is empty."))
  df
}

convert_rate_to_annual <- function(rate, unit, working_days) {
  switch(
    unit,
    "day" = rate * working_days,
    "week" = rate * 52,
    "month" = rate * 12,
    "year" = rate,
    rate
  )
}

convert_time_to_years <- function(val, unit, working_days) {
  switch(
    unit,
    "day" = val / working_days,
    "week" = val / 52,
    "month" = val / 12,
    "year" = val,
    val
  )
}

inv_holding_ui <- function(ns) {
  tagList(
    radioButtons(
      ns("h_mode"),
      "Annual holding cost input method:",
      choices = c(
        "Direct annual holding cost (h per unit-year)" = "direct",
        "Interest rate x Unit cost (I% x c)" = "rate"
      )
    ),
    conditionalPanel(
      condition = "input.h_mode == 'direct'",
      ns = ns,
      numericInput(ns("h_direct"), "Annual holding cost h ($ / unit-year)", value = 4, min = 0.0001, step = 0.5)
    ),
    conditionalPanel(
      condition = "input.h_mode == 'rate'",
      ns = ns,
      numericInput(ns("i_rate"), "Annual holding / interest rate I (%)", value = 20, min = 0.01, max = 500, step = 1)
    )
  )
}

get_annual_holding_cost <- function(input, unit_cost) {
  if (input$h_mode == "direct") {
    validate(need(!is.na(input$h_direct) && input$h_direct > 0, "Holding cost h must be greater than 0."))
    as.numeric(input$h_direct)
  } else {
    validate(
      need(!is.na(input$i_rate) && input$i_rate > 0, "Interest rate I (%) must be greater than 0."),
      need(!is.na(unit_cost) && unit_cost > 0, "Unit cost c must be greater than 0 when using I x c.")
    )
    (as.numeric(input$i_rate) / 100) * as.numeric(unit_cost)
  }
}

xml_escape <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x <- gsub("'", "&apos;", x, fixed = TRUE)
  x
}

excel_col_letter <- function(idx) {
  res <- ""
  while (idx > 0) {
    rem <- (idx - 1) %% 26
    res <- paste0(LETTERS[rem + 1], res)
    idx <- (idx - 1) %/% 26
  }
  res
}

write_minimal_xlsx <- function(df, file) {
  if (requireNamespace("writexl", quietly = TRUE)) {
    writexl::write_xlsx(df, path = file)
    return(invisible(TRUE))
  }
  if (requireNamespace("openxlsx", quietly = TRUE)) {
    openxlsx::write.xlsx(df, file = file, rowNames = FALSE)
    return(invisible(TRUE))
  }
  
  tmp_dir <- tempfile("xlsx_build_")
  dir.create(file.path(tmp_dir, "_rels"), recursive = TRUE)
  dir.create(file.path(tmp_dir, "xl", "_rels"), recursive = TRUE)
  dir.create(file.path(tmp_dir, "xl", "worksheets"), recursive = TRUE)
  
  content_types <- paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">',
    '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>',
    '<Default Extension="xml" ContentType="application/xml"/>',
    '<Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/>',
    '<Override PartName="/xl/worksheets/sheet1.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>',
    '</Types>'
  )
  
  rels_root <- paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">',
    '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/>',
    '</Relationships>'
  )
  
  workbook_xml <- paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<workbook xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" ',
    'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships">',
    '<sheets><sheet name="Results" sheetId="1" r:id="rId1"/></sheets>',
    '</workbook>'
  )
  
  workbook_rels <- paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">',
    '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet1.xml"/>',
    '</Relationships>'
  )
  
  n_cols <- ncol(df)
  n_rows <- nrow(df)
  row_xmls <- character(n_rows + 1)
  
  hdr_cells <- vapply(seq_len(n_cols), function(j) {
    ref <- paste0(excel_col_letter(j), "1")
    paste0('<c r="', ref, '" t="inlineStr"><is><t>', xml_escape(names(df)[j]), '</t></is></c>')
  }, character(1))
  row_xmls[1] <- paste0('<row r="1">', paste(hdr_cells, collapse = ""), '</row>')
  
  for (i in seq_len(n_rows)) {
    r_num <- i + 1
    cells <- vapply(seq_len(n_cols), function(j) {
      ref <- paste0(excel_col_letter(j), r_num)
      val <- df[i, j]
      if (is.numeric(val) && !is.na(val) && is.finite(val)) {
        paste0('<c r="', ref, '"><v>', val, '</v></c>')
      } else {
        paste0('<c r="', ref, '" t="inlineStr"><is><t>', xml_escape(val), '</t></is></c>')
      }
    }, character(1))
    row_xmls[r_num] <- paste0('<row r="', r_num, '">', paste(cells, collapse = ""), '</row>')
  }
  
  sheet_xml <- paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main">',
    '<sheetData>', paste(row_xmls, collapse = ""), '</sheetData>',
    '</worksheet>'
  )
  
  writeLines(content_types, file.path(tmp_dir, "[Content_Types].xml"), useBytes = TRUE)
  writeLines(rels_root, file.path(tmp_dir, "_rels", ".rels"), useBytes = TRUE)
  writeLines(workbook_xml, file.path(tmp_dir, "xl", "workbook.xml"), useBytes = TRUE)
  writeLines(workbook_rels, file.path(tmp_dir, "xl", "_rels", "workbook.xml.rels"), useBytes = TRUE)
  writeLines(sheet_xml, file.path(tmp_dir, "xl", "worksheets", "sheet1.xml"), useBytes = TRUE)
  
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(tmp_dir)
  out_zip <- tempfile(fileext = ".xlsx")
  utils::zip(zipfile = out_zip, files = c("[Content_Types].xml", "_rels", "xl"), flags = "-rq")
  file.copy(out_zip, file, overwrite = TRUE)
}

attach_download_handlers <- function(output, base_name, df_reactive) {
  output$download_csv <- downloadHandler(
    filename = function() paste0(base_name, "_", Sys.Date(), ".csv"),
    content = function(file) {
      df <- df_reactive()
      req(df)
      write.csv(df, file, row.names = FALSE)
    }
  )
  
  output$download_xlsx <- downloadHandler(
    filename = function() paste0(base_name, "_", Sys.Date(), ".xlsx"),
    content = function(file) {
      df <- df_reactive()
      req(df)
      write_minimal_xlsx(df, file)
    }
  )
}