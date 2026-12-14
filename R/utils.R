read_demand_file <- function(file_input) {
  req(file_input)
  ext <- tolower(tools::file_ext(file_input$name))
  validate(
    need(ext %in% c("xlsx", "xls", "csv"), "Please upload a valid .xlsx, .xls, or .csv file.")
  )
  if (ext == "csv") {
    df <- read.csv(file_input$datapath, stringsAsFactors = FALSE, check.names = FALSE)
    if (ncol(df) == 1) {
      df_semi <- read.csv2(file_input$datapath, stringsAsFactors = FALSE, check.names = FALSE)
      if (ncol(df_semi) > 1) df <- df_semi
    }
    return(as.data.frame(df))
  } else {
    return(as.data.frame(readxl::read_excel(file_input$datapath)))
  }
}

calc_error_metrics <- function(actual, forecast) {
  valid <- !is.na(actual) & !is.na(forecast)
  err <- forecast[valid] - actual[valid]
  mad <- mean(abs(err))
  mse <- mean(err^2)
  non_zero <- actual[valid] != 0
  mape <- if (any(non_zero)) {
    mean(abs(err[non_zero] / actual[valid][non_zero])) * 100
  } else {
    NA_real_
  }
  list(
    mad = round(mad, 2),
    mse = round(mse, 2),
    mape = round(mape, 2)
  )
}

fit_initial_regression <- function(demand) {
  t_idx <- seq_along(demand)
  fit <- lm(demand ~ t_idx)
  coefs <- coef(fit)
  list(
    level = as.numeric(coefs[1]),
    slope = as.numeric(coefs[2])
  )
}