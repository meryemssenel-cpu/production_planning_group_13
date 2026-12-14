library(shiny)
library(readxl)
library(DT)
library(ggplot2)

ui <- navbarPage(
  "Production Planning",
  tabPanel("Learning Curve", learning_curve_ui("learning_curve")),
  navbarMenu(
    "Forecasting",
    "Stationary Series",
    tabPanel("Moving Average", moving_average_ui("moving_average")),
    tabPanel("Weighted Moving Average", weighted_moving_average_ui("weighted_moving_average")),
    tabPanel("Simple Exponential Smoothing", simple_exponential_smoothing_ui("simple_exponential_smoothing")),
    tabPanel("Seasonal Factors (Quick & Dirty)", seasonal_factors_ui("seasonal_factors")),
    "----",
    "Trend Series",
    tabPanel("Holt's Method", holt_method_ui("holt_method")),
    "----",
    "Seasonal Series",
    tabPanel("Seasonal Decomposition (MA)", seasonal_decomposition_ui("seasonal_decomposition")),
    tabPanel("Winters' Method", winters_method_ui("winters_method")),
    "----",
    "Box-Jenkins",
    tabPanel("AR", box_jenkins_ui("bj_ar", "AR")),
    tabPanel("MA", box_jenkins_ui("bj_ma", "MA")),
    tabPanel("ARMA", box_jenkins_ui("bj_arma", "ARMA")),
    tabPanel("ARIMA", box_jenkins_ui("bj_arima", "ARIMA"))
  ),
  navbarMenu(
    "Aggregate Planning",
    "Heuristic Plans",
    tabPanel("Zero-Inventory (Chase) Plan", ap_heuristics_ui("ap_chase", "chase")),
    tabPanel("Constant-Workforce (Level) Plan", ap_heuristics_ui("ap_level", "level")),
    tabPanel("Mixed Plan", ap_heuristics_ui("ap_mixed", "mixed")),
    "----",
    "Optimization & Disaggregation",
    tabPanel("Linear Programming (LP)", ap_lp_ui("ap_lp")),
    tabPanel("Transportation Method", ap_transportation_ui("ap_transport")),
    tabPanel("Disaggregation (Square-Root Rule)", ap_disaggregation_ui("ap_disagg"))
  ),
  navbarMenu(
    "Facility Layout",
    tabPanel("From-To Chart", fl_from_to_ui("fl_from_to")),
    tabPanel("Assignment Model (Hungarian)", fl_assignment_ui("fl_assignment")),
    tabPanel("Pairwise Exchange (CRAFT)", fl_craft_ui("fl_craft"))
  ),
  navbarMenu(
    "Facility Location",
    tabPanel("Weighted Factor Rating & Break-Even", loc_factor_be_ui("loc_factor_be")),
    tabPanel("Load-Distance & Centre of Gravity", loc_cog_ui("loc_cog")),
    tabPanel("Single New Facility (Median & Weiszfeld)", loc_single_ui("loc_single"))
  ),
  navbarMenu(
    "Inventory Planning",
    tabPanel("ABC Analysis", inv_abc_ui("inv_abc")),
    tabPanel("EOQ & Reorder Point", inv_eoq_ui("inv_eoq")),
    tabPanel("Production Lot Size (EPQ)", inv_epq_ui("inv_epq")),
    tabPanel("All-Units Quantity Discount", inv_discount_ui("inv_discount")),
    tabPanel("Single Period (Newsvendor)", inv_newsvendor_ui("inv_newsvendor"))
  )
)

server <- function(input, output, session) {
  learning_curve_server("learning_curve")
  moving_average_server("moving_average")
  weighted_moving_average_server("weighted_moving_average")
  simple_exponential_smoothing_server("simple_exponential_smoothing")
  seasonal_factors_server("seasonal_factors")
  holt_method_server("holt_method")
  seasonal_decomposition_server("seasonal_decomposition")
  winters_method_server("winters_method")
  box_jenkins_server("bj_ar", "AR")
  box_jenkins_server("bj_ma", "MA")
  box_jenkins_server("bj_arma", "ARMA")
  box_jenkins_server("bj_arima", "ARIMA")
  ap_heuristics_server("ap_chase", "chase")
  ap_heuristics_server("ap_level", "level")
  ap_heuristics_server("ap_mixed", "mixed")
  ap_lp_server("ap_lp")
  ap_transportation_server("ap_transport")
  ap_disaggregation_server("ap_disagg")
  fl_from_to_server("fl_from_to")
  fl_assignment_server("fl_assignment")
  fl_craft_server("fl_craft")
  loc_factor_be_server("loc_factor_be")
  loc_cog_server("loc_cog")
  loc_single_server("loc_single")
  inv_abc_server("inv_abc")
  inv_eoq_server("inv_eoq")
  inv_epq_server("inv_epq")
  inv_discount_server("inv_discount")
  inv_newsvendor_server("inv_newsvendor")
}

shinyApp(ui, server)