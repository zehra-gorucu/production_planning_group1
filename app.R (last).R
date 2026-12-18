library(shiny)

ui <- navbarPage("Production Planning",
                 tabPanel("Learning Curve", learning_ui("learning")),
                 navbarMenu("Forecasting",
                            "Stationary series",
                            tabPanel("Moving Average", moving_average_ui("moving_average")),
                            tabPanel("Weighted Moving Average", weighted_ma_ui("weighted_ma")),
                            tabPanel("Simple Exponential Smoothing", exp_smoothing_ui("exp_smoothing")),
                            tabPanel("Seasonal Factors (quick and dirty)", seasonal_factors_ui("seasonal_factors")),
                            "----",
                            "Trend series",
                            tabPanel("Holt's Method", holt_ui("holt")),
                            "----",
                            "Seasonal series",
                            tabPanel("Seasonal Decomposition", seasonal_decomposition_ui("seasonal_decomposition")),
                            tabPanel("Winters' Method", winters_ui("winters")),
                            "----",
                            "Box-Jenkins",
                            tabPanel("AR, MA, ARMA and ARIMA", box_jenkins_ui("box_jenkins"))
                 ),
                 navbarMenu("Aggregate Planning",
                            "Data and costs",
                            tabPanel("Plan Setup", ap_setup_ui("ap_setup")),
                            "----",
                            "Heuristic plans",
                            tabPanel("Zero-inventory (Chase) Plan", chase_plan_ui("chase_plan")),
                            tabPanel("Constant-workforce (Level) Plan", level_plan_ui("level_plan")),
                            tabPanel("Mixed Plan", mixed_plan_ui("mixed_plan")),
                            "----",
                            "Optimization",
                            tabPanel("Linear Programming", linear_programming_ui("linear_programming")),
                            tabPanel("Transportation Method", transportation_method_ui("transportation_method")),
                            "----",
                            "Disaggregation",
                            tabPanel("Square-root Disaggregation", disaggregation_ui("disaggregation"))
                 ),
                 inventory_menu(),
                 navbarMenu("Facility Layout",
                            tabPanel("From-to Chart", from_to_chart_ui("from_to_chart")),
                            tabPanel("Assignment Model (Hungarian Method)", hungarian_method_ui("hungarian_method")),
                            tabPanel("Pairwise Exchange (CRAFT Idea)", pairwise_exchange_ui("pairwise_exchange"))
                 ),
                 navbarMenu("Facility Location",
                            tabPanel("Weighted Factor Rating", weighted_factor_rating_ui("weighted_factor_rating")),
                            tabPanel("Break-even Analysis", break_even_analysis_ui("break_even_analysis")),
                            tabPanel("Load-Distance and Centre of Gravity", load_distance_ui("load_distance")),
                            tabPanel("Single New Facility (Weighted Median and Weiszfeld)", single_facility_ui("single_facility"))
                 )
)

server <- function(input, output, session) {
  learning_server("learning")
  moving_average_server("moving_average")
  weighted_ma_server("weighted_ma")
  exp_smoothing_server("exp_smoothing")
  holt_server("holt")
  seasonal_factors_server("seasonal_factors")
  seasonal_decomposition_server("seasonal_decomposition")
  winters_server("winters")
  box_jenkins_server("box_jenkins")
  # Aggregate planning: one setup (data, K, costs) shared by every method
  ap <- ap_setup_server("ap_setup")
  chase <- chase_plan_server("chase_plan", ap)
  level <- level_plan_server("level_plan", ap)
  mixed <- mixed_plan_server("mixed_plan", ap)
  lp <- linear_programming_server("linear_programming", ap)
  transportation_method_server("transportation_method", ap)
  disaggregation_server("disaggregation", ap,
                        list("Chase plan" = chase, "Level plan" = level,
                             "Mixed plan" = mixed, "Linear programming" = lp))
  inventory_server()
  # Facility layout
  from_to_chart_server("from_to_chart")
  hungarian_method_server("hungarian_method")
  pairwise_exchange_server("pairwise_exchange")
  # Facility location
  weighted_factor_rating_server("weighted_factor_rating")
  break_even_analysis_server("break_even_analysis")
  load_distance_server("load_distance")
  single_facility_server("single_facility")
}

shinyApp(ui, server)


