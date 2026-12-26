# =============================================================================
# Zero-inventory (Chase) Plan             (Aggregate Planning > Heuristic plans)
# Nahmias & Olsen Section 3.4; lecture slides "Zero Inventory Plan"
# The workforce changes every period so that production matches net demand:
#   W_t = (net requirement in t) / (K n_t)
# Two whole-worker versions are shown:
#   rounded up          : every period is rounded up on its own
#                         (book Example 3.1 and the slides' table)
#   stock carried over  : the units left over from rounding lower the next net
#                         requirement (worksheet problem 14)
# =============================================================================

# adjust = FALSE: every period is rounded up on its own.
# adjust = TRUE : net requirement = net demand - inventory of the previous period.
ap_chase_workers <- function(s, round_up = FALSE, adjust = FALSE) {
  cum_net <- cumsum(s$net)
  W <- numeric(s$n)
  cum_p <- 0
  for (t in seq_len(s$n)) {
    # Starting inventory that is not used up yet always lowers the requirement;
    # inventory created by rounding only when adjust = TRUE.
    exact_cum_p <- if (t > 1) max(0, cum_net[t - 1]) else 0
    used_before <- if (adjust || !round_up) cum_p else exact_cum_p
    requirement <- max(0, cum_net[t] - used_before)
    if (round_up) {
      W[t] <- ap_whole_workers(s, requirement, t)
      cum_p <- cum_p + ap_output(s, W[t], t)
    } else {
      W[t] <- requirement / s$kn[t]
      cum_p <- cum_p + requirement
    }
  }
  W
}

# Hiring cost above the axis and firing cost below it, by period
ap_plot_smoothing <- function(s, plan, name) {
  change <- diff(c(s$W0, plan$workers))
  hire <- s$costs$hire * pmax(change, 0)
  fire <- -s$costs$fire * pmax(-change, 0)
  area <- ap_plot_area(c("Hiring cost", "Firing cost (below the axis)"), s$periods)
  yr <- range(0, hire, fire)
  if (diff(yr) == 0) yr <- c(0, 1)
  mid <- graphics::barplot(hire, col = "#1B9E77", border = NA, axes = FALSE, space = 0.4, ylim = yr * 1.05)
  ap_y_axis("Cost")
  graphics::barplot(hire, col = "#1B9E77", border = NA, axes = FALSE, space = 0.4, add = TRUE)
  graphics::barplot(fire, col = "#D95F02", border = NA, axes = FALSE, space = 0.4, add = TRUE)
  graphics::abline(h = 0, col = "#3B3B3B")
  graphics::axis(1, at = mid, labels = area$labels, las = area$las, tick = FALSE, line = -0.6, cex.axis = 0.85)
  ap_top_legend(c("Hiring cost", "Firing cost (below the axis)"), area$cols, col = c("#1B9E77", "#D95F02"),
                pch = 15, pt.cex = 1.4)
  ap_title(paste0("Cost of changing the workforce: ", name))
}

chase_plan_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("Zero-inventory (Chase) Plan"),
      ap_setup_info_ui(ns),
      helpText("No extra inputs are needed: the workforce follows net demand in every period."),
      helpText("Whole workers are shown in two ways: every period rounded up on its own (book and",
               "slides), and with the leftover units used in the next period (worksheet).")
    ),
    mainPanel(
      ap_results_ui(ns, extra = plotOutput(ns("smooth_plot"), height = "320px"), method = tagList(
        p("Each period, hire or fire so that production equals the net requirement:"),
        p("$$W_t = \\frac{\\text{net requirement}_t}{K n_t}, \\qquad \\text{net requirement}_t = \\max(0,\\ D'_t - \\text{inventory left over})$$"),
        p("The original plan keeps fractional workers and ends every period with zero inventory",
          "above net demand."),
        p(strong("Rounded up:"), "\\(W_t\\) of every period is rounded up on its own and the extra units",
          "stay in inventory (book Example 3.1 and the table in the slides)."),
        p(strong("Stock carried over:"), "the extra units of a period are subtracted from the net",
          "requirement of the next period before rounding up (worksheet problem 14).")
      ))
    )
  )
}

chase_plan_server <- function(id, setup) {
  moduleServer(id, function(input, output, session) {
    res <- reactive({
      s <- setup()
      plans <- ap_two_plans(s, ap_chase_workers(s), ap_chase_workers(s, TRUE))
      plans[["Whole workers (stock carried over)"]] <-
        ap_evaluate_workforce(s, ap_chase_workers(s, TRUE, adjust = TRUE), whole = TRUE)
      list(title = "Zero-inventory (Chase) Plan", plans = plans,
           notes = c(sprintf("Rounded up: %s workers hired and %s fired in total. Stock carried over: %s hired and %s fired.",
                             ap_num(plans[[2]]$hired), ap_num(plans[[2]]$fired),
                             ap_num(plans[[3]]$hired), ap_num(plans[[3]]$fired)),
                     ap_rounding_note(plans),
                     ap_compare_notes(s, plans[[2]], function(s2) {
                       ap_evaluate_workforce(s2, ap_chase_workers(s2, TRUE), whole = TRUE)
                     })))
    })
    output$smooth_plot <- renderPlot(execOnResize = TRUE, {
      r <- ap_quiet(res())
      ap_plot_smoothing(setup(), r$plans[[2]], names(r$plans)[2])
    })
    ap_results_server(input, output, session, setup, res, "chase_plan")
    res
  })
}
