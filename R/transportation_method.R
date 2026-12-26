# =============================================================================
# Transportation Method                    (Aggregate Planning > Optimization)
# Lecture slides "Transportation method for aggregate planning"; worksheet problem 17
# Sources: regular time, overtime and subcontracting of every period.
# Destinations: the net demand of every period plus an "Excess capacity" column.
# Cost of producing in period i for period j (j >= i):
#     unit cost of the source + holding cost x (j - i)
# Production cannot be used before it is made (no backorders), so cells with
# j < i are not allowed. Two solutions are shown: the north-west corner
# starting solution and the cheapest-cell-first (optimal) solution. A linear
# programming solution of the same tableau is computed as a check.
# =============================================================================

# Net demand without a negative first period: starting stock that exceeds
# period 1 demand is carried to the next periods.
ap_transport_demand <- function(s) {
  d <- s$demand
  d[length(d)] <- d[length(d)] + s$IT
  stock <- s$I0
  for (t in seq_along(d)) {
    use <- min(stock, d[t])
    d[t] <- d[t] - use
    stock <- stock - use
  }
  d
}

ap_transport_build <- function(s, rt_cap, ot_cap, sc_cap, rt_cost) {
  n <- s$n
  modes <- c("Regular time", "Overtime", "Subcontracting")
  unit <- c(rt_cost, s$costs$ot, s$costs$sc)
  period <- rep(seq_len(n), each = 3)
  mode <- rep(modes, times = n)
  supply <- as.vector(rbind(rt_cap, ot_cap, sc_cap))
  demand <- ap_transport_demand(s)
  cost <- outer(seq_along(period), seq_len(n), function(r, j) {
    ifelse(j >= period[r], unit[match(mode[r], modes)] + s$costs$hold * (j - period[r]), NA)
  })
  cum_supply <- cumsum(tapply(supply, period, sum))
  short <- which(cum_supply + 1e-6 < cumsum(demand))
  if (length(short)) {
    stop(sprintf(paste("Not enough capacity: by %s the total capacity is %s units but the cumulative net demand is %s units.",
                       "Backorders are not allowed, so please raise a capacity."),
                 s$periods[short[1]], ap_num(cum_supply[short[1]]), ap_num(cumsum(demand)[short[1]])))
  }
  list(period = period, mode = mode, supply = supply, demand = demand, cost = cost,
       excess = max(0, sum(supply) - sum(demand)), unit = setNames(unit, modes))
}

# A = units in each cell, step = order in which the cells are filled
ap_northwest <- function(tp) {
  nr <- length(tp$supply); nc <- length(tp$demand)
  A <- step <- matrix(0, nr, nc + 1)
  rs <- tp$supply; rd <- c(tp$demand, tp$excess)
  i <- 1; j <- 1
  while (i <= nr && j <= nc + 1) {
    q <- min(rs[i], rd[j])
    if (q > 1e-9) step[i, j] <- max(step) + 1
    A[i, j] <- A[i, j] + q
    rs[i] <- rs[i] - q; rd[j] <- rd[j] - q
    if (rs[i] <= 1e-9) i <- i + 1 else j <- j + 1
  }
  list(A = A, step = step)
}

# Cheapest cell first (worksheet problem 17): always fill the cheapest open cell of
# the whole tableau. Equal costs: the earlier demand period, then the upper row.
# What is left of each source goes to the excess column.
ap_cheapest <- function(tp) {
  nr <- length(tp$supply); nc <- length(tp$demand)
  A <- step <- matrix(0, nr, nc + 1)
  rs <- tp$supply; rd <- tp$demand
  cells <- which(!is.na(tp$cost), arr.ind = TRUE)
  cells <- cells[order(round(tp$cost[cells], 9), cells[, 2], cells[, 1]), , drop = FALSE]
  for (k in seq_len(nrow(cells))) {
    r <- cells[k, 1]; j <- cells[k, 2]
    q <- min(rs[r], rd[j])
    if (q <= 1e-9) next
    A[r, j] <- q
    step[r, j] <- max(step) + 1
    rs[r] <- rs[r] - q; rd[j] <- rd[j] - q
  }
  A[, nc + 1] <- rs
  list(A = A, step = step)
}

# Linear programming solution of the tableau, used only to check the optimum.
ap_transport_exact <- function(tp) {
  big <- 1000 * max(1, tp$cost, na.rm = TRUE)      # forbidden cells
  C <- cbind(ifelse(is.na(tp$cost), big, tp$cost), 0)
  # integers = NULL: capacities K n_t W_t are usually fractional, and
  # lp.transport would otherwise treat every cell as an integer variable.
  fit <- lpSolve::lp.transport(C, "min", rep("=", length(tp$supply)), tp$supply,
                               rep("=", ncol(C)), c(tp$demand, sum(tp$supply) - sum(tp$demand)), integers = NULL)
  if (fit$status != 0) return(NULL)
  fit$solution
}

ap_transport_cost <- function(tp, A) {
  n <- length(tp$demand)
  C <- tp$cost
  C[is.na(C)] <- 0
  sum(A[, seq_len(n)] * C)
}

# Plan table and cost items for one allocation.
ap_transport_plan <- function(s, tp, fill, workers, rt_cost) {
  n <- s$n
  A <- fill$A
  used <- rowSums(A[, seq_len(n), drop = FALSE])
  by_mode <- function(m) vapply(seq_len(n), function(t) sum(used[tp$period == t & tp$mode == m]), numeric(1))
  rt <- by_mode("Regular time"); ot <- by_mode("Overtime"); sc <- by_mode("Subcontracting")
  production <- rt + ot + sc
  inv <- s$I0 + cumsum(production - s$demand)
  tab <- data.frame(Period = s$periods, Demand = s$demand, "Net demand" = tp$demand,
                    check.names = FALSE)
  H <- F <- rep(0, n)
  if (!is.null(workers)) {
    prevW <- c(s$W0, workers[-n])
    H <- pmax(workers - prevW, 0)
    F <- pmax(prevW - workers, 0)
    tab$Workers <- workers
    tab$Hired <- H
    tab$Fired <- F
  }
  tab[["Regular time"]] <- rt
  tab[["Overtime"]] <- ot
  tab[["Subcontracted"]] <- sc
  tab[["Total production"]] <- production
  tab[["Cumulative production"]] <- cumsum(production)
  tab[["Cumulative net demand"]] <- cumsum(tp$demand)
  tab[["Ending inventory"]] <- inv
  payroll <- !is.null(workers) && identical(s$costs$reg_basis, "worker_day")
  items <- c("Hiring" = s$costs$hire * sum(H), "Firing" = s$costs$fire * sum(F),
             "Holding" = s$costs$hold * sum(pmax(inv, 0)),
             "Regular time" = if (payroll) s$costs$reg * sum(workers * s$days) else rt_cost * sum(rt),
             "Overtime" = s$costs$ot * sum(ot), "Subcontracting" = s$costs$sc * sum(sc))
  if (is.null(workers)) items <- items[-(1:2)]
  list(table = tab, production = production, costs = items, allocation = A, step = fill$step, tp = tp,
       inventory = inv, workers = workers,
       sources = rbind("Regular time" = rt, "Overtime" = ot, "Subcontracting" = sc))
}

# ---- Graphs ---------------------------------------------------------------------------

ap_transport_rows <- function(s, tp) {
  short <- c("Regular time" = "Regular", "Overtime" = "Overtime", "Subcontracting" = "Subcontr.")
  paste(ap_short_names(s$periods[tp$period]), short[tp$mode])
}

# Tableau as a heat map: the darker the cell, the more units it carries.
ap_plot_heatmap <- function(s, plan, name) {
  tp <- plan$tp
  A <- plan$allocation
  nr <- nrow(A); nc <- ncol(A)
  names_up <- nc > 8                           # many periods: names written vertically
  graphics::par(mar = c(1, 11, if (names_up) 9 else 5, 1))
  graphics::plot(NA, xlim = c(0.5, nc + 0.5), ylim = c(nr + 0.5, 0.5), axes = FALSE, xlab = "", ylab = "",
                 xaxs = "i", yaxs = "i")
  shade <- grDevices::colorRampPalette(c("#DCE9F3", "#2C7BB6"))(100)
  top <- max(A[, -nc], 1)
  size <- if (names_up) 0.65 else 0.85
  for (i in seq_len(nr)) for (j in seq_len(nc)) {
    closed <- j < nc && is.na(tp$cost[i, j])
    level <- min(1, A[i, j] / top)
    col <- if (closed) "#E5E5E5" else if (A[i, j] <= 1e-9) "white" else if (j == nc) "#F6D5B8" else shade[max(1, ceiling(100 * level))]
    graphics::rect(j - 0.5, i - 0.5, j + 0.5, i + 0.5, col = col, border = "white")
    if (A[i, j] > 1e-9) {
      graphics::text(j, i, ap_num(A[i, j], 1), cex = size, col = if (j < nc && level > 0.55) "white" else "#3B3B3B")
    }
  }
  graphics::abline(h = seq(0.5, nr + 0.5, by = 3), col = "#3B3B3B")
  graphics::axis(2, at = seq_len(nr), labels = ap_transport_rows(s, tp), las = 1, tick = FALSE, line = -0.8, cex.axis = 0.8)
  graphics::axis(3, at = seq_len(nc), labels = c(ap_short_names(s$periods), "Excess"),
                 las = if (names_up) 2 else 1, tick = FALSE, line = -0.9, cex.axis = 0.8)
  graphics::title(main = paste0("Units sent from each source to each period: ", name), line = graphics::par("mar")[3] - 1.6, cex.main = 1.05)
  graphics::mtext("grey = not allowed (no backorders), orange = unused capacity", side = 3, line = graphics::par("mar")[3] - 3.1, cex = 0.85)
}

# Used and unused capacity of the three sources in every period
ap_plot_capacity <- function(s, plan, name) {
  tp <- plan$tp
  n <- s$n
  used <- rowSums(plan$allocation[, seq_len(n), drop = FALSE])
  cap <- matrix(tp$supply, nrow = 3)
  use <- matrix(used, nrow = 3)
  cols <- ap_source_colors
  area <- ap_plot_area(c(names(cols), "Unused capacity"), s$periods)
  draw <- function(m, col, add) {
    graphics::barplot(m, beside = TRUE, col = col, border = NA, axes = FALSE, add = add, space = c(0.1, 0.8),
                      ylim = c(0, max(cap, 1) * 1.05), names.arg = rep("", n))
  }
  draw(cap, "#D5DCE4", FALSE)
  ap_y_axis("Units")
  draw(cap, "#D5DCE4", TRUE)
  mid <- draw(use, cols, TRUE)
  graphics::axis(1, at = colMeans(mid), labels = area$labels, las = area$las, tick = FALSE, line = -0.6, cex.axis = 0.85)
  graphics::abline(h = 0, col = "#3B3B3B")
  ap_top_legend(c(names(cols), "Unused capacity"), area$cols, col = c(cols, "#D5DCE4"), pch = 15, pt.cex = 1.4)
  ap_title(paste0("Capacity used in each period: ", name))
}

transportation_method_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("Transportation Method"),
      ap_setup_info_ui(ns),
      h4("Capacities"),
      radioButtons(ns("rt_mode"), "Regular-time capacity",
                   choices = c("From the workforce: K n_t W_t" = "workforce",
                               "Enter units per period" = "units")),
      conditionalPanel(
        "input.rt_mode == 'workforce'", ns = ns,
        textInput(ns("workforce"), "Workforce in each period (one value or a list)", "300")
      ),
      conditionalPanel(
        "input.rt_mode == 'units'", ns = ns,
        textInput(ns("rt_units"), "Regular-time capacity per period (units; one value or a list)", "1000")
      ),
      radioButtons(ns("ot_mode"), "Overtime capacity",
                   choices = c("% of regular-time capacity" = "pct", "Units per period" = "units")),
      conditionalPanel(
        "input.ot_mode == 'pct'", ns = ns,
        numericInput(ns("ot_pct"), "Overtime capacity (%)", value = 20, min = 0)
      ),
      conditionalPanel(
        "input.ot_mode == 'units'", ns = ns,
        textInput(ns("ot_units"), "Overtime capacity per period (units; one value or a list)", "100")
      ),
      textInput(ns("sc_units"), "Subcontracting capacity per period (units; one value or a list)", "500"),
      helpText("Write a list as 1200, 1200, 1000. Unit costs and the holding cost come from Plan Setup."),
      hr(),
      radioButtons(ns("show"), "Tableau shown",
                   choices = c("North-west corner (starting solution)" = "North-west corner",
                               "Cheapest cell first (optimal)" = "Cheapest cell first"),
                   selected = "Cheapest cell first")
    ),
    mainPanel(
      ap_results_ui(ns, extra = tagList(
        h4("Transportation tableau"),
        helpText("Each cell shows [unit cost] units (step). Empty cells are not used, '–' means not allowed."),
        div(style = "overflow-x: auto;", tableOutput(ns("tableau"))),
        plotOutput(ns("heatmap"), height = "auto"),
        plotOutput(ns("capacity_plot"), height = "340px")
      ), method = tagList(
        p("Each period has three sources (regular time, overtime, subcontracting) and each",
          "period's net demand is a destination. A unit made in period i for period j costs its",
          "unit cost plus \\(c_I (j - i)\\) holding cost. Units cannot be sent to an earlier period.",
          "An Excess column takes the unused capacity at zero cost."),
        p("North-west corner: start at the top-left cell and fill row by row and column by column,",
          "ignoring costs. It gives a feasible starting solution."),
        p("Cheapest cell first: always fill the cheapest cell that still has capacity and demand.",
          "For this problem it gives the optimal plan; the app also solves the tableau as a linear",
          "program to check this."),
        p("When a workforce is entered, its hiring and firing costs are added to the tableau cost, and",
          "with payroll costing the wages are paid for all workers, so regular time costs nothing",
          "extra inside the tableau. Fractional workers are also shown rounded up.")
      ))
    )
  )
}

transportation_method_server <- function(id, setup) {
  moduleServer(id, function(input, output, session) {
    # Starting capacities: from the example, or the whole-worker level plan, which
    # always has enough capacity. Changing only costs or names keeps the user's inputs.
    last_key <- reactiveVal("")
    observeEvent(setup(), {
      s <- setup()
      key <- ap_data_key(s, plant_data = TRUE)
      if (identical(key, last_key())) return()
      last_key(key)
      tr <- if (!is.null(s$preset)) ap_examples[[s$preset]]$transport else NULL
      if (is.null(tr)) {
        level_w <- ap_level_workers(s, TRUE)$W[1]
        updateRadioButtons(session, "rt_mode", selected = "workforce")
        updateTextInput(session, "workforce", value = as.character(level_w))
        updateRadioButtons(session, "ot_mode", selected = "pct")
        # Without an overtime cost overtime would be free, so start with no overtime
        updateNumericInput(session, "ot_pct", value = if (s$costs$ot > 0) 20 else 0)
        updateTextInput(session, "sc_units", value = "0")
      } else {
        updateRadioButtons(session, "rt_mode", selected = tr$rt_mode)
        updateTextInput(session, "rt_units", value = tr$rt_units)
        updateTextInput(session, "workforce", value = tr$workforce)
        updateRadioButtons(session, "ot_mode", selected = tr$ot_mode)
        updateTextInput(session, "ot_units", value = tr$ot_units)
        updateTextInput(session, "sc_units", value = tr$sc_units)
      }
    })

    # Tableau for the entered capacities (workers = NULL: capacities in units)
    build <- function(s, workers) {
      parse <- function(text, label) tryCatch(ap_parse_list(text, s$n, label),
                                              error = function(e) validate(need(FALSE, conditionMessage(e))))
      whole <- !is.null(workers) && all(abs(workers - round(workers)) < 1e-9)
      rt_cap <- if (is.null(workers)) parse(input$rt_units, "Regular-time capacity")
                else if (whole) ap_output(s, workers) else s$kn * workers
      ot_cap <- if (identical(input$ot_mode, "units")) parse(input$ot_units, "Overtime capacity") else {
        validate(need(isTRUE(input$ot_pct >= 0), "The overtime capacity must be a non-negative percentage."))
        rt_cap * input$ot_pct / 100
      }
      sc_cap <- parse(input$sc_units, "Subcontracting capacity")
      # Payroll costing ($ per worker-day): with a workforce entered the payroll is
      # charged in ap_transport_plan; with unit capacities convert it to $ per unit.
      rt_cost <- if (identical(s$costs$reg_basis, "worker_day")) {
        if (!is.null(workers)) 0 else s$costs$reg / s$K
      } else s$costs$reg
      tp <- tryCatch(ap_transport_build(s, rt_cap, ot_cap, sc_cap, rt_cost),
                     error = function(e) validate(need(FALSE, conditionMessage(e))))
      list(s = s, tp = tp, workers = workers, rt_cost = rt_cost)
    }

    res <- reactive({
      s <- setup()
      workers <- if (identical(input$rt_mode, "units")) NULL else {
        tryCatch(ap_parse_list(input$workforce, s$n, "Workforce"),
                 error = function(e) validate(need(FALSE, conditionMessage(e))))
      }
      m <- build(s, workers)
      plan <- function(m, rule) ap_transport_plan(m$s, m$tp, rule(m$tp), m$workers, m$rt_cost)
      plans <- list("North-west corner" = plan(m, ap_northwest), "Cheapest cell first" = plan(m, ap_cheapest))
      cost <- vapply(plans, function(p) ap_transport_cost(m$tp, p$allocation), numeric(1))
      exact <- ap_transport_exact(m$tp)
      best <- if (is.null(exact)) NA else ap_transport_cost(m$tp, exact)
      other <- if (is.null(workers)) 0 else sum(plans[[2]]$costs[c("Hiring", "Firing")]) +
        (if (identical(s$costs$reg_basis, "worker_day")) plans[[2]]$costs[["Regular time"]] else 0)
      rest <- ap_total(plans[[2]]) - cost[[2]] - other
      notes <- c(
        sprintf("Tableau cost (production + holding between periods): north-west corner %s, cheapest cell first %s.",
                fc_fmt(cost[[1]]), fc_fmt(cost[[2]])),
        if (is.na(best)) NULL
        else if (abs(cost[[2]] - best) < 1e-6 * max(1, best)) "The cheapest-cell-first solution is optimal (a linear program gives the same cost)."
        else sprintf("The cheapest-cell-first solution is %s above the linear programming optimum.", fc_fmt(cost[[2]] - best)),
        sprintf("Unused (excess) capacity: %s units.", ap_num(m$tp$excess)),
        if (s$costs$ot == 0 && any(plans[[2]]$sources["Overtime", ] > 0) ||
            s$costs$sc == 0 && any(plans[[2]]$sources["Subcontracting", ] > 0)) {
          "Overtime or subcontracting is used at zero cost. Enter its unit cost in Plan Setup."
        },
        if (rest > 1e-6) sprintf("The total cost also includes %s for holding the required ending inventory and starting stock that is not used yet, as in the other plans.",
                                 fc_fmt(rest)),
        if (other > 1e-6) sprintf("Hiring, firing and payroll of the entered workforce add %s.", fc_fmt(other))
      )
      if (!is.null(workers) && any(abs(workers - round(workers)) > 1e-9)) {
        whole <- plan(build(s, ceiling(workers - 1e-7)), ap_cheapest)
        plans[["Cheapest cell first, whole workers"]] <- whole
        notes <- c(notes, sprintf("Whole workers: rounding the workforce up changes the cheapest-cell-first total from %s to %s.",
                                  fc_fmt(ap_total(plans[[2]])), fc_fmt(ap_total(whole))))
      }
      list(title = "Transportation Method", plans = plans, notes = notes)
    })

    shown <- reactive(ap_quiet(res())$plans[[input$show %||% "Cheapest cell first"]])

    output$tableau <- renderTable({
      p <- shown()
      s <- setup()
      tp <- p$tp
      A <- p$allocation
      n <- s$n
      cells <- matrix("", nrow(A), n + 1)
      for (i in seq_len(nrow(A))) for (j in seq_len(n + 1)) {
        closed <- j <= n && is.na(tp$cost[i, j])
        cost <- if (closed) "–" else sprintf("[%s]", ap_num(if (j <= n) tp$cost[i, j] else 0))
        units <- if (A[i, j] > 1e-9) paste0(" ", ap_num(A[i, j], 1)) else ""
        step <- if (p$step[i, j] > 0) sprintf(" (%d)", as.integer(p$step[i, j])) else ""
        cells[i, j] <- paste0(cost, units, step)
      }
      source <- sprintf("%s – %s", s$periods[tp$period], tp$mode)
      tab <- rbind(cbind(source, cells, ap_num(tp$supply, 1)),
                   c("Net demand", ap_num(tp$demand, 1), ap_num(tp$excess, 1), ap_num(sum(tp$supply), 1)))
      tab <- as.data.frame(tab, stringsAsFactors = FALSE)
      names(tab) <- c("Source", s$periods, "Excess", "Capacity")
      tab
    }, align = "l")

    output$heatmap <- renderPlot(execOnResize = TRUE, {
      ap_plot_heatmap(ap_quiet(setup()), shown(), input$show %||% "Cheapest cell first")
    }, height = function() {
      n <- tryCatch(setup()$n, error = function(e) 3)
      110 + 24 * 3 * n + (if (n > 7) 60 else 0)
    })
    output$capacity_plot <- renderPlot(execOnResize = TRUE, {
      ap_plot_capacity(ap_quiet(setup()), shown(), input$show %||% "Cheapest cell first")
    })

    ap_results_server(input, output, session, setup, res, "transportation_method")
    res
  })
}
