# =============================================================================
# Plan Comparison                                         (Aggregate Planning)
# Puts the plans of the other tabs side by side: cost of each item, total cost,
# hires and fires, inventory and workforce. No new calculation is made here.
# =============================================================================

# One list of all plans: names "Method: version". Plans that cannot be built with
# the current inputs are left out and their message is kept.
ap_collect_plans <- function(plans) {
  out <- list()
  problems <- character(0)
  for (m in names(plans)) {
    r <- tryCatch(plans[[m]](), error = function(e) e)
    if (inherits(r, "error")) {
      problems <- c(problems, sprintf("%s is not shown: %s", m, conditionMessage(r)))
      next
    }
    for (v in names(r$plans)) {
      p <- r$plans[[v]]
      p$method <- m
      p$whole <- !is.null(p$workers) && all(abs(p$workers - round(p$workers)) < 1e-6)
      p$original <- grepl("^Original", v)
      out[[paste0(m, ": ", v)]] <- p
    }
  }
  list(plans = out, problems = problems)
}

plan_comparison_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("Plan Comparison"),
      ap_setup_info_ui(ns),
      radioButtons(ns("version"), "Plans in the graphs",
                   choices = c("Whole workers" = "whole", "Original (fractional workers)" = "original")),
      helpText("The options of the mixed plan, linear programming and the transportation method are",
               "the ones chosen in their own tabs.")
    ),
    mainPanel(
      h3(textOutput(ns("headline"))),
      uiOutput(ns("notes")),
      h4("Cost of every plan"),
      div(style = "overflow-x: auto;", tableOutput(ns("table"))),
      downloadButton(ns("download"), "Download the comparison (CSV)"),
      plotOutput(ns("cost_plot"), height = "400px"),
      plotOutput(ns("change_plot"), height = "340px"),
      plotOutput(ns("cum_plot"), height = "380px"),
      fluidRow(
        column(6, plotOutput(ns("work_plot"), height = "340px")),
        column(6, plotOutput(ns("inv_plot"), height = "340px"))
      ),
      wellPanel(
        h4("How to read it"),
        p("The chase plan has almost no inventory but hires and fires often. The level plan changes",
          "the workforce once but carries more inventory. The mixed plan is between the two."),
        p("The linear programming plan with fractional workers has the lowest cost among all plans that",
          "follow the same rules; rounding up makes it a little more expensive."),
        p("The transportation method uses the capacities entered in its tab, so it does not choose",
          "the workforce itself. It can leave regular capacity unused, so it may hold less inventory",
          "than the level plan with the same workforce.")
      )
    )
  )
}

plan_comparison_server <- function(id, setup, plans) {
  moduleServer(id, function(input, output, session) {
    output$setup_info <- renderUI(ap_setup_info(ap_quiet(setup())))

    all_plans <- reactive({
      setup()
      out <- ap_collect_plans(plans)
      validate(need(length(out$plans) > 0, "No plan can be built with the current data."))
      out
    })
    quiet <- reactive(ap_quiet(all_plans()))

    # One plan per method for the graphs
    shown <- reactive({
      p <- quiet()$plans
      picked <- list()
      for (m in unique(vapply(p, `[[`, "", "method"))) {
        q <- p[vapply(p, `[[`, "", "method") == m]
        best <- grepl("Cheapest cell first", names(q), fixed = TRUE)
        if (any(best)) {
          q <- q[best]
          picked[[m]] <- if (identical(input$version, "original")) q[[1]] else q[[length(q)]]
        } else {
          want <- if (identical(input$version, "original")) vapply(q, `[[`, NA, "original")
                  else !vapply(q, `[[`, NA, "original")
          picked[[m]] <- q[[if (any(want)) which(want)[1] else 1]]
        }
      }
      picked
    })

    output$headline <- renderText({
      p <- all_plans()$plans
      total <- vapply(p, ap_total, numeric(1))
      # The transportation method does not choose the workforce, so it is not ranked here.
      whole <- vapply(p, function(x) x$whole && !x$original && x$method != "Transportation", NA)
      validate(need(any(whole), "No whole-worker plan can be built with the current inputs."))
      best <- which(whole)[which.min(total[whole])]
      sprintf("Cheapest whole-worker plan: %s (%s)", names(p)[best], fc_fmt(total[best]))
    })

    output$notes <- renderUI({
      notes <- c(quiet()$problems, sprintf("In the graphs: %s.", paste(names(shown()), collapse = ", ")))
      div(class = "text-muted", lapply(notes, p))
    })

    table_data <- reactive({
      p <- quiet()$plans
      items <- intersect(ap_item_order, unlist(lapply(p, function(x) names(x$costs))))
      cost <- t(vapply(p, function(x) {
        v <- x$costs[items]
        v[is.na(v)] <- 0
        v
      }, numeric(length(items))))
      colnames(cost) <- items
      total <- rowSums(cost)
      moves <- t(vapply(p, function(x) {
        if (is.null(x$workers)) return(c(NA, NA))
        d <- diff(c(setup()$W0, x$workers))
        c(sum(pmax(d, 0)), sum(pmax(-d, 0)))
      }, numeric(2)))
      data.frame(Plan = names(p), Hired = moves[, 1], Fired = moves[, 2],
                 "Total inventory" = vapply(p, function(x) sum(pmax(x$inventory, 0)), numeric(1)),
                 cost[, colSums(cost) > 0, drop = FALSE], "Total cost" = total, "Above the cheapest (%)" = if (min(total) > 0) 100 * (total / min(total) - 1) else NA_real_,
                 check.names = FALSE, row.names = NULL)
    })
    output$table <- renderTable(ap_format_table(table_data()), align = function() ap_align(table_data()))

    output$cost_plot <- renderPlot(execOnResize = TRUE, {
      p <- shown()
      items <- intersect(ap_item_order, unlist(lapply(p, function(x) names(x$costs))))
      mat <- vapply(p, function(x) {
        v <- x$costs[items]
        v[is.na(v)] <- 0
        v
      }, numeric(length(items)))
      rownames(mat) <- items
      mat <- mat[rowSums(mat) > 0, , drop = FALSE]
      req(nrow(mat) > 0)
      cols <- c("Hiring" = "#1B9E77", "Firing" = "#D95F02", "Holding" = "#9DB4CF", "Regular time" = "#2C7BB6",
                "Overtime" = "#E6AB02", "Subcontracting" = "#7570B3", "Idle time" = "#3B3B3B")
      mid <- ap_bars(mat, colnames(mat), cols[rownames(mat)], ylab = "Cost", stacked = TRUE, room = 1.12, max_chars = 20,
                     main = "Total cost of the plans by cost item")
      graphics::text(mid, colSums(mat), ap_num(colSums(mat), 0), pos = 3, offset = 0.2, font = 2, cex = 0.85, xpd = TRUE)
    })

    output$change_plot <- renderPlot(execOnResize = TRUE, {
      p <- Filter(function(x) !is.null(x$workers), shown())
      req(length(p) > 0)
      mat <- vapply(p, function(x) {
        d <- diff(c(setup()$W0, x$workers))
        c("Workers hired" = sum(pmax(d, 0)), "Workers fired" = sum(pmax(-d, 0)))
      }, numeric(2))
      ap_bars(mat, colnames(mat), c("#1B9E77", "#D95F02"), ylab = "Workers", max_chars = 20,
              main = "Workers hired and fired in total")
    })

    colors <- c("#2C7BB6", "#D95F02", "#1B9E77", "#7570B3", "#9DB4CF")
    output$cum_plot <- renderPlot(execOnResize = TRUE, {
      p <- shown()
      mat <- do.call(rbind, c(list("Cumulative net demand" = cumsum(setup()$net)), lapply(p, function(x) cumsum(x$production))))
      ap_lines(mat, setup()$periods, c("#3B3B3B", colors[seq_along(p)]), ylab = "Cumulative units",
               main = "Cumulative production of the plans vs. cumulative net demand")
    })
    output$work_plot <- renderPlot(execOnResize = TRUE, {
      p <- Filter(function(x) !is.null(x$workers), shown())
      req(length(p) > 0)
      ap_lines(do.call(rbind, lapply(p, `[[`, "workers")), setup()$periods, colors[match(names(p), names(shown()))],
               ylab = "Workers", main = "Workforce")
    })
    output$inv_plot <- renderPlot(execOnResize = TRUE, {
      p <- shown()
      ap_lines(do.call(rbind, lapply(p, `[[`, "inventory")), setup()$periods, colors[seq_along(p)],
               ylab = "Units", main = "Ending inventory")
    })

    output$download <- downloadHandler(
      filename = function() "plan_comparison.csv",
      content = function(file) utils::write.csv(table_data(), file, row.names = FALSE)
    )
  })
}
