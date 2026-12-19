# Assignment 4 - Facility Location: Locational break-even analysis.
# Default data: AC Delco example from the Facility Location lecture.

break_even_analysis_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      shiny::h3("Locational Break-even Analysis"),
      shiny::helpText("Default data: AC Delco lecture example. Fixed costs are dollars per year and variable costs are dollars per case."),
      shiny::textAreaInput(ns("sites"), "Candidate sites (comma separated)", "Akron, Bowling Green, Chicago", rows = 2),
      shiny::textInput(ns("fixed"), "Annual fixed costs (same order)", "30000,60000,110000"),
      shiny::textInput(ns("variable"), "Variable cost per unit (same order)", "75,45,25"),
      shiny::numericInput(ns("volume"), "Expected annual volume (units)", 2000, min = 0),
      shiny::helpText("Use a comma between values and a dot for decimals. Do not use thousands separators. All costs and volume must be nonnegative.")
    ),
    shiny::mainPanel(
      shiny::h3("Locational break-even results"),
      shiny::textOutput(ns("summary")),
      shiny::helpText("Total annual cost = fixed cost + variable cost per unit x annual volume."),
      shiny::h4("Cost comparison at the expected volume"),
      shiny::tableOutput(ns("costs")),
      shiny::h4("Total cost lines"),
      shiny::plotOutput(ns("plot"), height = "430px"),
      shiny::h4("Pairwise crossover volumes"),
      shiny::helpText("A crossover is where two sites cost the same. Only crossovers on the lowest cost envelope change the preferred site; other intersections may be more expensive than another site."),
      shiny::div(style = "overflow-x:auto;", shiny::tableOutput(ns("crossovers"))),
      shiny::h4("Cheapest site by volume interval"),
      shiny::helpText("Intervals refer to their interior. At a boundary, the adjoining cheapest sites can tie."),
      shiny::tableOutput(ns("intervals"))
    )
  )
}

break_even_analysis_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    split_values <- function(x) trimws(strsplit(x, ",", fixed = TRUE)[[1]])
    fmt <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")
    result <- shiny::reactive({
      sites <- split_values(input$sites)
      fixed <- suppressWarnings(as.numeric(split_values(input$fixed)))
      variable <- suppressWarnings(as.numeric(split_values(input$variable)))
      q <- input$volume
      n <- length(sites)
      shiny::validate(
        shiny::need(n >= 2L && n <= 50L && all(nzchar(sites)) && !anyDuplicated(sites), "Enter 2 to 50 unique, nonempty site names."),
        shiny::need(length(fixed) == n && all(is.finite(fixed)) && all(fixed >= 0), "Enter one finite nonnegative fixed cost per site."),
        shiny::need(length(variable) == n && all(is.finite(variable)) && all(variable >= 0), "Enter one finite nonnegative variable cost per site."),
        shiny::need(length(q) == 1L && is.finite(q) && q >= 0, "Enter a finite nonnegative volume."))
      cost_at <- function(x) fixed + variable * x
      winners <- function(x) {
        vals <- cost_at(x)
        which(abs(vals - min(vals)) <= 1e-9 * max(abs(min(vals)), .Machine$double.xmin))
      }
      totals <- cost_at(q)
      shiny::validate(shiny::need(all(is.finite(totals)), "Costs are too large to calculate."))
      pairs <- utils::combn(n, 2)
      cross <- lapply(seq_len(ncol(pairs)), function(k) {
        i <- pairs[1, k]; j <- pairs[2, k]
        dv <- variable[i] - variable[j]
        if (dv == 0) {
          x <- NA_real_; tc <- NA_real_
          note <- if (fixed[i] == fixed[j]) "Identical cost lines" else "Parallel lines; no crossover"
        } else {
          x <- (fixed[j] - fixed[i]) / dv
          tc <- NA_real_
          if (!is.finite(x)) {
            x <- NA_real_; note <- "Crossover outside numeric range"
          } else if (x < 0) {
            note <- "Negative volume; not applicable"
          } else {
            vals <- cost_at(x)
            if (all(is.finite(vals))) {
              tc <- vals[i]
              note <- if (all(c(i,j) %in% winners(x))) "Tie at minimum cost" else "Not on minimum cost envelope"
            } else {
              note <- "Cost outside numeric range"
            }
          }
        }
        data.frame(`Site 1` = sites[i], `Site 2` = sites[j], `Crossover volume` = x,
          `Cost at crossover` = tc, Status = note, check.names = FALSE)
      })
      cross <- do.call(rbind, cross)
      active <- sort(unique(cross[["Crossover volume"]][cross$Status == "Tie at minimum cost" & !is.na(cross[["Crossover volume"]]) & cross[["Crossover volume"]] > 0]))
      lo <- c(0, active); hi <- c(active, Inf)
      mid <- lo + (hi - lo) / 2
      mid[length(mid)] <- tail(lo, 1) + max(1, tail(lo, 1) * 0.1)
      shiny::validate(shiny::need(all(is.finite(mid)) && all(is.finite(cost_at(max(mid)))), "Inputs create volumes or costs outside the numeric range."))
      intervals <- data.frame(`From volume` = fmt(lo), `To volume` = ifelse(is.infinite(hi), "No upper limit", fmt(hi)),
        `Cheapest site(s)` = vapply(mid, function(x) paste(sites[winners(x)], collapse = "; "), character(1)), check.names = FALSE)
      xmax <- max(c(1, q, active)) * 1.2
      shiny::validate(shiny::need(is.finite(xmax) && all(is.finite(cost_at(xmax))), "The plot range is too large."))
      list(sites = sites, fixed = fixed, variable = variable, q = q, totals = totals,
        best = winners(q), cross = cross, intervals = intervals, active = active, xmax = xmax)
    })
    output$summary <- shiny::renderText({
      r <- result()
      paste0("Expected volume: ", fmt(r$q), " | Cheapest site(s): ", paste(r$sites[r$best], collapse = "; "),
        " | Minimum annual cost: ", fmt(min(r$totals)))
    })
    output$costs <- shiny::renderTable({
      r <- result(); ord <- order(r$totals)
      data.frame(Site = r$sites[ord], `Fixed cost` = r$fixed[ord], `Variable cost per unit` = r$variable[ord],
        `Total annual cost` = r$totals[ord], Status = ifelse(ord %in% r$best, "Cheapest", "Alternative"), check.names = FALSE)
    }, digits = 2)
    output$crossovers <- shiny::renderTable(result()$cross, digits = 2, na = "-")
    output$intervals <- shiny::renderTable(result()$intervals, digits = 2)
    output$plot <- shiny::renderPlot({
      r <- result(); n <- length(r$sites)
      x <- seq(0, r$xmax, length.out = 201)
      y <- outer(x, r$variable, "*") + matrix(r$fixed, nrow = length(x), ncol = n, byrow = TRUE)
      cols <- grDevices::hcl.colors(n, "Dark 3")
      graphics::matplot(x, y, type = "l", lty = 1, lwd = 2, col = cols,
        ylim = c(0, max(1, y)), xlab = "Annual volume (units)", ylab = "Total annual cost", main = "Locational break-even chart")
      if (length(r$active)) graphics::abline(v = r$active, col = "gray65", lty = 3)
      graphics::abline(v = r$q, lty = 2, col = "gray30")
      graphics::points(rep(r$q, length(r$best)), r$totals[r$best], pch = 19, cex = 1.2, col = cols[r$best])
      graphics::legend("topleft", legend = r$sites, col = cols, lwd = 2, bty = "n", cex = if (n > 10) 0.65 else 0.85, ncol = ceiling(n/10))
    })
  })
}
