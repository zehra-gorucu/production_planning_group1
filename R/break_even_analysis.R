# Assignment 4 - Facility Location: Locational break-even analysis
# Total cost of a site: TC(Q) = F + v x Q. Crossover of two sites: Q = (F2 - F1) / (v1 - v2).
# Examples: AC Delco (lecture, slides 20-21) and Worksheet 2, Problem 3.

be_examples <- list(
  "AC Delco (lecture)" = list(sites = "Akron, Bowling Green, Chicago", fixed = "30000, 60000, 110000",
                              variable = "75, 45, 25", volume = 2000, price = 120),
  "Problem 3: battery packs (worksheet)" = list(sites = "Ankara (OSTIM), Eskisehir, Kocaeli (Gebze)",
    fixed = "2000000, 3500000, 6000000", variable = "900, 600, 350", volume = 6000, price = 1500)
)

be_tables <- list(list(label = "sites and costs", pattern = "site|cost|break|yer|maliyet"))

be_example_table <- function(ex) {
  data.frame(Site = fl_typed_split(ex$sites), `Fixed cost` = fl_typed_split(ex$fixed),
             `Variable cost` = fl_typed_split(ex$variable), check.names = FALSE)
}

be_read <- function(raw) {
  r <- fl_records(raw, "Sites", list(
    fixed = list(pattern = "fixed|sabit|^(f|fj|fi|fc)$", title = "fixed cost"),
    variable = list(pattern = "variable|degisken|unitcost|costperunit|^(v|vj|vi|vc)$", title = "variable cost")), prefix = "Site ")
  list(sites = r$data$Name, fixed = r$data$fixed, variable = r$data$variable, notes = r$notes)
}

be_solve <- function(sites, fixed, variable) {
  n <- length(sites)
  fl_check_names(sites, "Sites")
  if (n < 2L || n > 50L) fl_stop("Enter 2 to 50 sites.")
  if (length(fixed) != n) fl_stop("There are ", n, " sites but ", length(fixed), " fixed costs. Do not use thousands separators.")
  if (length(variable) != n) fl_stop("There are ", n, " sites but ", length(variable), " variable costs.")
  if (any(fixed < 0) || any(variable < 0)) fl_stop("Fixed and variable costs cannot be negative.")
  cost_at <- function(q) fixed + variable * q
  cheapest <- function(q) {
    x <- cost_at(q)
    which(x <= min(x) + 1e-9 * max(1, min(x)))
  }
  pairs <- utils::combn(n, 2L)
  cross <- lapply(seq_len(ncol(pairs)), function(k) {
    i <- pairs[1L, k]; j <- pairs[2L, k]
    q <- tc <- NA_real_; on <- FALSE
    if (variable[i] == variable[j]) {
      note <- if (fixed[i] == fixed[j]) "Same cost at every volume" else
        paste0("Parallel lines, no crossover: ", sites[if (fixed[i] < fixed[j]) i else j], " is always cheaper")
    } else {
      q <- (fixed[j] - fixed[i]) / (variable[i] - variable[j])
      if (q < 0) {
        q <- NA_real_
        note <- paste0("No crossover at a positive volume: ", sites[if (fixed[i] < fixed[j]) i else j], " is always cheaper")
      } else {
        tc <- fixed[i] + variable[i] * q
        best <- cheapest(q)
        on <- all(c(i, j) %in% best) && q > 0
        note <- if (on) "The cheapest site changes here" else if (all(c(i, j) %in% best)) "Same cost at zero volume" else
          paste0("Not relevant: ", paste(sites[best], collapse = ", "), " is cheaper at this volume")
      }
    }
    data.frame(i = i, j = j, q = q, tc = tc, on = on, note = note, stringsAsFactors = FALSE)
  })
  cross <- do.call(rbind, cross)
  limits <- sort(cross$q[cross$on])
  if (length(limits)) limits <- limits[c(TRUE, diff(limits) > 1e-9 * max(limits))]
  # Cheapest site inside each volume range
  lo <- c(0, limits); hi <- c(limits, Inf)
  inside <- ifelse(is.finite(hi), (lo + hi) / 2, lo * 2 + 1)
  winners <- lapply(inside, cheapest)
  # A limit is kept only if the cheapest site really changes there
  same <- c(FALSE, vapply(seq_along(winners)[-1L], function(k) identical(winners[[k]], winners[[k - 1L]]), logical(1)))
  lo <- lo[!same]; winners <- winners[!same]
  hi <- c(lo[-1L], Inf)
  list(sites = sites, fixed = fixed, variable = variable, cross = cross, limits = lo[-1L], lo = lo, hi = hi, winners = winners,
       never = setdiff(seq_len(n), unlist(c(winners, lapply(lo, cheapest)))), cost_at = cost_at, cheapest = cheapest)
}

break_even_analysis_ui <- function(id) {
  ns <- shiny::NS(id)
  ex <- be_examples[[1L]]
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      shiny::h3("Locational Break-even Analysis"),
      fl_data_ui(ns, names(be_examples), tables = be_tables, templates = c(sites = 1),
        help = "One row per site. Columns: Site, Fixed cost (per year), Variable cost (per unit).",
        typed = shiny::tagList(
          shiny::textAreaInput(ns("sites"), "Candidate sites", ex$sites, rows = 2),
          shiny::textInput(ns("fixed"), "Annual fixed costs (same order)", ex$fixed),
          shiny::textInput(ns("variable"), "Variable cost per unit (same order)", ex$variable),
          shiny::helpText("Write 30000, not 30,000."))),
      shiny::hr(),
      shiny::numericInput(ns("volume"), "Expected annual volume Q (units)", ex$volume, min = 0),
      shiny::numericInput(ns("price"), "Selling price per unit (optional, for the profit)", ex$price, min = 0)
    ),
    shiny::mainPanel(
      shiny::h3(shiny::textOutput(ns("summary"))),
      shiny::uiOutput(ns("notes")),
      shiny::helpText("Change the expected volume and the selling price in the left panel."),
      shiny::h4("Cost comparison at the expected volume"),
      shiny::helpText("Total annual cost = fixed cost + variable cost per unit x annual volume. Profit = price x volume - total cost."),
      shiny::tableOutput(ns("costs")),
      shiny::plotOutput(ns("bars"), height = "340px"),
      shiny::h4("Cheapest site for each volume"),
      shiny::tableOutput(ns("intervals")),
      shiny::textOutput(ns("never")),
      shiny::plotOutput(ns("plot"), height = "440px"),
      shiny::h4("Crossover volumes"),
      shiny::helpText("At a crossover volume two sites have the same total cost: Q = (F2 - F1) / (v1 - v2).",
        "It matters only if no other site is cheaper at that volume."),
      shiny::div(style = "overflow-x:auto;", shiny::tableOutput(ns("crossovers"))),
      shiny::uiOutput(ns("profit_ui"))
    )
  )
}

be_plot_lines <- function(r, q) {
  n <- length(r$sites)
  xmax <- 1.25 * max(q, r$limits, if (!length(r$limits)) r$cross$q, na.rm = TRUE)
  if (!is.finite(xmax) || xmax <= 0) xmax <- 1000
  ends <- r$cost_at(xmax)
  col <- fl_colours(n)
  old <- graphics::par(mar = c(4.2, 7, 3, 15)); on.exit(graphics::par(old))
  graphics::plot(NA, xlim = c(0, xmax), ylim = c(0, max(ends, r$fixed, 1) * 1.05), xaxs = "i", yaxs = "i", axes = FALSE,
                 xlab = "Annual volume Q (units)", ylab = "", main = "Total cost lines and crossover volumes")
  graphics::abline(h = graphics::axTicks(2), v = graphics::axTicks(1), col = fl_col[["grid"]])
  # Thick grey band = lowest cost at each volume
  x <- c(r$lo, xmax)
  graphics::lines(x, vapply(x, function(v) min(r$cost_at(v)), numeric(1)), lwd = 11, col = "#D0D0D0")
  for (j in seq_len(n)) graphics::segments(0, r$fixed[j], xmax, ends[j], col = col[j], lwd = 2.5, lty = if (j > 10L) 2 else 1)
  if (length(r$limits)) {
    y <- vapply(r$limits, function(v) min(r$cost_at(v)), numeric(1))
    graphics::segments(r$limits, 0, r$limits, y, lty = 3, col = fl_col[["dark"]])
    graphics::points(r$limits, y, pch = 21, bg = "white", col = fl_col[["dark"]], cex = 1.5, lwd = 2)
    graphics::text(r$limits, 0.05 * graphics::par("usr")[4L], paste("Q =", fl_fmt(r$limits, 1)), pos = ifelse(r$limits > 0.15 * xmax, 2, 4), offset = 0.3)
  }
  graphics::abline(v = q, lty = 2, lwd = 2, col = fl_col[["dark"]])
  graphics::points(q, min(r$cost_at(q)), pch = 19, cex = 1.5, col = fl_col[["dark"]], xpd = NA)
  fl_axis(1); fl_axis(2); graphics::box()
  graphics::mtext("Total annual cost", 2, line = 5.5)
  fl_side_legend(c(fl_short(r$sites, 22L), "Lowest cost", "Crossover", "Expected volume"),
    col = c(col, "#D0D0D0", fl_col[["dark"]], fl_col[["dark"]]), lwd = c(rep(2.5, n), 9, NA, 2),
    lty = c(ifelse(seq_len(n) > 10L, 2, 1), 1, NA, 2), pch = c(rep(NA, n + 1L), 21, NA), cex = if (n > 12L) 0.6 else 0.95)
}

be_plot_bars <- function(r, q) {
  tc <- r$cost_at(q); i <- rev(order(tc))
  sites <- fl_short(r$sites[i], 24L)
  old <- graphics::par(mar = c(4.2, fl_margin(sites), 3, 12)); on.exit(graphics::par(old))
  b <- graphics::barplot(rbind(r$fixed[i], r$variable[i] * q), names.arg = sites, horiz = TRUE, las = 1, border = NA, xaxt = "n",
    col = fl_col[c("blue", "light")], xlim = c(0, max(tc, 1) * 1.18), xlab = "Annual cost",
    main = paste("Fixed and variable cost at Q =", fl_fmt(q)), cex.names = if (length(i) > 12L) 0.7 else 0.95)
  fl_axis(1)
  graphics::text(tc[i], b, fl_fmt(tc[i]), pos = 4, xpd = NA, font = ifelse(i %in% r$cheapest(q), 2, 1), cex = if (length(i) > 12L) 0.7 else 0.95)
  fl_side_legend(c("Fixed cost", "Variable cost x Q"), fill = fl_col[c("blue", "light")], border = NA, cex = 0.95)
}

break_even_analysis_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    upload <- fl_upload_server(input, output, session, be_tables, list(sites = be_example_table(be_examples[[1L]])))
    shiny::observeEvent(input$example, {
      ex <- be_examples[[input$example]]
      shiny::updateTextAreaInput(session, "sites", value = ex$sites)
      shiny::updateTextInput(session, "fixed", value = ex$fixed)
      shiny::updateTextInput(session, "variable", value = ex$variable)
      shiny::updateNumericInput(session, "volume", value = ex$volume)
      shiny::updateNumericInput(session, "price", value = ex$price)
    }, ignoreInit = TRUE)
    # The price of the example does not belong to an uploaded file
    shiny::observeEvent(input$file, {
      ex <- be_examples[[if (is.null(input$example)) 1L else input$example]]
      if (isTRUE(input$price == ex$price)) shiny::updateNumericInput(session, "price", value = NA)
    })

    result <- shiny::reactive({
      src <- if (is.null(input$src)) "example" else input$src
      if (src == "upload") {
        u <- upload()
        return(fl_guard({
          d <- be_read(u$first)
          c(be_solve(d$sites, d$fixed, d$variable), list(notes = c(u$notes, d$notes)))
        }))
      }
      ex <- if (src == "type") list(sites = input$sites, fixed = input$fixed, variable = input$variable) else
        be_examples[[if (is.null(input$example)) 1L else input$example]]
      fl_guard(be_solve(fl_typed_split(ex$sites), fl_typed_numbers(ex$fixed, "Fixed costs"), fl_typed_numbers(ex$variable, "Variable costs")))
    })
    volume <- shiny::reactive({
      q <- input$volume
      shiny::validate(shiny::need(length(q) == 1L && is.finite(q) && q >= 0, "Enter an expected volume of 0 or more."))
      q
    })
    price <- shiny::reactive({
      p <- input$price
      if (length(p) != 1L || is.na(p)) return(NULL)
      shiny::validate(shiny::need(p >= 0, "The price cannot be negative."))
      p
    })
    output$summary <- shiny::renderText({
      r <- result(); q <- volume(); p <- price()
      best <- r$cheapest(q); tc <- min(r$cost_at(q))
      paste0("At Q = ", fl_fmt(q), " the cheapest site is ", paste(r$sites[best], collapse = " and "), ": total cost ", fl_fmt(tc),
             if (!is.null(p)) paste0(", profit ", fl_fmt(p * q - tc)))
    })
    output$notes <- shiny::renderUI(fl_notes(result()$notes))
    output$costs <- shiny::renderTable({
      r <- result(); q <- volume(); p <- price()
      tc <- r$cost_at(q); i <- order(tc)
      out <- data.frame(Site = r$sites[i], `Fixed cost` = fl_fmt(r$fixed[i]), `Variable cost per unit` = fl_fmt(r$variable[i], 4),
        `Variable cost x Q` = fl_fmt(r$variable[i] * q), `Total annual cost` = fl_fmt(tc[i]), check.names = FALSE)
      if (!is.null(p)) out$Profit <- fl_fmt(p * q - tc[i])
      out$Status <- ifelse(i %in% r$cheapest(q), "Cheapest", "")
      out
    }, align = "r")
    output$crossovers <- shiny::renderTable({
      r <- result(); x <- r$cross
      data.frame(`Site 1` = r$sites[x$i], `Site 2` = r$sites[x$j], `Crossover volume` = ifelse(is.na(x$q), "-", fl_fmt(x$q)),
                 `Total cost there` = ifelse(is.na(x$tc), "-", fl_fmt(x$tc)), Result = x$note, check.names = FALSE)
    }, align = "llrrl")
    output$intervals <- shiny::renderTable({
      r <- result()
      range <- ifelse(is.infinite(r$hi), if (length(r$lo) == 1L) "Every volume" else paste("Q >", fl_fmt(r$lo)),
                      ifelse(r$lo == 0, paste("Q <", fl_fmt(r$hi)), paste(fl_fmt(r$lo), "< Q <", fl_fmt(r$hi))))
      data.frame(Volume = range, `Cheapest site` = vapply(r$winners, function(w) paste(r$sites[w], collapse = " = "), character(1)),
                 check.names = FALSE)
    })
    output$never <- shiny::renderText({
      r <- result()
      paste0(if (length(r$limits)) "At a limit both sites cost the same. ",
             if (length(r$never)) paste0("Never the cheapest site at any volume: ", paste(r$sites[r$never], collapse = ", "), "."))
    })
    output$plot <- shiny::renderPlot(execOnResize = TRUE, be_plot_lines(result(), volume()))
    output$bars <- shiny::renderPlot(execOnResize = TRUE, be_plot_bars(result(), volume()))
    output$profit_ui <- shiny::renderUI({
      if (is.null(price())) return(NULL)
      shiny::tagList(shiny::h4("Profit at the expected volume"), shiny::plotOutput(session$ns("profit_plot"), height = "300px"))
    })
    output$profit_plot <- shiny::renderPlot(execOnResize = TRUE, {
      r <- result(); q <- volume(); p <- price()
      shiny::req(p)
      y <- p * q - r$cost_at(q); i <- order(-y)
      fl_hbars(y[i], r$sites[i], paste0("Profit of each site (price ", fl_fmt(p), ", Q = ", fl_fmt(q), ")"), "Annual profit",
               col = ifelse(i %in% r$cheapest(q), fl_col[["green"]], fl_col[["light"]]))
    })
  })
}
