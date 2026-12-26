# Assignment 4 - Single new facility: rectilinear and Euclidean minisum
# Rectilinear: median rule with cumulative weights. Euclidean: Weiszfeld iterations from the
# gravity solution. Examples: lecture slides 29-31 and 43-45, Worksheet 2, Problems 4 and 6.

sf_examples <- list(
  "Five suppliers (lecture)" = list(points = paste("S1,1,1,5", "S2,5,2,6", "S3,2,8,2", "S4,4,4,4", "S5,8,6,8", sep = "\n"),
    sites = "O5,8,4\nO6,5,6\nO7,4,2"),
  "University of the Far West: Examples 10.5 and 10.8 (lecture)" = list(points = paste("Business,5,13,31", "Education,8,18,28",
    "Engineering,0,0,19", "Humanities,6,3,53", "Law,14,20,32", "Science,10,12,41", sep = "\n"), sites = ""),
  "Problem 4: spare-parts store (worksheet)" = list(points = paste("Press Shop,2,9,12", "Body Shop,5,7,13", "Final Assembly,9,2,15",
    "Paint Shop,11,6,5", "Engine Line,6,3,9", "Logistics Center,3,1,6", sep = "\n"), sites = "P,4,5\nQ,7,4\nR,6,2"),
  "Problem 6: air compressor (worksheet)" = list(points = paste("Press shop,1,0,7", "Welding line,8,7,6", "Paint shop,4,9,2",
    "Assembly line,1,4,1", sep = "\n"), sites = "")
)

sf_tables <- list(
  list(label = "existing points", pattern = "exist|point|load|weight|customer|facilit|mevcut|nokta|agirlik"),
  list(label = "alternative sites", pattern = "candidate|site|alternative|option|aday|secenek", optional = TRUE))

# Median rule for one coordinate: the first point where the cumulative weight reaches W/2.
sf_median <- function(z, w, nm) {
  o <- order(z, seq_along(z))
  z <- z[o]; w <- w[o]; nm <- nm[o]
  cw <- cumsum(w); half <- sum(w) / 2
  tol <- 1e-9 * sum(w)                      # 0.1 + 0.2 is not exactly 0.3 on a computer
  k <- which(cw >= half - tol & w > 0)[1L]
  lo <- hi <- z[k]
  # Exactly W/2: every value up to the next point is optimal
  if (abs(cw[k] - half) <= tol) {
    after <- which(w > 0 & seq_along(w) > k)
    if (length(after)) hi <- z[after[1L]]
  }
  status <- rep("", length(z))
  status[k] <- "Median"
  if (hi > lo) status[after[1L]] <- "Median (upper end)"
  list(lo = lo, hi = hi, half = half, table = data.frame(Point = nm, Coordinate = z, Weight = w,
                                                       `Cumulative weight` = cw, Status = status, check.names = FALSE))
}

sf_rect_cost <- function(p, w, z) sum(w * (abs(p[, 1L] - z[1L]) + abs(p[, 2L] - z[2L])))
sf_eucl_cost <- function(p, w, z) sum(w * sqrt((p[, 1L] - z[1L])^2 + (p[, 2L] - z[2L])^2))

# Strings-and-holes model of the lecture: at existing point k, all other strings pull the ring.
# If their total pull is not larger than the weight at k, the ring stays there and k is optimal.
sf_pull <- function(p, w, k) {
  d <- sqrt((p[, 1L] - p[k, 1L])^2 + (p[, 2L] - p[k, 2L])^2)
  far <- d > 0
  pull <- c(sum(w[far] * (p[far, 1L] - p[k, 1L]) / d[far]), sum(w[far] * (p[far, 2L] - p[k, 2L]) / d[far]))
  size <- sqrt(sum(pull^2))
  list(stays = size <= sum(w[!far]) * (1 + 1e-9), direction = if (size > 0) pull / size else c(0, 0),
       nearest = if (any(far)) min(d[far]) else 0)
}

# Weiszfeld iterations: g = w / d, new x = sum(a g) / sum(g), new y = sum(b g) / sum(g).
sf_weiszfeld <- function(p, w, tol = 1e-6, max_iter = 500L) {
  p <- p[w > 0, , drop = FALSE]; w <- w[w > 0]
  cost <- function(z) sf_eucl_cost(p, w, z)
  size <- max(diff(range(p[, 1L])), diff(range(p[, 2L])))
  x <- c(sum(w * p[, 1L]), sum(w * p[, 2L])) / sum(w)
  path <- matrix(c(x, cost(x), NA), 1L)
  reason <- "limit"; moved <- integer(0)
  for (k in seq_len(max_iter)) {
    d <- sqrt((p[, 1L] - x[1L])^2 + (p[, 2L] - x[2L])^2)
    at <- which(d <= 1e-12 * max(1, size))
    if (length(at)) {
      # d = 0, so w / d cannot be calculated: look at the pull of the other points
      pull <- sf_pull(p, w, at[1L])
      if (pull$stays) { reason <- "point"; break }
      step <- 0.01 * pull$nearest
      new <- x + step * pull$direction
      while (cost(new) >= cost(x) && step > 1e-12 * size) { step <- step / 2; new <- x + step * pull$direction }
      moved <- c(moved, k)
    } else {
      g <- w / d
      new <- c(sum(p[, 1L] * g), sum(p[, 2L] * g)) / sum(g)
    }
    change <- sqrt(sum((new - x)^2))
    x <- new
    path <- rbind(path, c(x, cost(x), change))
    if (change < tol) { reason <- "stable"; break }
  }
  # The iterations only come closer and closer to an optimum that is an existing point
  point <- NA_integer_
  for (k in seq_len(nrow(p))) {
    if (sf_pull(p, w, k)$stays && (sqrt(sum((x - p[k, ])^2)) <= 0.001 * size || cost(p[k, ]) < cost(x) * (1 - 1e-9))) {
      point <- k
      break
    }
  }
  history <- data.frame(Iteration = seq_len(nrow(path)) - 1L, x = path[, 1L], y = path[, 2L], f = path[, 3L], Change = path[, 4L])
  best <- if (!is.na(point) && reason != "limit") p[point, ] else x
  list(x = best, f = cost(best), history = history, reason = reason, moved = moved,
       point = if (is.na(point)) NULL else p[point, ])
}

# Calculation table of one iteration, as on lecture slide 45
sf_work <- function(d, z) {
  dist <- sqrt((d$x - z[1L])^2 + (d$y - z[2L])^2)
  g <- ifelse(d$load == 0, 0, d$load / dist)
  data.frame(Name = d$Name, a = d$x, b = d$y, w = d$load, d = dist, g = g, ag = d$x * g, bg = d$y * g)
}

single_facility_ui <- function(id) {
  ns <- shiny::NS(id)
  ex <- sf_examples[[1L]]
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      shiny::h3("Single New Facility"),
      fl_data_ui(ns, names(sf_examples), tables = sf_tables, templates = c("existing points" = 1, "alternative sites" = 2),
        help = "Existing points: one row per point with its name, x, y and weight. Alternative sites (optional): name, x and y.",
        typed = shiny::tagList(
          shiny::textAreaInput(ns("points"), "Existing points (name, x, y, weight)", ex$points, rows = 8),
          shiny::textAreaInput(ns("sites"), "Alternative sites (name, x, y), optional", ex$sites, rows = 4))),
      shiny::hr(),
      shiny::h4("Weiszfeld iterations"),
      shiny::numericInput(ns("limit"), "Maximum number of iterations", 500, min = 1, max = 5000, step = 1),
      shiny::numericInput(ns("tol"), "Stop when (x, y) changes less than", 1e-6, min = 1e-10, max = 1, step = 1e-6),
      shiny::numericInput(ns("work"), "Show the calculation of iteration", 1, min = 1, step = 1)
    ),
    shiny::mainPanel(
      shiny::uiOutput(ns("notes")),
      shiny::h3("Rectilinear distance: weighted median rule"),
      shiny::strong(shiny::textOutput(ns("median_summary"))),
      shiny::helpText("Sort the points by x and add up the weights. The optimal x is the first coordinate where the cumulative weight",
        "reaches W/2. If it is exactly W/2, every value up to the next coordinate is optimal. Do the same for y."),
      shiny::fluidRow(
        shiny::column(6, shiny::h4("Sorted by x"), shiny::div(style = "overflow-x:auto;", shiny::tableOutput(ns("xtab")))),
        shiny::column(6, shiny::h4("Sorted by y"), shiny::div(style = "overflow-x:auto;", shiny::tableOutput(ns("ytab"))))),
      shiny::plotOutput(ns("cum_plot"), height = "360px"),
      shiny::h4("Cost of x and cost of y"),
      shiny::helpText("x and y can be optimized separately: total cost = x-cost + y-cost. The lowest part of each curve is optimal."),
      shiny::plotOutput(ns("curve_plot"), height = "340px"),
      shiny::h4("Iso-cost contour lines (rectilinear)"),
      shiny::helpText("Every point of one line has the same total weighted distance. If the optimal place is not available,",
        "choose the possible site on the lowest contour line."),
      shiny::plotOutput(ns("contour_rect"), height = "460px"),
      shiny::uiOutput(ns("sites_ui")),
      shiny::h3("Euclidean distance: Weiszfeld method"),
      shiny::strong(shiny::textOutput(ns("weis_summary"))),
      shiny::textOutput(ns("weis_note")),
      shiny::helpText("Start at the gravity solution. In each iteration calculate the distances d and g = w / d;",
        "the new point is x = sum(a g) / sum(g), y = sum(b g) / sum(g). Repeat until (x, y) stops changing."),
      shiny::plotOutput(ns("plot"), height = "460px"),
      shiny::h4("Iterations"),
      shiny::plotOutput(ns("path_plot"), height = "400px"),
      shiny::plotOutput(ns("conv_plot"), height = "340px"),
      shiny::div(style = "max-height:420px; overflow:auto;", shiny::tableOutput(ns("history"))),
      shiny::h4(shiny::textOutput(ns("work_title"))),
      shiny::div(style = "overflow-x:auto;", shiny::tableOutput(ns("work_table"))),
      shiny::h4("Comparison of the solutions"),
      shiny::tableOutput(ns("compare"))
    )
  )
}

# Cumulative weights as steps, with the W/2 line
sf_plot_cumulative <- function(m) {
  old <- graphics::par(mfrow = c(1, 2), mar = c(4.2, 5, 4, 1)); on.exit(graphics::par(old))
  for (k in 1:2) {
    t <- m[[k]]$table; axis <- c("x", "y")[k]
    z <- unique(t$Coordinate)
    cw <- vapply(z, function(v) max(t$`Cumulative weight`[t$Coordinate == v]), numeric(1))
    lim <- fl_range(z)
    graphics::plot(NA, xlim = lim, ylim = c(0, max(cw) * 1.08), las = 1, xlab = paste(axis, "coordinate"), ylab = "Cumulative weight",
      main = paste0("Optimal ", axis, ": ", sf_interval(m[[k]])))
    graphics::grid(col = fl_col[["grid"]], lty = 1)
    if (m[[k]]$hi > m[[k]]$lo) graphics::rect(m[[k]]$lo, 0, m[[k]]$hi, max(cw), border = NA, col = grDevices::adjustcolor(fl_col[["orange"]], 0.2))
    graphics::lines(c(lim[1L], z, lim[2L]), c(0, cw, max(cw)), type = "s", lwd = 2.5, col = fl_col[["blue"]])
    graphics::points(z, cw, pch = 19, col = fl_col[["blue"]])
    graphics::abline(h = m[[k]]$half, lty = 2, lwd = 2, col = fl_col[["dark"]])
    graphics::segments(m[[k]]$lo, 0, m[[k]]$lo, m[[k]]$half, lwd = 3, col = fl_col[["orange"]])
    graphics::mtext(paste0("Dashed line: W/2 = ", fl_fmt(m[[k]]$half), ", orange: median"), 3, line = 0.4, cex = 0.85)
  }
}

sf_interval <- function(m, digits = 4) {
  if (m$hi == m$lo) fl_fmt(m$lo, digits) else paste0("[", fl_fmt(m$lo, digits), ", ", fl_fmt(m$hi, digits), "]")
}

# Total weighted distance along x and along y: straight pieces, flat part = all optimal values
sf_plot_curves <- function(d, m) {
  old <- graphics::par(mfrow = c(1, 2), mar = c(4.2, 5.5, 3, 1)); on.exit(graphics::par(old))
  for (k in 1:2) {
    a <- if (k == 1L) d$x else d$y; axis <- c("x", "y")[k]
    f <- function(z) vapply(z, function(v) sum(d$load * abs(v - a)), numeric(1))
    z <- sort(unique(c(fl_range(a, 0.2), a)))
    low <- f(m[[k]]$lo)
    graphics::plot(z, f(z), type = "l", lwd = 2.5, col = fl_col[["blue"]], yaxt = "n", ylim = range(0, f(z)), xlab = paste(axis, "coordinate"), ylab = "",
      main = paste0(axis, "-cost, minimum ", fl_fmt(low)), panel.first = graphics::grid(col = fl_col[["grid"]], lty = 1))
    fl_axis(2)
    graphics::mtext(paste0("Sum of w |", axis, " - ", c("a", "b")[k], "|"), 2, line = 4)
    graphics::points(unique(a), f(unique(a)), pch = 19, col = fl_col[["blue"]])
    graphics::segments(m[[k]]$lo, low, m[[k]]$hi, low, lwd = 6, col = fl_col[["orange"]])
    graphics::points(c(m[[k]]$lo, m[[k]]$hi), c(low, low), pch = 19, cex = 1.5, col = fl_col[["orange"]])
  }
}

# Map with lines of equal total cost
sf_plot_contour <- function(d, sites, cost, main, extra) {
  old <- graphics::par(no.readonly = TRUE); on.exit(graphics::par(old))
  p <- cbind(d$x, d$y)
  fl_map(c(d$x, sites$x), c(d$y, sites$y), main, right = 17)
  u <- graphics::par("usr")
  gx <- seq(u[1L], u[2L], length.out = 140); gy <- seq(u[3L], u[4L], length.out = 100)
  z <- outer(gx, gy, Vectorize(function(a, b) cost(p, d$load, c(a, b))))
  # Lines are closer to each other near the lowest cost
  low <- min(z); high <- max(z[outer(gx >= min(d$x) & gx <= max(d$x), gy >= min(d$y) & gy <= max(d$y))], low + 1e-9)
  levels <- unique(signif(low + (high - low) * c(0.01, 0.04, 0.1, 0.18, 0.28, 0.4, 0.55, 0.75, 1), 3))
  graphics::contour(gx, gy, z, levels = levels, labels = formatC(levels, format = "fg", digits = 8, big.mark = ","), add = TRUE,
                    col = "#7F9BBD", labcex = 0.8)
  graphics::points(d$x, d$y, pch = 21, bg = grDevices::adjustcolor(fl_col[["blue"]], 0.65), col = "white", cex = fl_bubble(d$load))
  if (!is.null(sites)) {
    graphics::points(sites$x, sites$y, pch = 0, cex = 1.5, lwd = 2, col = fl_col[["purple"]])
  }
  item <- extra()
  every_x <- c(d$x, sites$x); every_y <- c(d$y, sites$y)
  fl_labels(every_x, every_y, fl_short(c(d$Name, sites$Name)), c(every_x, item$x), c(every_y, item$y),
            col = rep(fl_col[c("dark", "purple")], c(nrow(d), length(sites$x))))
  fl_side_legend(c("Existing point (size = weight)", if (!is.null(sites)) "Alternative site", item$text, "Equal total cost"),
    pch = c(19, if (!is.null(sites)) 0, item$pch, NA), lty = c(NA, if (!is.null(sites)) NA, item$lty, 1), pt.lwd = 2, lwd = 2,
    col = c(fl_col[["blue"]], if (!is.null(sites)) fl_col[["purple"]], item$col, "#7F9BBD"), pt.cex = 1.3, y.intersp = 1.3, cex = 0.95)
}

# The path from close up, with the iteration numbers
sf_plot_path <- function(d, h, last) {
  old <- graphics::par(no.readonly = TRUE); on.exit(graphics::par(old))
  size <- max(diff(range(h$x)), diff(range(h$y)))
  fl_map(h$x, h$y, "Close-up of the iterations", right = 15)
  u <- graphics::par("usr")
  gx <- seq(u[1L], u[2L], length.out = 90); gy <- seq(u[3L], u[4L], length.out = 60)
  p <- cbind(d$x, d$y)
  z <- outer(gx, gy, Vectorize(function(a, b) sf_eucl_cost(p, d$load, c(a, b))))
  graphics::contour(gx, gy, z, nlevels = 8, add = TRUE, col = "#7F9BBD", labcex = 0.8)
  graphics::lines(h$x, h$y, lwd = 2, col = fl_col[["orange"]])
  graphics::points(h$x, h$y, pch = 19, col = fl_col[["orange"]])
  graphics::points(h$x[1L], h$y[1L], pch = 17, cex = 1.6, col = fl_col[["dark"]])
  graphics::points(last[1L], last[2L], pch = 4, cex = 2, lwd = 4, col = fl_col[["dark"]])
  # Numbers only where the points are not too close to each other
  show <- h$Iteration > 0 & !is.na(h$Change) & h$Change > 0.03 * size & h$Iteration <= 12
  if (any(show)) fl_labels(h$x[show], h$y[show], h$Iteration[show], h$x, h$y, cex = 1)
  fl_side_legend(c("Gravity solution (start)", "Iterations", "Last point", "Equal total cost"), pch = c(17, 19, 4, NA), lty = c(NA, 1, NA, 1),
    pt.lwd = 2, lwd = 2, col = c(fl_col[["dark"]], fl_col[["orange"]], fl_col[["dark"]], "#7F9BBD"), pt.cex = 1.3, y.intersp = 1.3, cex = 0.95)
}

sf_plot_convergence <- function(h) {
  old <- graphics::par(mfrow = c(1, 2), mar = c(4.2, 6, 3, 1)); on.exit(graphics::par(old))
  # The last iterations change almost nothing, so the plots show the first part only
  all_n <- nrow(h)
  size <- max(diff(range(h$x)), diff(range(h$y)))
  h <- h[seq_len(min(all_n, max(11L, max(which(is.na(h$Change) | h$Change > 0.005 * size)) + 2L))), ]
  type <- if (nrow(h) > 40L) "l" else "o"
  part <- if (nrow(h) < all_n) paste0(" (first ", max(h$Iteration), " iterations)") else ""
  graphics::plot(h$Iteration, h$f, type = type, pch = 19, lwd = 2, col = fl_col[["blue"]], yaxt = "n", xlab = "Iteration", ylab = "",
    main = paste0("Total weighted distance", part), panel.first = graphics::grid(col = fl_col[["grid"]], lty = 1))
  fl_axis(2)
  graphics::mtext("f(x, y)", 2, line = 4.8)
  all <- range(h$x, h$y); space <- max(diff(all), 1e-6)
  graphics::plot(NA, xlim = range(h$Iteration, 1), ylim = all + c(-0.05, 0.2) * space, las = 1, xlab = "Iteration", ylab = "",
    main = paste0("New facility: x and y", part))
  graphics::grid(col = fl_col[["grid"]], lty = 1)
  graphics::mtext("Coordinate", 2, line = 4.2)
  graphics::lines(h$Iteration, h$x, type = type, pch = 19, lwd = 2, col = fl_col[["orange"]])
  graphics::lines(h$Iteration, h$y, type = type, pch = 17, lwd = 2, col = fl_col[["green"]])
  graphics::legend("top", c("x", "y"), col = fl_col[c("orange", "green")], pch = c(19, 17), lwd = 2, horiz = TRUE, bty = "n")
}

single_facility_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ex1 <- sf_examples[["Problem 4: spare-parts store (worksheet)"]]
    upload <- fl_upload_server(input, output, session, sf_tables, list(
      "existing points" = fl_points_example(ex1$points, c("Name", "x", "y", "Weight")),
      "alternative sites" = fl_points_example(ex1$sites, c("Name", "x", "y"))))
    shiny::observeEvent(input$example, {
      ex <- sf_examples[[input$example]]
      shiny::updateTextAreaInput(session, "points", value = ex$points)
      shiny::updateTextAreaInput(session, "sites", value = ex$sites)
    }, ignoreInit = TRUE)

    data <- shiny::reactive({
      src <- if (is.null(input$src)) "example" else input$src
      if (src == "upload") {
        u <- upload()
        raw <- u$first; raw2 <- u$second; notes <- u$notes
      } else {
        ex <- if (src == "type") list(points = input$points, sites = input$sites) else
          sf_examples[[if (is.null(input$example)) 1L else input$example]]
        raw <- fl_guard(fl_split_text(ex$points))
        raw2 <- if (!is.null(ex$sites) && grepl("[^[:space:]]", ex$sites)) fl_guard(fl_split_text(ex$sites))
        notes <- character(0)
      }
      p <- fl_guard(fl_points(raw, "Existing points", load_title = "weight"))
      s <- if (is.null(raw2)) NULL else fl_guard(fl_points(raw2, "Alternative sites", load = FALSE))
      list(points = p$data, sites = s$data, notes = c(notes, p$notes, s$notes))
    })
    med <- shiny::reactive({
      d <- data()$points
      list(sf_median(d$x, d$load, d$Name), sf_median(d$y, d$load, d$Name))
    })
    weis <- shiny::reactive({
      shiny::validate(
        shiny::need(length(input$tol) == 1L && is.finite(input$tol) && input$tol >= 1e-10 && input$tol <= 1, "The stopping value must be between 1e-10 and 1."),
        shiny::need(length(input$limit) == 1L && is.finite(input$limit) && input$limit >= 1 && input$limit <= 5000, "The number of iterations must be between 1 and 5000."))
      d <- data()$points
      sf_weiszfeld(cbind(d$x, d$y), d$load, input$tol, as.integer(input$limit))
    })
    xy <- function(z) paste0("(", fl_fmt(z[1L], 4), ", ", fl_fmt(z[2L], 4), ")")

    output$notes <- shiny::renderUI(fl_notes(data()$notes))
    output$median_summary <- shiny::renderText({
      d <- data()$points; m <- med()
      paste0("Total weight W = ", fl_fmt(sum(d$load), 4), ", W/2 = ", fl_fmt(m[[1L]]$half, 4), " | Optimal x: ", sf_interval(m[[1L]]),
        " | Optimal y: ", sf_interval(m[[2L]]), " | Minimum total weighted distance: ", fl_fmt(sf_rect_cost(cbind(d$x, d$y), d$load, c(m[[1L]]$lo, m[[2L]]$lo))))
    })
    median_table <- function(t, axis) {
      out <- data.frame(t$Point, fl_fmt(t$Coordinate, 4), fl_fmt(t$Weight, 4), fl_fmt(t$`Cumulative weight`, 4), t$Status)
      names(out) <- c("Point", axis, "Weight", "Cum. weight", "")
      out
    }
    output$xtab <- shiny::renderTable(median_table(med()[[1L]]$table, "x"), align = "lrrrl")
    output$ytab <- shiny::renderTable(median_table(med()[[2L]]$table, "y"), align = "lrrrl")
    output$cum_plot <- shiny::renderPlot(execOnResize = TRUE, sf_plot_cumulative(med()))
    output$curve_plot <- shiny::renderPlot(execOnResize = TRUE, sf_plot_curves(data()$points, med()))
    output$contour_rect <- shiny::renderPlot(execOnResize = TRUE, {
      m <- med()
      sf_plot_contour(data()$points, data()$sites, sf_rect_cost, "Lines of equal total rectilinear distance", function() {
        a <- c(m[[1L]]$lo, m[[1L]]$hi); b <- c(m[[2L]]$lo, m[[2L]]$hi)
        if (a[1L] < a[2L] && b[1L] < b[2L]) graphics::rect(a[1L], b[1L], a[2L], b[2L], col = grDevices::adjustcolor(fl_col[["orange"]], 0.3), border = fl_col[["orange"]], lwd = 2)
        else if (a[1L] < a[2L] || b[1L] < b[2L]) graphics::segments(a[1L], b[1L], a[2L], b[2L], col = fl_col[["orange"]], lwd = 5)
        else graphics::points(a[1L], b[1L], pch = 4, cex = 2, lwd = 4, col = fl_col[["orange"]])
        one <- a[1L] == a[2L] && b[1L] == b[2L]
        list(text = if (one) "Optimal location" else "All optimal locations", pch = if (one) 4 else 15, lty = NA, col = fl_col[["orange"]],
             x = mean(a), y = mean(b))
      })
    })
    output$sites_ui <- shiny::renderUI({
      if (is.null(data()$sites)) return(NULL)
      shiny::tagList(shiny::h4("Alternative sites"), shiny::tableOutput(session$ns("sites_table")),
                     shiny::textOutput(session$ns("sites_text")), shiny::plotOutput(session$ns("sites_plot"), height = "280px"))
    })
    site_cost <- shiny::reactive({
      d <- data(); shiny::req(d$sites)
      p <- cbind(d$points$x, d$points$y); z <- cbind(d$sites$x, d$sites$y)
      data.frame(Name = d$sites$Name, x = d$sites$x, y = d$sites$y, rect = apply(z, 1L, function(v) sf_rect_cost(p, d$points$load, v)),
                 eucl = apply(z, 1L, function(v) sf_eucl_cost(p, d$points$load, v)))
    })
    output$sites_table <- shiny::renderTable({
      s <- site_cost()
      data.frame(Site = s$Name, x = fl_fmt(s$x, 4), y = fl_fmt(s$y, 4), `Total rectilinear distance` = fl_fmt(s$rect),
                 `Total Euclidean distance` = fl_fmt(s$eucl), check.names = FALSE)
    }, align = "lrrrr")
    output$sites_text <- shiny::renderText({
      s <- site_cost(); best <- s$rect <= min(s$rect) + 1e-9 * max(1, min(s$rect))
      paste0("If the optimal location is not available, choose ", paste(s$Name[best], collapse = " or "), " (rectilinear total ", fl_fmt(min(s$rect)), ").")
    })
    output$sites_plot <- shiny::renderPlot(execOnResize = TRUE, {
      s <- site_cost(); s <- s[order(s$rect), ]; d <- data()$points; m <- med()
      low <- sf_rect_cost(cbind(d$x, d$y), d$load, c(m[[1L]]$lo, m[[2L]]$lo))
      fl_hbars(c(low, s$rect), c("Optimum", s$Name), "Total weighted rectilinear distance", "f(x, y)",
               col = c(fl_col[["orange"]], fl_col[["purple"]], rep(fl_col[["light"]], nrow(s) - 1L)))
    })

    output$weis_summary <- shiny::renderText({
      a <- weis(); h <- a$history; n <- max(h$Iteration)
      paste0("Gravity solution: ", xy(c(h$x[1L], h$y[1L])), ", f = ", fl_fmt(h$f[1L]), " | ",
        if (a$reason == "limit") paste0("After ", n, " iterations: ") else "Optimal location: ", xy(a$x), ", f = ", fl_fmt(a$f),
        if (a$reason != "limit") paste0(" (", n, " iterations)"))
    })
    output$weis_note <- shiny::renderText({
      a <- weis()
      at <- if (is.null(a$point)) "" else data()$points$Name[data()$points$x == a$point[1L] & data()$points$y == a$point[2L] & data()$points$load > 0][1L]
      paste0(
        if (a$reason == "limit") "The maximum number of iterations was reached, so this is not the final answer yet. ",
        if (length(a$moved)) paste0("In iteration ", a$moved[1L], " the point was exactly on an existing facility, where w / d cannot be calculated; it was moved a little in the direction with lower cost. "),
        if (!is.null(a$point)) paste0("The optimal location is the existing point ", at, ": the weight there is at least as large as the combined pull of all other points."))
    })
    output$plot <- shiny::renderPlot(execOnResize = TRUE, {
      a <- weis(); h <- a$history
      sf_plot_contour(data()$points, data()$sites, sf_eucl_cost, "Weiszfeld path on lines of equal Euclidean cost", function() {
        graphics::lines(h$x, h$y, lwd = 2, col = fl_col[["orange"]])
        graphics::points(h$x, h$y, pch = 19, cex = 0.5, col = fl_col[["orange"]])
        graphics::points(h$x[1L], h$y[1L], pch = 17, cex = 1.5, col = fl_col[["dark"]])
        graphics::points(a$x[1L], a$x[2L], pch = 4, cex = 2, lwd = 4, col = fl_col[["orange"]])
        list(text = c("Gravity solution (start)", "Iterations", if (a$reason == "limit") "Last iteration" else "Optimal location"), pch = c(17, 19, 4), lty = c(NA, 1, NA),
             col = c(fl_col[["dark"]], fl_col[["orange"]], fl_col[["orange"]]), x = c(h$x[1L], a$x[1L]), y = c(h$y[1L], a$x[2L]))
      })
    })
    output$path_plot <- shiny::renderPlot(execOnResize = TRUE, {
      a <- weis()
      shiny::req(nrow(a$history) > 1L)
      sf_plot_path(data()$points, a$history, a$x)
    })
    output$conv_plot <- shiny::renderPlot(execOnResize = TRUE, {
      h <- weis()$history
      shiny::validate(shiny::need(nrow(h) > 1L, "The gravity solution is already optimal, so there are no iterations to show."))
      sf_plot_convergence(h)
    })
    output$history <- shiny::renderTable({
      h <- weis()$history
      out <- data.frame(Iteration = as.character(h$Iteration), x = formatC(h$x, format = "f", digits = 5), y = formatC(h$y, format = "f", digits = 5),
        `Total weighted distance` = formatC(h$f, format = "f", digits = 4, big.mark = ","),
        `Change of (x, y)` = ifelse(is.na(h$Change), "", formatC(h$Change, format = "f", digits = 6)), check.names = FALSE)
      if (nrow(out) > 110L) out <- rbind(out[1:100, ], rep("...", 5L), out[nrow(out) - 4:0, ])
      out
    }, align = "lrrrr")
    work_k <- shiny::reactive({
      k <- input$work; n <- max(weis()$history$Iteration)
      if (length(k) != 1L || !is.finite(k)) k <- 1
      min(max(1, floor(k)), max(n, 1))
    })
    output$work_title <- shiny::renderText(paste("Calculation of iteration", work_k()))
    output$work_table <- shiny::renderTable({
      h <- weis()$history; k <- work_k(); d <- data()$points
      z <- c(h$x[k], h$y[k])
      t <- sf_work(d, z)
      shiny::validate(shiny::need(all(is.finite(t$g)), "The point is exactly on an existing facility (d = 0), so w / d cannot be calculated."))
      f <- function(v, n = 3) fl_fmt(v, n)
      data.frame(Point = c(t$Name, "Sum", paste0("New point: x = ", f(sum(t$ag), 3), " / ", f(sum(t$g), 3), " = ", f(sum(t$ag) / sum(t$g), 4),
                                               ", y = ", f(sum(t$bg), 3), " / ", f(sum(t$g), 3), " = ", f(sum(t$bg) / sum(t$g), 4))),
        `(a, b)` = c(paste0("(", f(t$a), ", ", f(t$b), ")"), "", ""), w = c(f(t$w), "", ""), d = c(f(t$d), "", ""),
        `g = w / d` = c(f(t$g), f(sum(t$g)), ""), `a x g` = c(f(t$ag), f(sum(t$ag)), ""), `b x g` = c(f(t$bg), f(sum(t$bg)), ""), check.names = FALSE)
    }, align = "lrrrrrr")
    output$compare <- shiny::renderTable({
      d <- data()$points; p <- cbind(d$x, d$y); m <- med(); a <- weis()
      z <- rbind(c(m[[1L]]$lo, m[[2L]]$lo), c(a$history$x[1L], a$history$y[1L]), a$x)
      data.frame(Solution = c("Weighted median (rectilinear minisum)", "Gravity solution (squared Euclidean)", "Weiszfeld (Euclidean minisum)"),
        x = c(sf_interval(m[[1L]]), fl_fmt(z[2:3, 1L], 4)), y = c(sf_interval(m[[2L]]), fl_fmt(z[2:3, 2L], 4)),
        `Total rectilinear distance` = fl_fmt(apply(z, 1L, function(v) sf_rect_cost(p, d$load, v))),
        `Total Euclidean distance` = fl_fmt(apply(z, 1L, function(v) sf_eucl_cost(p, d$load, v))), check.names = FALSE)
    }, align = "lrrrr")
  })
}
