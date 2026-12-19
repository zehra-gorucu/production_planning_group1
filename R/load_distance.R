# Assignment 4 - Facility Location: Load-distance and centre of gravity
# Lecture examples: five cities (pp. 13-14), eight customers (pp. 16-17).

ld_example_data <- function(example = "cities") {
  if (identical(example, "customers")) {
    paste("Three Rivers (MI),7,13,5", "Fort Wayne (IN),8,12,92",
          "Columbus (OH),11,10,70", "Ashland (KY),11,7,35",
          "Kingsport (TN),12,4,9", "Akron (OH),13,11,227",
          "Wheeling (WV),14,10,16", "Roanoke (VA),15,5,153", sep = "\n")
  } else {
    paste("Cincinnati,11,6,15", "Dayton,6,10,20", "Cleveland,14,12,30",
          "Toledo,9,12,25", "Lima,13,8,40", sep = "\n")
  }
}

load_distance_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      shiny::h3("Load-Distance and Centre of Gravity"),
      shiny::helpText("Compare candidate sites using weighted distances and compute the centre of gravity of existing points."),
      shiny::selectInput(ns("example"), "Lecture example", c("Five cities (load-distance)" = "cities", "Eight customers (centre of gravity)" = "customers")),
      shiny::textAreaInput(ns("existing"), "Existing points (name, x, y, load)", ld_example_data(), rows = 9),
      shiny::radioButtons(ns("metric"), "Distance measure", c("Rectilinear (Manhattan)" = "rect", "Euclidean" = "eucl")),
      shiny::radioButtons(ns("mode"), "Candidate sites", c("Use existing points" = "existing", "Enter other candidate sites" = "custom")),
      shiny::conditionalPanel(condition = sprintf("input['%s'] === 'custom'", ns("mode")),
        shiny::textAreaInput(ns("candidates"), "Candidate sites (name, x, y)", "Site A,10,10\nSite B,12,9", rows = 5)),
      shiny::helpText("Enter one point per line, with comma-separated values and a dot for decimals. Loads must be nonnegative and have a positive total. Coordinates may be negative. Choose another lecture example to replace the existing data, or edit the values directly.")
    ),
    shiny::mainPanel(
      shiny::h3("Load-distance results"),
      shiny::textOutput(ns("summary")),
      shiny::helpText("Load-distance = sum of (load x distance). The lowest score among candidate sites is preferred."),
      shiny::h4("Candidate site ranking"),
      shiny::tableOutput(ns("ranking")),
      shiny::h4("Weighted distance by existing point"),
      shiny::div(style = "overflow-x:auto;", shiny::tableOutput(ns("detail"))),
      shiny::h3("Centre of gravity"),
      shiny::textOutput(ns("gravity_summary")),
      shiny::helpText("x* = sum(load x x) / sum(load); y* = sum(load x y) / sum(load). The centre of gravity minimizes weighted squared Euclidean distance; it is not necessarily optimal for rectilinear or ordinary Euclidean distance."),
      shiny::tableOutput(ns("gravity")),
      shiny::plotOutput(ns("plot"), height = "430px")
    )
  )
}

load_distance_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observeEvent(input$example, {
      shiny::updateTextAreaInput(session, "existing", value = ld_example_data(input$example))
    }, ignoreInit = TRUE)

    parse_points <- function(txt, with_load, label) {
      n <- if (with_load) 4L else 3L
      lines <- trimws(strsplit(txt, "\n", fixed = TRUE)[[1]])
      lines <- lines[nzchar(lines)]
      shiny::validate(shiny::need(length(lines) >= 1L, paste("Enter at least one", label, "point.")))
      fields <- strsplit(lines, ",", fixed = TRUE)
      shiny::validate(shiny::need(all(lengths(fields) == n), paste(label, "rows must contain", n, "comma-separated fields.")))
      m <- do.call(rbind, lapply(fields, trimws))
      names <- m[, 1L]
      vals <- matrix(suppressWarnings(as.numeric(m[, -1L, drop = FALSE])), nrow = nrow(m))
      shiny::validate(shiny::need(all(nzchar(names)) && !anyDuplicated(names), paste(label, "names must be unique and nonempty.")),
        shiny::need(all(is.finite(vals)), paste(label, "coordinates and loads must be finite numbers.")))
      p <- data.frame(Name = names, x = vals[, 1L], y = vals[, 2L], stringsAsFactors = FALSE)
      if (with_load) {
        p$Load <- vals[, 3L]
        shiny::validate(shiny::need(all(p$Load >= 0) && is.finite(sum(p$Load)) && sum(p$Load) > 0,
          "Loads must be nonnegative with a finite, positive total."))
      }
      p
    }

    existing <- shiny::reactive({
      parse_points(input$existing, TRUE, "Existing")
    })
    gravity <- shiny::reactive({
      p <- existing()
      lx <- p$Load * p$x; ly <- p$Load * p$y
      total <- sum(p$Load)
      gx <- sum(lx) / total; gy <- sum(ly) / total
      shiny::validate(shiny::need(all(is.finite(c(lx, ly, gx, gy))), "Inputs are too large to compute the centre of gravity."))
      list(x = gx, y = gy, total = total, lx = lx, ly = ly)
    })
    result <- shiny::reactive({
      p <- existing()
      candidates <- if (identical(input$mode, "custom")) parse_points(input$candidates, FALSE, "Candidate") else p[, c("Name", "x", "y"), drop = FALSE]
      dx <- abs(outer(candidates$x, p$x, "-"))
      dy <- abs(outer(candidates$y, p$y, "-"))
      d <- if (identical(input$metric, "eucl")) sqrt(dx^2 + dy^2) else dx + dy
      weighted <- sweep(d, 2L, p$Load, "*")
      scores <- rowSums(weighted)
      shiny::validate(shiny::need(all(is.finite(scores)), "Inputs are too large to compute load-distance scores."))
      best <- abs(scores - min(scores)) <= 1e-9 * max(1, abs(min(scores)))
      list(p = p, candidates = candidates, weighted = weighted, scores = scores,
           best = best, ord = order(scores, seq_along(scores)))
    })
    fmt <- function(x, digits = 4) formatC(x, format = "f", digits = digits, big.mark = ",")
    output$summary <- shiny::renderText({
      r <- result()
      paste0("Best candidate site(s): ", paste(r$candidates$Name[r$best], collapse = "; "),
        " | Minimum load-distance score: ", fmt(min(r$scores), 2))
    })
    output$ranking <- shiny::renderTable({
      r <- result(); i <- r$ord
      data.frame(Rank = rank(r$scores, ties.method = "min")[i], Site = r$candidates$Name[i],
        x = r$candidates$x[i], y = r$candidates$y[i], `Load-distance score` = r$scores[i],
        Status = ifelse(r$best[i], "Preferred", "Alternative"), check.names = FALSE)
    }, digits = 4)
    output$detail <- shiny::renderTable({
      r <- result()
      t <- data.frame(Candidate = r$candidates$Name, check.names = FALSE)
      for (j in seq_len(nrow(r$p))) {
        t[[ncol(t) + 1L]] <- r$weighted[, j]
        names(t)[ncol(t)] <- paste0(r$p$Name[j], " (", r$p$Load[j], ")")
      }
      t[[ncol(t) + 1L]] <- r$scores
      names(t)[ncol(t)] <- "Total LD"
      t
    }, digits = 4)
    output$gravity_summary <- shiny::renderText({
      g <- gravity(); p <- existing()
      dx <- abs(p$x - g$x); dy <- abs(p$y - g$y)
      eu <- identical(input$metric, "eucl")
      d <- if (eu) sqrt(dx^2 + dy^2) else dx + dy
      paste0("Centre of gravity: (", fmt(g$x), ", ", fmt(g$y), ") | Total load: ", fmt(g$total, 2),
             " | Load-distance score at the centre of gravity (", if (eu) "Euclidean" else "rectilinear",
             "): ", fmt(sum(p$Load * d), 2))
    })
    output$gravity <- shiny::renderTable({
      p <- existing(); g <- gravity()
      data.frame(Point = c(p$Name, "Total"), Load = c(p$Load, g$total),
        x = c(p$x, NA_real_), `Load x x` = c(g$lx, sum(g$lx)),
        y = c(p$y, NA_real_), `Load x y` = c(g$ly, sum(g$ly)), check.names = FALSE)
    }, digits = 4, na = "")
    output$plot <- shiny::renderPlot({
      r <- result(); g <- gravity(); p <- r$p; s <- r$candidates
      pad <- function(v) { z <- range(v); d <- diff(z); if (d == 0) d <- 1; z + c(-1, 1) * d * 0.15 }
      graphics::plot(p$x, p$y, type = "n", asp = 1, xlim = pad(c(p$x, s$x, g$x)),
        ylim = pad(c(p$y, s$y, g$y)), xlab = "x", ylab = "y", main = "Existing points, candidates and centre of gravity")
      graphics::grid()
      graphics::points(p$x, p$y, pch = 19, col = "#327D86", cex = 0.7 + 2 * sqrt(p$Load / max(p$Load)))
      if (identical(input$mode, "custom")) {
        graphics::points(s$x, s$y, pch = 1, col = "#526987", cex = 1.6)
        graphics::text(s$x, s$y, labels = s$Name, pos = 1, cex = 0.75)
      }
      graphics::text(p$x, p$y, labels = p$Name, pos = 3, cex = 0.75)
      graphics::points(s$x[r$best], s$y[r$best], pch = 1, col = "#37834D", cex = 2.8, lwd = 2)
      graphics::points(g$x, g$y, pch = 8, col = "#BD4343", cex = 1.8, lwd = 2)
      graphics::legend("bottomleft", legend = c("Existing point (size = load)", "Best candidate", "Centre of gravity"),
        pch = c(19, 1, 8), col = c("#327D86", "#37834D", "#BD4343"), bg = "white", cex = 0.75)
    })
  })
}
