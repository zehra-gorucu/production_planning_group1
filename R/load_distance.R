# Assignment 4 - Facility Location: Load-distance and centre of gravity
# ld = sum of (load x distance); centre of gravity: x* = sum(l x) / sum(l), y* = sum(l y) / sum(l).
# Examples: lecture slides 13-18 and Worksheet 2, Problems 1 and 2.

ld_examples <- list(
  "Five cities (lecture)" = list(points = paste("Cincinnati,11,6,15", "Dayton,6,10,20", "Cleveland,14,12,30",
    "Toledo,9,12,25", "Lima,13,8,40", sep = "\n"), candidates = ""),
  "Eight customers (lecture)" = list(points = paste("\"Three Rivers, MI\",7,13,5", "\"Fort Wayne, IN\",8,12,92",
    "\"Columbus, OH\",11,10,70", "\"Ashland, KY\",11,7,35", "\"Kingsport, TN\",12,4,9", "\"Akron, OH\",13,11,227",
    "\"Wheeling, WV\",14,10,16", "\"Roanoke, VA\",15,5,153", sep = "\n"), candidates = ""),
  "Problem 1: material store (worksheet)" = list(points = paste("Machining,2,8,30", "Quality Lab,6,9,15", "Assembly,9,2,40",
    "Packaging,12,6,10", "Welding,5,4,25", sep = "\n"), candidates = "A,4,6\nB,7,5\nC,9,7"),
  "Problem 2: warehouse in Marmara (worksheet)" = list(points = paste("Plant A,2,10,15", "Plant B,4,4,25", "Plant C,8,8,30",
    "Plant D,10,2,10", "Plant E,12,7,20", sep = "\n"), candidates = "")
)

ld_tables <- list(
  list(label = "existing points", pattern = "exist|point|load|customer|demand|mevcut|nokta|yuk"),
  list(label = "candidate sites", pattern = "candidate|site|alternative|option|aday|secenek", optional = TRUE))

# Typed or example points as a table with column names, for the example files
fl_points_example <- function(text, names) {
  out <- as.data.frame(unclass(fl_split_text(text)))
  attr(out, "dec") <- NULL
  names(out) <- names
  out
}

ld_solve <- function(points, candidates, metric) {
  dx <- abs(outer(candidates$x, points$x, "-"))
  dy <- abs(outer(candidates$y, points$y, "-"))
  d <- if (metric == "eucl") sqrt(dx^2 + dy^2) else dx + dy
  ld <- sweep(d, 2L, points$load, "*")
  score <- rowSums(ld)
  best <- score <= min(score) + 1e-9 * max(1, min(score))
  list(points = points, candidates = candidates, distance = d, ld = ld, score = score, best = best,
       order = order(score, seq_along(score)))
}

ld_gravity <- function(p) {
  c(x = sum(p$load * p$x), y = sum(p$load * p$y)) / sum(p$load)
}

load_distance_ui <- function(id) {
  ns <- shiny::NS(id)
  ex <- ld_examples[[1L]]
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      shiny::h3("Load-Distance and Centre of Gravity"),
      fl_data_ui(ns, names(ld_examples), tables = ld_tables, templates = c("existing points" = 1, "candidate sites" = 2),
        help = "Existing points: one row per point with its name, x, y and load. Candidate sites: name, x and y. Without candidate sites, the existing points are the candidates.",
        typed = shiny::tagList(
          shiny::textAreaInput(ns("existing"), "Existing points (name, x, y, load)", ex$points, rows = 8),
          shiny::textAreaInput(ns("candidates"), "Candidate sites (name, x, y); leave empty to use the existing points", ex$candidates, rows = 4))),
      shiny::hr(),
      shiny::radioButtons(ns("metric"), "Distance measure", c("Rectilinear" = "rect", "Euclidean" = "eucl"), inline = TRUE)
    ),
    shiny::mainPanel(
      shiny::h3(shiny::textOutput(ns("summary"))),
      shiny::uiOutput(ns("notes")),
      shiny::h4("Load-distance score of each candidate site"),
      shiny::helpText("Load-distance score = sum of (load x distance). The site with the smallest score is preferred."),
      shiny::tableOutput(ns("ranking")),
      shiny::plotOutput(ns("score_plot"), height = "340px"),
      shiny::h4("Load x distance for each existing point"),
      shiny::helpText("The number in brackets is the load of the point."),
      shiny::div(style = "overflow-x:auto;", shiny::tableOutput(ns("detail"))),
      shiny::plotOutput(ns("stack"), height = "380px"),
      shiny::h3("Centre of gravity"),
      shiny::strong(shiny::textOutput(ns("gravity_summary"))),
      shiny::textOutput(ns("gravity_score")),
      shiny::helpText("x* = sum of (load x x) / sum of loads, y* = sum of (load x y) / sum of loads. It is a good starting point,",
        "but in general not the optimal location for rectilinear or Euclidean distance."),
      shiny::tableOutput(ns("gravity")),
      shiny::h4("Map"),
      shiny::plotOutput(ns("plot"), height = "460px")
    )
  )
}

ld_plot_map <- function(r, g, own) {
  p <- r$points; s <- r$candidates
  old <- graphics::par(no.readonly = TRUE); on.exit(graphics::par(old))
  fl_map(c(p$x, s$x, g[["x"]]), c(p$y, s$y, g[["y"]]), "Existing points, candidate sites and centre of gravity", right = 16)
  graphics::abline(v = g[["x"]], h = g[["y"]], lty = 3, col = fl_col[["dark"]])
  graphics::points(p$x, p$y, pch = 21, bg = grDevices::adjustcolor(fl_col[["blue"]], 0.6), col = "white", cex = 1.4 * fl_bubble(p$load))
  if (own) {
    graphics::points(s$x, s$y, pch = 0, cex = 1.6, lwd = 2, col = fl_col[["purple"]])
  }
  graphics::points(s$x[r$best], s$y[r$best], pch = 0, cex = 2.8, lwd = 2.5, col = fl_col[["green"]])
  graphics::points(g[["x"]], g[["y"]], pch = 4, cex = 2, lwd = 4, col = fl_col[["orange"]])
  every <- data.frame(x = c(p$x, if (own) s$x), y = c(p$y, if (own) s$y))
  fl_labels(every$x, every$y, fl_short(c(p$Name, if (own) s$Name)), c(every$x, g[["x"]]), c(every$y, g[["y"]]),
            col = rep(fl_col[c("dark", "purple")], c(nrow(p), if (own) nrow(s) else 0L)))
  fl_side_legend(c("Existing point (size = load)", if (own) "Candidate site", "Best candidate site", "Centre of gravity"),
    pch = c(19, if (own) 0, 0, 4), pt.lwd = c(1, if (own) 2, 2.5, 3), pt.cex = 1.4, y.intersp = 1.3, cex = 0.95,
    col = c(fl_col[["blue"]], if (own) fl_col[["purple"]], fl_col[["green"]], fl_col[["orange"]]))
}

ld_plot_stack <- function(r) {
  i <- rev(utils::head(r$order, 20L))
  sites <- fl_short(r$candidates$Name[i], 24L)
  # Many points: the ones with small shares are shown together
  m <- t(r$ld); name <- r$points$Name
  if (nrow(m) > 10L) {
    big <- order(-rowSums(m))[1:9]
    m <- rbind(m[big, , drop = FALSE], colSums(m[-big, , drop = FALSE])); name <- c(name[big], "Other points")
  }
  col <- fl_colours(nrow(m))
  cex <- if (length(i) > 12L) 0.75 else 0.95
  old <- graphics::par(mar = c(4.2, fl_margin(sites, cex), 3, 14)); on.exit(graphics::par(old))
  b <- graphics::barplot(m[, i, drop = FALSE], names.arg = sites, horiz = TRUE, las = 1, col = col, border = "white", xaxt = "n",
    xlim = c(0, max(r$score, 1) * 1.15), xlab = "Load x distance", main = "Which points make the score large?", cex.names = cex)
  fl_axis(1)
  graphics::text(r$score[i], b, fl_fmt(r$score[i], 1), pos = 4, cex = cex, xpd = NA)
  fl_side_legend(fl_short(name, 22L), title = "Existing point", title.adj = 0, fill = col, border = NA, cex = 0.95)
}

load_distance_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ex1 <- ld_examples[["Problem 1: material store (worksheet)"]]
    upload <- fl_upload_server(input, output, session, ld_tables, list(
      "existing points" = fl_points_example(ex1$points, c("Name", "x", "y", "Load")),
      "candidate sites" = fl_points_example(ex1$candidates, c("Name", "x", "y"))))
    shiny::observeEvent(input$example, {
      ex <- ld_examples[[input$example]]
      shiny::updateTextAreaInput(session, "existing", value = ex$points)
      shiny::updateTextAreaInput(session, "candidates", value = ex$candidates)
    }, ignoreInit = TRUE)

    data <- shiny::reactive({
      src <- if (is.null(input$src)) "example" else input$src
      if (src == "upload") {
        u <- upload()
        raw <- u$first; raw2 <- u$second; notes <- u$notes
      } else {
        ex <- if (src == "type") list(points = input$existing, candidates = input$candidates) else
          ld_examples[[if (is.null(input$example)) 1L else input$example]]
        raw <- fl_guard(fl_split_text(ex$points))
        raw2 <- if (!is.null(ex$candidates) && grepl("[^[:space:]]", ex$candidates)) fl_guard(fl_split_text(ex$candidates))
        notes <- character(0)
      }
      p <- fl_guard(fl_points(raw, "Existing points"))
      own <- !is.null(raw2)
      s <- if (own) fl_guard(fl_points(raw2, "Candidate sites", load = FALSE)) else list(data = p$data[, c("Name", "x", "y")], notes = character(0))
      list(points = p$data, candidates = s$data, own = own,
           notes = c(notes, p$notes, s$notes, if (!own) "The existing points are the candidate sites."))
    })
    metric <- shiny::reactive(if (identical(input$metric, "eucl")) "eucl" else "rect")
    result <- shiny::reactive({
      d <- data()
      ld_solve(d$points, d$candidates, metric())
    })
    gravity <- shiny::reactive(ld_gravity(data()$points))

    output$summary <- shiny::renderText({
      r <- result()
      paste0(if (sum(r$best) > 1L) "Best candidate sites (tie): " else "Best candidate site: ", paste(r$candidates$Name[r$best], collapse = "; "),
        ", load-distance score ", fl_fmt(min(r$score)), if (metric() == "eucl") " (Euclidean)" else " (rectilinear)")
    })
    output$notes <- shiny::renderUI(fl_notes(data()$notes))
    output$ranking <- shiny::renderTable({
      r <- result(); i <- r$order
      data.frame(Rank = rank(round(r$score, 8), ties.method = "min")[i], Site = r$candidates$Name[i],
        x = fl_fmt(r$candidates$x[i], 4), y = fl_fmt(r$candidates$y[i], 4), `Load-distance score` = fl_fmt(r$score[i]),
        Status = ifelse(r$best[i], "Preferred", "Alternative"), check.names = FALSE)
    }, align = "llrrrl")
    output$detail <- shiny::renderTable({
      r <- result()
      out <- data.frame(Candidate = r$candidates$Name, check.names = FALSE)
      for (j in seq_len(nrow(r$points))) {
        out[[paste0(r$points$Name[j], " (", fl_fmt(r$points$load[j]), ")")]] <-
          paste0(fl_fmt(r$points$load[j]), " x ", fl_fmt(r$distance[, j]), " = ", fl_fmt(r$ld[, j]))
      }
      out$ld <- fl_fmt(r$score)
      out
    }, align = "r")
    output$score_plot <- shiny::renderPlot(execOnResize = TRUE, {
      r <- result(); i <- utils::head(r$order, 20L)
      fl_hbars(r$score[i], r$candidates$Name[i], paste0("Load-distance score", if (length(r$score) > 20L) " (20 best sites)"),
        "Load-distance score", col = ifelse(r$best[i], fl_col[["green"]], fl_col[["light"]]), digits = 1)
    })
    output$stack <- shiny::renderPlot(execOnResize = TRUE, ld_plot_stack(result()))
    output$gravity_summary <- shiny::renderText({
      g <- gravity()
      paste0("Centre of gravity: (", fl_fmt(g[["x"]], 4), ", ", fl_fmt(g[["y"]], 4), ")")
    })
    output$gravity_score <- shiny::renderText({
      p <- data()$points; g <- gravity()
      score <- function(x, y) ld_solve(p, data.frame(x = x, y = y), metric())$score
      one <- round(g, 1)
      paste0("Load-distance score at this point (", if (metric() == "eucl") "Euclidean" else "rectilinear", "): ", fl_fmt(score(g[["x"]], g[["y"]])),
        if (any(abs(one - g) > 1e-9)) paste0(". With coordinates rounded to one decimal, as in the lecture, (", fl_fmt(one[["x"]], 1), ", ",
                                            fl_fmt(one[["y"]], 1), "): ", fl_fmt(score(one[["x"]], one[["y"]]))), ".")
    })
    output$gravity <- shiny::renderTable({
      p <- data()$points
      data.frame(Point = c(p$Name, "Total"), Load = fl_fmt(c(p$load, sum(p$load))),
        x = c(fl_fmt(p$x, 4), ""), `Load x x` = fl_fmt(c(p$load * p$x, sum(p$load * p$x))),
        y = c(fl_fmt(p$y, 4), ""), `Load x y` = fl_fmt(c(p$load * p$y, sum(p$load * p$y))), check.names = FALSE)
    }, align = "lrrrrr")
    output$plot <- shiny::renderPlot(execOnResize = TRUE, ld_plot_map(result(), gravity(), data()$own))
  })
}
