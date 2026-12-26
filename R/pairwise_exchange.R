# Assignment 4 - Facility Layout: Pairwise exchange (CRAFT idea).
# Every pair of departments is evaluated by swapping the two centroids; the best exchange
# is applied until no exchange reduces the cost. Department shapes are not recomputed.
# Example: lecture Example 10.4 (slides 43-49).

pe_examples <- list(
  "Example 10.4: four departments (lecture)" = list(
    names = "A, B, C, D", xy = "30,35\n80,35\n20,10\n70,10",
    flow = "0,2,7,4\n3,0,5,5\n6,7,0,3\n8,2,3,0")
)

pe_tables <- list(
  list(label = "centroids", pattern = "centroid|coord|point|location|department|merkez|koordinat|konum"),
  list(label = "flows", pattern = "flow|trip|move|load|akis|sefer"))

pairwise_exchange_cost <- function(coords, flow) sum(flow * pe_distance(coords))

# Rectilinear distances between the centroids
pe_distance <- function(coords) {
  abs(outer(coords[, 1], coords[, 1], "-")) + abs(outer(coords[, 2], coords[, 2], "-"))
}

pairwise_exchange_solve <- function(coords, flow, departments) {
  n <- nrow(coords)
  pairs <- utils::combn(n, 2L)
  swap <- function(z, i, j) {
    z[c(i, j), ] <- z[c(j, i), , drop = FALSE]
    z
  }
  current <- coords
  initial_cost <- pairwise_exchange_cost(current, flow)
  current_cost <- initial_cost
  history <- list()
  steps <- data.frame(Iteration = 0L, Exchange = "Initial layout",
                      Cost = initial_cost, Saving = 0, stringsAsFactors = FALSE)
  iteration <- 1L
  repeat {
    predicted <- vapply(seq_len(ncol(pairs)), function(k) {
      pairwise_exchange_cost(swap(current, pairs[1, k], pairs[2, k]), flow)
    }, numeric(1))
    # Very small differences are only rounding, not a real saving.
    tol <- 1e-10 * max(1, abs(current_cost))
    best <- which(predicted <= min(predicted) + tol)[1L]
    improves <- predicted[best] < current_cost - tol
    selected <- rep("", length(predicted))
    if (improves) selected[best] <- "Applied"
    labels <- paste(departments[pairs[1, ]], departments[pairs[2, ]], sep = " - ")
    history[[iteration]] <- data.frame(
      Iteration = iteration, Exchange = labels,
      `Current cost` = current_cost, `Candidate cost` = predicted,
      Change = predicted - current_cost, Decision = selected,
      check.names = FALSE, stringsAsFactors = FALSE)
    if (!improves) break
    current <- swap(current, pairs[1, best], pairs[2, best])
    steps <- rbind(steps, data.frame(Iteration = iteration, Exchange = labels[best],
                                   Cost = predicted[best], Saving = current_cost - predicted[best],
                                   stringsAsFactors = FALSE))
    current_cost <- predicted[best]
    iteration <- iteration + 1L
  }
  list(initial_cost = initial_cost, final_cost = current_cost,
       final = current, steps = steps, candidates = do.call(rbind, history))
}

pe_prepare <- function(raw_xy, raw_flow, typed_names = NULL) {
  fl <- fl_matrix(raw_flow, "Flows")
  n <- nrow(fl$values)
  p <- fl_records(raw_xy, "Centroids", list(
    x = list(pattern = "^(x|xi|a|ai|xbar)$|^x(coord|koord|pos|cent|m$|ft)|centroidx", title = "x coordinate"),
    y = list(pattern = "^(y|yi|b|bi|ybar)$|^y(coord|koord|pos|cent|m$|ft)|centroidy", title = "y coordinate")), prefix = "Dept ")
  notes <- c(p$notes, fl$notes)
  if (nrow(p$data) != n) fl_stop("There are ", nrow(p$data), " centroids, but the flow matrix has ", n, " departments.")
  xy <- as.matrix(p$data[, c("x", "y")])
  dimnames(xy) <- NULL
  has_names <- !identical(p$data$Name, paste0("Dept ", seq_len(n)))
  names <- if (has_names) p$data$Name else fl$rows
  if (has_names && !is.null(fl$rows)) {
    k <- fl_match(p$data$Name, fl$rows)
    if (anyNA(k)) fl_stop("These departments have a centroid but no row in the flow matrix: ", fl_list(p$data$Name[is.na(k)]), ".")
    if (any(k != seq_len(n))) notes <- c(notes, "The flows were put in the same department order as the centroids.")
    fl$values <- fl$values[k, k]
  }
  if (is.null(names)) names <- if (is.null(typed_names)) p$data$Name else fl_typed_names(typed_names, n, "Department names")
  if (n < 2L || n > 30L) fl_stop("Enter 2 to 30 departments.")
  flow <- fl$values
  flow[is.na(flow)] <- 0
  list(names = names, xy = xy, flow = flow, notes = notes)
}

pairwise_exchange_ui <- function(id) {
  ns <- shiny::NS(id)
  ex <- pe_examples[[1L]]
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      shiny::h3("Pairwise Exchange (CRAFT Idea)"),
      fl_data_ui(ns, names(pe_examples), tables = pe_tables, templates = c(centroids = 1, flows = 2),
        help = paste("Centroids: one row per department with its name, x and y. Flows: a square matrix",
                     "(rows = from, columns = to) with the department names in the first row and column."),
        typed = shiny::tagList(
          shiny::textInput(ns("departments"), "Department names", ex$names),
          shiny::textAreaInput(ns("coordinates"), "Centroids (x, y; one department per row)", ex$xy, rows = 5),
          shiny::textAreaInput(ns("flow"), "Flow matrix (rows: from, columns: to)", ex$flow, rows = 5))),
      shiny::helpText("The method starts from the given layout, compares all pairs and applies the best exchange until no exchange reduces the cost.")
    ),
    shiny::mainPanel(
      shiny::h3("Pairwise exchange results"),
      shiny::strong(shiny::textOutput(ns("summary"))),
      shiny::uiOutput(ns("notes")),
      shiny::helpText("Cost = sum of flow x rectilinear distance between the centroids. The final layout is a local optimum:",
        "a different starting layout can give a different (even better) result. If two exchanges are equally good, the first one is applied."),
      shiny::h4("Applied exchanges"), shiny::tableOutput(ns("steps")),
      shiny::plotOutput(ns("cost_plot"), height = "320px"),
      shiny::h4("Layout before and after"),
      shiny::plotOutput(ns("layout_plot"), height = "400px"),
      shiny::h4("Candidate exchanges"),
      shiny::uiOutput(ns("iteration_ui")),
      shiny::plotOutput(ns("candidate_plot"), height = "380px"),
      shiny::h4("All candidate exchanges by iteration"),
      shiny::div(style = "overflow-x:auto;", shiny::tableOutput(ns("candidates"))),
      shiny::helpText("A negative change is a saving. In the last iteration no exchange reduces the cost, so the method stops."),
      shiny::h4("Flow x distance: initial layout"), shiny::uiOutput(ns("initial_table")),
      shiny::h4("Flow x distance: final layout"), shiny::uiOutput(ns("final_table")),
      shiny::h4("Centroids"), shiny::tableOutput(ns("coordinates_out")),
      shiny::wellPanel(shiny::h4("Difference from the lecture example"),
        shiny::p("As the assignment asks, an exchange here only swaps the two centroids. In Example 10.4 of the lecture, the real",
          "department shapes change after each exchange (A becomes L-shaped) and the true centroids are computed again. So iteration 1",
          "is the same (A - C, predicted cost 2,715), but the lecture continues with the actual cost 2,810 and ends at 2,530.",
          "The lecture also skips B - C, because these departments are not adjacent and have different areas; here all pairs are compared."))
    )
  )
}

pe_plot_layout <- function(r) {
  old <- graphics::par(mfrow = c(1, 2), mar = c(4.2, 4.2, 4, 1)); on.exit(graphics::par(old))
  both <- r$flow + t(r$flow)
  n <- length(r$names)
  # With many departments only the largest flows are drawn
  sizes <- sort(both[upper.tri(both) & both > 0], decreasing = TRUE)
  limit <- if (length(sizes) > 15L) sizes[15L] else 0
  for (k in 1:2) {
    z <- if (k == 1) r$initial else r$final
    graphics::plot(NA, xlim = fl_range(r$initial[, 1], 0.2), ylim = fl_range(r$initial[, 2], 0.25), asp = 1, las = 1,
      xlab = "x coordinate", ylab = "y coordinate",
      main = paste0(if (k == 1) "Initial layout, cost " else "Final layout, cost ", fl_fmt(if (k == 1) r$initial_cost else r$final_cost)))
    graphics::grid(col = fl_col[["grid"]], lty = 1)
    for (i in seq_len(n - 1L)) for (j in (i + 1L):n) if (both[i, j] > 0 && both[i, j] >= limit) {
      graphics::segments(z[i, 1], z[i, 2], z[j, 1], z[j, 2], col = fl_col[["light"]], lwd = 1 + 7 * both[i, j] / max(both))
      if (n <= 5L) {
        # The number stands at one third of the line, so crossing lines do not hide it
        w <- 0.36
        graphics::text(z[i, 1] * (1 - w) + z[j, 1] * w, z[i, 2] * (1 - w) + z[j, 2] * w, fl_fmt(both[i, j]), cex = 0.9)
      }
    }
    moved <- rowSums(abs(r$final - r$initial)) > 0
    graphics::points(z, pch = 21, cex = if (n > 12L) 3 else 4.5, bg = ifelse(moved, fl_col[["orange"]], fl_col[["blue"]]), col = "white")
    if (max(nchar(r$names)) <= 3L) graphics::text(z, labels = r$names, col = "white", cex = 0.9, font = 2) else
      fl_labels(z[, 1], z[, 2], fl_short(r$names, 14L), cex = 0.85)
    graphics::mtext(paste0("Line width = flow in both directions", if (limit > 0) " (largest flows)", ", orange = moved"), 3, line = 0.3, cex = 0.8)
  }
}

pe_plot_cost <- function(r) {
  s <- r$steps
  old <- graphics::par(mar = c(4.2, 6, 3, 1)); on.exit(graphics::par(old))
  lab <- if (nrow(s) > 8L) s$Iteration else paste0(s$Iteration, ": ", fl_short(s$Exchange, 20L))
  b <- graphics::barplot(s$Cost, names.arg = lab, col = c(fl_col[["light"]], rep(fl_col[["blue"]], nrow(s) - 1L)), border = NA,
    yaxt = "n", ylim = c(0, max(s$Cost, 1) * 1.15), main = "Total cost after each applied exchange", xlab = "Iteration and exchange", width = 1,
    xlim = c(0, max(5, 1.2 * nrow(s))))
  fl_axis(2)
  graphics::mtext("Flow x distance", 2, line = 4.5)
  graphics::text(b, s$Cost, fl_fmt(s$Cost), pos = 3, cex = 0.9, xpd = NA)
}

pe_plot_candidates <- function(r, iteration) {
  x <- r$candidates[r$candidates$Iteration == iteration, ]
  x <- x[order(x$`Candidate cost`), ]
  more <- nrow(x) > 20L
  x <- utils::head(x, 20L)
  now <- x$`Current cost`[1L]
  names <- fl_short(x$Exchange, 26L)
  cex <- if (nrow(x) > 14L) 0.75 else 0.95
  col <- ifelse(x$Decision == "Applied", fl_col[["orange"]], ifelse(x$Change < 0, fl_col[["blue"]], fl_col[["light"]]))
  old <- graphics::par(mar = c(4.2, fl_margin(names, cex), 3, 15)); on.exit(graphics::par(old))
  b <- graphics::barplot(rev(x$`Candidate cost`), names.arg = rev(names), horiz = TRUE, las = 1, col = rev(col), border = NA, xaxt = "n",
    xlim = c(0, max(x$`Candidate cost`, now, 1) * 1.22), xlab = "Cost after the exchange", cex.names = cex,
    main = paste0("Iteration ", iteration, ": cost of each candidate exchange", if (more) " (20 best)" else ""))
  fl_axis(1)
  graphics::abline(v = now, lty = 2, lwd = 2, col = fl_col[["dark"]])
  change <- rev(x$Change)
  graphics::text(pmax(rev(x$`Candidate cost`), now), b,
    paste0(fl_fmt(rev(x$`Candidate cost`)), " (", ifelse(change > 0, "+", ""), fl_fmt(change), ")"), pos = 4, cex = cex * 0.95, xpd = NA)
  fl_side_legend(c("Best exchange (applied)", "Reduces the cost", "Does not reduce the cost", "Current cost"),
    fill = c(fl_col[c("orange", "blue", "light")], NA), border = NA, lty = c(NA, NA, NA, 2), lwd = c(NA, NA, NA, 2), cex = 0.9)
}

pairwise_exchange_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ex1 <- pe_examples[[1L]]
    xy1 <- data.frame(Department = fl_typed_split(ex1$names), fl_split_text(ex1$xy))
    names(xy1)[2:3] <- c("x", "y")
    upload <- fl_upload_server(input, output, session, pe_tables,
                               list(centroids = xy1, flows = fl_matrix_example(ex1$names, ex1$flow)))
    shiny::observeEvent(input$example, {
      ex <- pe_examples[[input$example]]
      shiny::updateTextInput(session, "departments", value = ex$names)
      shiny::updateTextAreaInput(session, "coordinates", value = ex$xy)
      shiny::updateTextAreaInput(session, "flow", value = ex$flow)
    }, ignoreInit = TRUE)

    result <- shiny::reactive({
      src <- if (is.null(input$src)) "example" else input$src
      if (src == "upload") {
        u <- upload()
        d <- fl_guard(pe_prepare(u$first, u$second))
        d$notes <- c(u$notes, d$notes)
      } else {
        ex <- if (src == "type") list(names = input$departments, xy = input$coordinates, flow = input$flow) else
          pe_examples[[if (is.null(input$example)) 1L else input$example]]
        d <- fl_guard(pe_prepare(fl_split_text(ex$xy), fl_split_text(ex$flow), ex$names))
      }
      r <- pairwise_exchange_solve(d$xy, d$flow, d$names)
      r$initial <- d$xy; r$flow <- d$flow; r$names <- d$names; r$notes <- d$notes
      r
    })
    output$summary <- shiny::renderText({
      r <- result()
      saving <- r$initial_cost - r$final_cost
      paste0("Initial cost: ", fl_fmt(r$initial_cost), " | Final cost: ", fl_fmt(r$final_cost),
             " | Total saving: ", fl_fmt(saving), if (r$initial_cost > 0) paste0(" (", fl_fmt(100 * saving / r$initial_cost, 1), "%)"),
             " | Applied exchanges: ", nrow(r$steps) - 1L)
    })
    output$notes <- shiny::renderUI(fl_notes(result()$notes))
    output$steps <- shiny::renderTable({
      s <- result()$steps
      data.frame(Iteration = s$Iteration, Exchange = s$Exchange, Cost = fl_fmt(s$Cost), Saving = c("", fl_fmt(s$Saving[-1L])))
    }, align = "llrr")
    output$candidates <- shiny::renderTable({
      x <- result()$candidates
      for (j in c("Current cost", "Candidate cost", "Change")) x[[j]] <- fl_fmt(x[[j]])
      x
    }, align = "llrrrl")
    output$iteration_ui <- shiny::renderUI({
      shiny::selectInput(session$ns("iteration"), "Iteration", unique(result()$candidates$Iteration))
    })
    output$candidate_plot <- shiny::renderPlot(execOnResize = TRUE, {
      r <- result()
      k <- if (is.null(input$iteration)) 1L else as.integer(input$iteration)
      pe_plot_candidates(r, if (k %in% r$candidates$Iteration) k else 1L)
    })
    output$cost_plot <- shiny::renderPlot(execOnResize = TRUE, pe_plot_cost(result()))
    output$layout_plot <- shiny::renderPlot(execOnResize = TRUE, pe_plot_layout(result()))
    cost_table <- function(r, z) {
      m <- r$flow * pe_distance(z)
      n <- nrow(m)
      m <- cbind(m, rowSums(m)); m <- rbind(m, colSums(m))
      cells <- matrix(fl_fmt(m), n + 1L)
      cells[cbind(seq_len(n), seq_len(n))] <- "-"
      fl_html_table(cells, c(r$names, "Total"), c(r$names, "Total"), "From / To", bold_last = TRUE)
    }
    output$initial_table <- shiny::renderUI(cost_table(result(), result()$initial))
    output$final_table <- shiny::renderUI(cost_table(result(), result()$final))
    output$coordinates_out <- shiny::renderTable({
      r <- result()
      data.frame(Department = r$names, `Initial x` = fl_fmt(r$initial[, 1], 4), `Initial y` = fl_fmt(r$initial[, 2], 4),
                 `Final x` = fl_fmt(r$final[, 1], 4), `Final y` = fl_fmt(r$final[, 2], 4), check.names = FALSE)
    }, align = "lrrrr")
  })
}
