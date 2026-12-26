# Assignment 4 - Facility Layout: From-to Chart
# Cost of a cell = trips x distance x cost per unit distance.
# Examples: lecture Example 10.2 (slides 10-12) and Worksheet 2, Problem 7.

ft_examples <- list(
  "Example 10.2: machine shop (lecture)" = list(
    names = "Saws, Milling, Punch press, Drills, Lathes, Sanders", unit = 0.2,
    trips = "0,43,26,14,40,0\n0,0,75,60,0,23\n0,0,0,0,45,16\n0,22,0,0,28,0\n0,45,0,30,0,60\n0,12,0,0,0,0",
    distances = "0,18,40,30,65,24\n18,0,38,75,16,30\n40,38,0,22,38,12\n30,75,22,0,50,46\n65,16,38,50,0,60\n24,30,12,46,60,0"),
  "Problem 7: furniture factory (worksheet)" = list(
    names = "A, B, C, D, E", unit = 0.5,
    trips = "0,60,25,0,0\n0,0,40,45,0\n0,25,0,40,20\n0,0,20,0,65\n0,0,0,0,0",
    distances = "0,10,30,50,60\n10,0,15,40,45\n30,15,0,20,35\n50,40,20,0,10\n60,45,35,10,0")
)

ft_tables <- list(
  list(label = "trips", pattern = "trip|flow|move|sefer|akis|tasima"),
  list(label = "distances", pattern = "dist|mesafe|uzaklik"))

# A square matrix as a table with names, for the example files
fl_matrix_example <- function(names, text) {
  nm <- fl_typed_split(names)
  m <- fl_matrix(fl_split_text(text), "Example")$values
  out <- data.frame(nm, m)
  names(out) <- c("From / To", nm)
  out
}

# Put both matrices in the same department order and check them.
ft_prepare <- function(raw_trips, raw_distances, typed_names = NULL) {
  tr <- fl_matrix(raw_trips, "Trips")
  ds <- fl_matrix(raw_distances, "Distances")
  notes <- c(tr$notes, ds$notes)
  n <- nrow(tr$values)
  if (nrow(ds$values) != n) {
    fl_stop("The trips matrix has ", n, " departments, but the distance matrix has ", nrow(ds$values), ".")
  }
  names <- tr$rows
  if (!is.null(tr$rows) && !is.null(ds$rows)) {
    k <- fl_match(tr$rows, ds$rows)
    if (anyNA(k)) fl_stop("These departments are in the trips matrix but not in the distance matrix: ",
                          fl_list(tr$rows[is.na(k)]), ".")
    if (any(k != seq_len(n))) notes <- c(notes, "The distances were put in the same department order as the trips.")
    ds$values <- ds$values[k, k]
  } else if (is.null(tr$rows)) {
    names <- ds$rows
  }
  if (is.null(names)) {
    names <- if (is.null(typed_names)) paste("Dept", seq_len(n)) else fl_typed_names(typed_names, n, "Department names")
  }
  if (n < 2L) fl_stop("Enter at least two departments.")
  trips <- tr$values
  trips[is.na(trips)] <- 0
  distances <- ds$values
  gap <- which(is.na(distances) & trips > 0, arr.ind = TRUE)
  if (nrow(gap)) fl_stop("The distance from ", names[gap[1L, 1L]], " to ", names[gap[1L, 2L]],
                         " is missing, but there are trips between them.")
  distances[is.na(distances) & row(distances) == col(distances)] <- 0
  list(names = names, trips = trips, distances = distances, notes = notes)
}

# Cost matrix, ranking of the pairs (both directions together) and backward moves.
ft_solve <- function(d, unit) {
  dist <- ifelse(is.na(d$distances), 0, d$distances)
  costs <- d$trips * dist * unit
  p <- which(upper.tri(costs), arr.ind = TRUE)
  p <- p[order(p[, 1L], p[, 2L]), , drop = FALSE]
  q <- p[, 2:1, drop = FALSE]
  far <- function(a, b) ifelse(a == b, fl_fmt(a), paste(fl_fmt(a), "/", fl_fmt(b)))
  pairs <- data.frame(Pair = paste(d$names[p[, 1L]], "-", d$names[p[, 2L]]),
    Trips = d$trips[p] + d$trips[q],
    Distance = ifelse(d$trips[q] == 0, fl_fmt(dist[p]), ifelse(d$trips[p] == 0, fl_fmt(dist[q]), far(dist[p], dist[q]))),
    Cost = costs[p] + costs[q], stringsAsFactors = FALSE)
  pairs <- pairs[pairs$Trips > 0, , drop = FALSE]
  pairs <- pairs[order(-pairs$Cost, seq_len(nrow(pairs))), , drop = FALSE]
  back <- which(lower.tri(costs) & d$trips > 0, arr.ind = TRUE)
  back <- back[order(back[, 1L], back[, 2L]), , drop = FALSE]
  list(names = d$names, trips = d$trips, distances = d$distances, unit = unit, costs = costs,
       total = sum(costs), pairs = pairs, back = back)
}

# The k largest positive cells (ties at the limit are included)
ft_largest <- function(costs, k) {
  positive <- sort(costs[costs > 0], decreasing = TRUE)
  if (!length(positive) || k < 1) return(which(costs < 0, arr.ind = TRUE))
  which(costs >= positive[min(k, length(positive))] * (1 - 1e-9) & costs > 0, arr.ind = TRUE)
}

from_to_chart_ui <- function(id) {
  ns <- shiny::NS(id)
  ex <- ft_examples[[1L]]
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      shiny::h3("From-to Chart"),
      fl_data_ui(ns, names(ft_examples), tables = ft_tables, templates = c(trips = 1, distances = 2),
        help = paste("Each table is a square matrix: rows = from, columns = to, with the department names in the",
                     "first row and the first column. An empty cell or - means no trips."),
        typed = shiny::tagList(
          shiny::textInput(ns("departments"), "Department names", ex$names),
          shiny::textAreaInput(ns("trips"), "Trips matrix (rows: from, columns: to)", ex$trips, rows = 7),
          shiny::textAreaInput(ns("distances"), "Distance matrix (same department order)", ex$distances, rows = 7))),
      shiny::hr(),
      shiny::numericInput(ns("unit_cost"), "Cost per unit distance per trip", ex$unit, min = 0, step = 0.01),
      shiny::numericInput(ns("top"), "Number of largest cells to highlight", 3, min = 1, step = 1)
    ),
    shiny::mainPanel(
      shiny::h3(shiny::textOutput(ns("total_cost"))),
      shiny::uiOutput(ns("notes")),
      shiny::h4("Cost matrix"),
      shiny::p("Cell cost = trips x distance x cost per unit distance. The largest cells are highlighted (ties are included)."),
      shiny::uiOutput(ns("cost_table")),
      shiny::textOutput(ns("advice")),
      shiny::plotOutput(ns("heat"), height = "420px"),
      shiny::h4("Which departments should be closer?"),
      shiny::p("The two directions of each pair are added together and the pairs are ranked by cost."),
      shiny::plotOutput(ns("pair_plot"), height = "380px"),
      shiny::tableOutput(ns("pairs")),
      shiny::h4("Cost by department"),
      shiny::plotOutput(ns("dept_plot"), height = "360px"),
      shiny::h4("Trips and distances"),
      shiny::p("The best layout has the pairs with many trips on the left side (short distances)."),
      shiny::plotOutput(ns("scatter"), height = "380px"),
      shiny::textOutput(ns("backward")),
      shiny::h4("Data used: trips"),
      shiny::uiOutput(ns("trip_table")),
      shiny::h4("Data used: distances"),
      shiny::uiOutput(ns("distance_table"))
    )
  )
}

ft_plot_departments <- function(r) {
  old <- graphics::par(mar = c(4.2, 6, 3, 10)); on.exit(graphics::par(old))
  m <- rbind(rowSums(r$costs), colSums(r$costs))
  lab <- fl_short(r$names, max(6L, floor(90 / length(r$names))))
  b <- graphics::barplot(m, beside = TRUE, names.arg = lab, col = fl_col[c("blue", "orange")], border = NA,
    yaxt = "n", ylim = c(0, max(m, 1) * 1.12), main = "Handling cost out of and into each department", xlab = "Department",
    cex.names = if (length(lab) > 8L) 0.75 else 0.95)
  fl_axis(2)
  graphics::mtext("Cost", 2, line = 4.5)
  if (length(lab) <= 10L) graphics::text(b, m, fl_fmt(m, 0), pos = 3, cex = 0.8, xpd = NA)
  fl_side_legend(c("From (row total)", "To (column total)"), fill = fl_col[c("blue", "orange")], border = NA, cex = 0.95)
}

ft_plot_scatter <- function(r, top) {
  k <- which(r$trips > 0, arr.ind = TRUE)
  x <- r$distances[k]; y <- r$trips[k]; z <- r$costs[k]
  big <- ft_largest(r$costs, top)
  is_big <- paste(k[, 1L], k[, 2L]) %in% paste(big[, 1L], big[, 2L])
  old <- graphics::par(mar = c(4.2, 5, 3, 14)); on.exit(graphics::par(old))
  graphics::plot(x, y, xlim = c(0, max(x, 1) * 1.1), ylim = c(0, max(y) * 1.15), las = 1, pch = 19,
    cex = 0.7 + 2 * sqrt(z / max(z, 1e-12)), col = ifelse(is_big, fl_col[["orange"]], fl_col[["light"]]),
    xlab = "Distance", ylab = "Trips", main = "Trips and distance of every move", panel.first = graphics::grid(col = fl_col[["grid"]], lty = 1))
  name <- paste(fl_short(r$names[k[, 1L]], 12L), "to", fl_short(r$names[k[, 2L]], 12L))
  if (any(is_big)) fl_labels(x[is_big], y[is_big], name[is_big], x, y)
  fl_side_legend(c("Largest cost cells", "Other moves", "Bigger circle = higher cost"), pch = c(19, 19, NA),
                 col = fl_col[c("orange", "light", "dark")], cex = 0.95)
}

from_to_chart_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ex1 <- ft_examples[[1L]]
    upload <- fl_upload_server(input, output, session, ft_tables,
      list(trips = fl_matrix_example(ex1$names, ex1$trips), distances = fl_matrix_example(ex1$names, ex1$distances)))

    shiny::observeEvent(input$example, {
      ex <- ft_examples[[input$example]]
      shiny::updateTextInput(session, "departments", value = ex$names)
      shiny::updateTextAreaInput(session, "trips", value = ex$trips)
      shiny::updateTextAreaInput(session, "distances", value = ex$distances)
      shiny::updateNumericInput(session, "unit_cost", value = ex$unit)
    }, ignoreInit = TRUE)
    # The unit cost of the example does not belong to an uploaded file
    shiny::observeEvent(input$file, {
      ex <- ft_examples[[if (is.null(input$example)) 1L else input$example]]
      if (isTRUE(input$unit_cost == ex$unit)) shiny::updateNumericInput(session, "unit_cost", value = 1)
    })

    data <- shiny::reactive({
      src <- if (is.null(input$src)) "example" else input$src
      if (src == "upload") {
        u <- upload()
        d <- fl_guard(ft_prepare(u$first, u$second))
        d$notes <- c(u$notes, d$notes)
        return(d)
      }
      ex <- if (src == "type") list(names = input$departments, trips = input$trips, distances = input$distances) else
        ft_examples[[if (is.null(input$example)) 1L else input$example]]
      fl_guard(ft_prepare(fl_split_text(ex$trips), fl_split_text(ex$distances), ex$names))
    })

    result <- shiny::reactive({
      u <- input$unit_cost
      shiny::validate(shiny::need(length(u) == 1L && is.finite(u) && u >= 0, "Enter a cost per unit distance of 0 or more."))
      d <- data()
      r <- ft_solve(d, u)
      r$notes <- d$notes
      r
    })
    top <- shiny::reactive({
      k <- input$top
      if (length(k) == 1L && is.finite(k) && k >= 1) floor(k) else 3
    })

    output$total_cost <- shiny::renderText({
      r <- result()
      paste0("Total handling cost: ", fl_fmt(r$total), " (with ", fl_fmt(r$unit, 4), " per unit distance)")
    })
    output$notes <- shiny::renderUI({
      fl_notes(c(result()$notes, if (identical(input$src, "upload")) "Enter the cost per unit distance of your problem in the left panel."))
    })
    output$cost_table <- shiny::renderUI({
      r <- result()
      m <- cbind(r$costs, rowSums(r$costs))
      m <- rbind(m, colSums(m))
      n <- length(r$names)
      cells <- matrix(fl_fmt(m), n + 1L)
      cells[cbind(seq_len(n), seq_len(n))] <- "-"
      style <- matrix("", n + 1L, n + 1L)
      style[ft_largest(r$costs, top())] <- "background-color:#ffe4a3;font-weight:bold;"
      fl_html_table(cells, c(r$names, "Column total"), c(r$names, "Row total"), "From / To", style, bold_last = TRUE)
    })
    output$advice <- shiny::renderText({
      p <- result()$pairs
      if (!nrow(p) || p$Cost[1L] <= 0) return("There is no handling cost.")
      best <- p$Pair[p$Cost >= p$Cost[1L] * (1 - 1e-9)]
      paste0("Most expensive pair (place these departments closer first): ", paste(best, collapse = "; "), ", cost ",
             fl_fmt(p$Cost[1L]), " = ", fl_fmt(100 * p$Cost[1L] / result()$total, 1), "% of the total.")
    })
    output$pairs <- shiny::renderTable({
      p <- result()$pairs
      if (!nrow(p)) return(NULL)
      data.frame(Rank = rank(-round(p$Cost, 8), ties.method = "min"), Pair = p$Pair, Trips = fl_fmt(p$Trips), Distance = p$Distance,
                 Cost = fl_fmt(p$Cost), `Share of total (%)` = fl_fmt(100 * p$Cost / max(sum(p$Cost), 1e-300), 1), check.names = FALSE)
    }, align = "llrrrr")
    output$backward <- shiny::renderText({
      r <- result()
      if (!nrow(r$back)) return("No move goes backwards against the listed department order.")
      paste0("Moves that go backwards against the listed department order (backtracking): ",
             fl_list(paste0(r$names[r$back[, 1L]], " to ", r$names[r$back[, 2L]], " (", fl_fmt(r$trips[r$back]), ")"), 20L), ".")
    })
    output$trip_table <- shiny::renderUI({
      r <- result()
      m <- matrix(fl_fmt(r$trips), nrow(r$trips)); diag(m) <- "-"
      fl_html_table(m, r$names, r$names, "From / To")
    })
    output$distance_table <- shiny::renderUI({
      r <- result()
      m <- matrix(ifelse(is.na(r$distances), "-", fl_fmt(r$distances)), nrow(r$distances)); diag(m) <- "-"
      fl_html_table(m, r$names, r$names, "From / To")
    })
    output$heat <- shiny::renderPlot(execOnResize = TRUE, {
      r <- result()
      m <- r$costs; diag(m) <- NA
      fl_heatmap(m, r$names, r$names, "Handling cost between departments (orange frame = largest cells)",
                 box = ft_largest(r$costs, top()))
    })
    output$pair_plot <- shiny::renderPlot(execOnResize = TRUE, {
      p <- result()$pairs
      shiny::validate(shiny::need(nrow(p) > 0L, "There are no trips."))
      more <- nrow(p) > 20L
      p <- utils::head(p, 20L)
      fl_hbars(p$Cost, p$Pair, paste0("Department pairs ranked by handling cost", if (more) " (20 largest)" else ""),
               "Handling cost (both directions)", col = c(fl_col[["orange"]], rep(fl_col[["blue"]], nrow(p) - 1L)))
    })
    output$dept_plot <- shiny::renderPlot(execOnResize = TRUE, ft_plot_departments(result()))
    output$scatter <- shiny::renderPlot(execOnResize = TRUE, {
      shiny::validate(shiny::need(any(result()$trips > 0), "There are no trips."))
      ft_plot_scatter(result(), top())
    })
  })
}
