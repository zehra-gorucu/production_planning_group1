# Assignment 4 - Facility Layout: Pairwise exchange (CRAFT idea).
# Default data: Facility Layout lecture, Example 10.4, slide 43.
# Simplified CRAFT: all pairwise centroid swaps; department shapes are not recomputed.

pairwise_exchange_cost <- function(coords, flow) {
  dx <- abs(outer(coords[, 1], coords[, 1], "-"))
  dy <- abs(outer(coords[, 2], coords[, 2], "-"))
  sum(flow * (dx + dy))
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
    # Avoid accepting numerical roundoff as an improvement.
    tol <- 32 * .Machine$double.eps * max(abs(current_cost), .Machine$double.xmin)
    best <- which.min(predicted)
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

pairwise_exchange_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      shiny::h3("Pairwise Exchange (CRAFT Idea)"),
      shiny::helpText("Default data: Example 10.4, Facility Layout lecture. The simplified assignment model evaluates every pair by swapping centroids without changing department shapes."),
      shiny::textInput(ns("departments"), "Department names (comma separated)", "A, B, C, D"),
      shiny::textAreaInput(ns("coordinates"), "Centroids (x, y; one department per row)",
                           "30,35\n80,35\n20,10\n70,10", rows = 5),
      shiny::textAreaInput(ns("flow"), "Flow matrix (rows: from; columns: to)",
                           "0,2,7,4\n3,0,5,5\n6,7,0,3\n8,2,3,0", rows = 5),
      shiny::helpText("Use comma-separated values and a dot for decimals. Follow the same department order for all inputs. All flows must be nonnegative; diagonal entries must be zero. Enter 2 to 30 departments.")
    ),
    shiny::mainPanel(
      shiny::h3("Pairwise exchange results"),
      shiny::textOutput(ns("summary")),
      shiny::helpText("Cost = sum of directed flow times rectilinear distance. A negative change means a saving. Ties are resolved by the first pair in input order. The final layout is a pairwise local optimum, not necessarily a global optimum. With the default data, iteration 1 matches the textbook; later iterations differ because the textbook recomputes the centroids after each exchange (final cost 2,530)."),
      shiny::h4("Accepted exchanges"), shiny::tableOutput(ns("steps")),
      shiny::h4("Final centroid coordinates"), shiny::tableOutput(ns("coordinates_out")),
      shiny::plotOutput(ns("layout_plot"), height = "320px"),
      shiny::h4("All candidate exchanges by iteration"),
      shiny::div(style = "overflow-x:auto;", shiny::tableOutput(ns("candidates"))),
      shiny::helpText("The last iteration lists all candidate exchanges even when none improves the cost.")
    )
  )
}

pairwise_exchange_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    parse_matrix <- function(value, nr, nc, label) {
      m <- tryCatch(as.matrix(utils::read.table(text = value, sep = ",", header = FALSE,
        colClasses = "numeric", strip.white = TRUE, comment.char = "", fill = FALSE)),
        error = function(e) NULL)
      shiny::validate(shiny::need(!is.null(m), paste(label, "must contain numeric comma-separated rows.")))
      shiny::validate(shiny::need(all(dim(m) == c(nr, nc)), paste(label, "must have", nr, "rows and", nc, "columns.")),
                      shiny::need(all(is.finite(m)), paste(label, "must contain finite values.")))
      m
    }
    result <- shiny::reactive({
      departments <- trimws(strsplit(input$departments, ",", fixed = TRUE)[[1]])
      n <- length(departments)
      shiny::validate(shiny::need(n >= 2L && n <= 30L && all(nzchar(departments)) && !anyDuplicated(departments),
                                  "Enter 2 to 30 unique, nonempty department names."))
      xy <- parse_matrix(input$coordinates, n, 2L, "Centroid matrix")
      flow <- parse_matrix(input$flow, n, n, "Flow matrix")
      shiny::validate(shiny::need(all(flow >= 0) && all(diag(flow) == 0), "Flows must be nonnegative with zero diagonal."))
      max_dist <- diff(range(xy[, 1])) + diff(range(xy[, 2]))
      shiny::validate(shiny::need(is.finite(max_dist) && is.finite(sum(flow)) && is.finite(sum(flow) * max_dist),
                                  "Input values are too large to compute costs."))
      r <- pairwise_exchange_solve(xy, flow, departments)
      r$initial <- xy
      r$departments <- departments
      r
    })
    output$summary <- shiny::renderText({
      r <- result()
      fmt <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")
      paste0("Initial cost: ", fmt(r$initial_cost), " | Final cost: ", fmt(r$final_cost),
             " | Total saving: ", fmt(r$initial_cost - r$final_cost),
             " | Accepted exchanges: ", nrow(r$steps) - 1L)
    })
    output$steps <- shiny::renderTable(result()$steps, digits = 2)
    output$candidates <- shiny::renderTable(result()$candidates, digits = 2)
    output$coordinates_out <- shiny::renderTable({
      r <- result()
      data.frame(Department = r$departments, `Initial x` = r$initial[,1], `Initial y` = r$initial[,2],
                 `Final x` = r$final[,1], `Final y` = r$final[,2], check.names = FALSE)
    }, digits = 2)
    output$layout_plot <- shiny::renderPlot({
      r <- result()
      old <- graphics::par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
      on.exit(graphics::par(old))
      for (k in 1:2) {
        z <- if (k == 1) r$initial else r$final
        graphics::plot(z[,1], z[,2], xlab = "x", ylab = "y", asp = 1, pch = 19,
                       xlim = range(r$initial[,1]), ylim = range(r$initial[,2]),
                       main = if (k == 1) "Initial centroids" else "Final centroids")
        graphics::text(z[,1], z[,2], labels = r$departments, pos = 3, xpd = NA)
      }
    })
  })
}
