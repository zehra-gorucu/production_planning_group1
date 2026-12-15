# Assignment 4 - Facility Layout: Hungarian assignment method
# Example 10.3, Melder Inc. A shortest augmenting path implementation
# of the Hungarian algorithm, using row and column potentials.

hungarian_minimize <- function(cost) {
  n <- nrow(cost)
  stopifnot(n >= 1L, ncol(cost) == n)
  # Column index 1 is a sentinel; actual columns use indices 2:(n+1).
  u <- numeric(n)
  v <- numeric(n + 1L)
  p <- integer(n + 1L)
  way <- integer(n + 1L)
  for (i in seq_len(n)) {
    p[1L] <- i
    j0 <- 1L
    minv <- rep(Inf, n + 1L)
    used <- rep(FALSE, n + 1L)
    repeat {
      used[j0] <- TRUE
      i0 <- p[j0]
      delta <- Inf
      j1 <- 0L
      for (j in seq_len(n) + 1L) {
        if (!used[j]) {
          cur <- cost[i0, j - 1L] - u[i0] - v[j]
          if (cur < minv[j]) {
            minv[j] <- cur
            way[j] <- j0
          }
          if (minv[j] < delta) {
            delta <- minv[j]
            j1 <- j
          }
        }
      }
      if (!is.finite(delta)) return(NULL)
      for (j in seq_len(n + 1L)) {
        if (used[j]) {
          u[p[j]] <- u[p[j]] + delta
          v[j] <- v[j] - delta
        } else {
          minv[j] <- minv[j] - delta
        }
      }
      j0 <- j1
      if (p[j0] == 0L) break
    }
    repeat {
      j1 <- way[j0]
      p[j0] <- p[j1]
      j0 <- j1
      if (j0 == 1L) break
    }
  }
  assignment <- integer(n)
  assignment[p[-1L]] <- seq_len(n)
  assignment
}

hungarian_method_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      shiny::h3("Assignment Model (Hungarian Method)"),
      shiny::helpText("Default data: Melder, Inc. (Facility Layout lecture, Example 10.3). Costs are dollars per hour."),
      shiny::textInput(ns("machines"), "Machine names (comma separated)",
                       "Punch press, Grinder, Lathe, Welder"),
      shiny::textInput(ns("locations"), "Location names (comma separated)", "A, B, C, D"),
      shiny::textAreaInput(ns("costs"), "Cost matrix (rows: machines; columns: locations)",
                          "94,13,62,71\n62,19,84,96\n75,88,18,80\n11,M,81,21", rows = 7),
      shiny::helpText("Enter one row per line, with comma-separated costs. Use a dot for decimals and M for a forbidden assignment. Extra locations are assigned to zero-cost dummy machines.")
    ),
    shiny::mainPanel(
      shiny::h3("Optimal assignment"),
      shiny::textOutput(ns("summary")),
      shiny::tableOutput(ns("assignment")),
      shiny::h4("Cost matrix and selected assignments"),
      shiny::uiOutput(ns("matrix")),
      shiny::helpText("Green cells are selected assignments. M denotes a forbidden assignment. Dummy machines represent unused locations. Total cost uses the original costs.")
    )
  )
}

hungarian_method_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    result <- shiny::reactive({
      machines <- trimws(strsplit(input$machines, ",", fixed = TRUE)[[1]])
      locations <- trimws(strsplit(input$locations, ",", fixed = TRUE)[[1]])
      m <- length(machines)
      n <- length(locations)
      shiny::validate(
        shiny::need(m >= 1L && all(nzchar(machines)) && !anyDuplicated(machines), "Enter unique, nonempty machine names."),
        shiny::need(n >= m && all(nzchar(locations)) && !anyDuplicated(locations), "Enter unique location names, with at least as many locations as machines."),
        shiny::need(n <= 100L, "Use at most 100 locations.")
      )
      raw <- tryCatch(as.matrix(utils::read.table(text = input$costs, sep = ",", header = FALSE,
                       colClasses = "character", strip.white = TRUE, comment.char = "", quote = "", fill = FALSE)),
                       error = function(e) NULL)
      shiny::validate(shiny::need(!is.null(raw) && all(dim(raw) == c(m,n)),
                                 paste0("Enter a ",m," by ",n," cost matrix.")))
      forbidden <- matrix(toupper(trimws(raw)) == "M", m, n)
      cost <- matrix(suppressWarnings(as.numeric(raw)), m, n)
      allowed <- cost[!forbidden]
      shiny::validate(shiny::need(length(allowed) > 0L && all(is.finite(allowed)) && all(allowed >= 0),
                                 "Use finite, nonnegative costs or M."))
      cost[forbidden] <- Inf
      if (n > m) {
        cost <- rbind(cost, matrix(0, n-m, n))
        machines <- c(machines, paste0("Dummy ", seq_len(n-m)))
      }
      # Scale finite entries for numerical stability; Inf remains forbidden.
      scale <- max(1, cost[is.finite(cost)])
      a <- hungarian_minimize(cost / scale)
      shiny::validate(shiny::need(!is.null(a), "No feasible assignment: some machines cannot be assigned to distinct allowed locations."))
      selected <- cost[cbind(seq_len(n), a)]
      shiny::validate(shiny::need(all(is.finite(selected)) && is.finite(sum(selected)), "No finite feasible total cost."))
      list(cost = cost, machines = machines, locations = locations, m = m, n = n,
           assignment = a, selected = selected, total = sum(selected))
    })
    output$summary <- shiny::renderText({
      r <- result()
      paste0("Minimum total cost: ", formatC(r$total, format="f", digits=2, big.mark=","),
             " | Unused locations: ", r$n-r$m)
    })
    output$assignment <- shiny::renderTable({
      r <- result()
      data.frame(Machine=r$machines, Location=r$locations[r$assignment], Cost=r$selected,
                 Status=ifelse(seq_len(r$n)<=r$m, "Assigned", "Unused location"))
    }, digits=2)
    output$matrix <- shiny::renderUI({
      r <- result()
      t <- shiny::tags
      header <- do.call(t$tr,c(list(t$th("Machine / Location")), lapply(r$locations,t$th)))
      body <- lapply(seq_len(r$n), function(i) {
        cells <- lapply(seq_len(r$n),function(j) {
          x <- r$cost[i,j]
          if (!is.finite(x)) return(t$td(style="color:#a94442;background:#f8e6e6;", "M"))
          label <- formatC(x, format="f",digits=2,big.mark=",")
          if (r$assignment[i]==j) t$td(style="background:#d9ead3;font-weight:bold;",label) else t$td(label)
        })
        do.call(t$tr,c(list(t$th(r$machines[i])),cells))
      })
      t$div(style="overflow-x:auto;", t$table(class="table table-bordered table-condensed", t$thead(header),do.call(t$tbody,body)))
    })
  })
}
