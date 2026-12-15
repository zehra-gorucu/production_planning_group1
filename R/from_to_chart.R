# Assignment 4 - Facility Layout: From-to Chart
# Default data: Week_Facility_Layout, Example 10.2 (slides 10-12).

from_to_chart_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      shiny::h3("From-to Chart"),
      shiny::helpText("Default data: Example 10.2 from the Facility Layout lecture (trips per day, distances in feet, cost in dollars per foot). Edit the inputs to evaluate your own layout."),
      shiny::textInput(ns("departments"), "Department names (comma separated)",
                       value = "Saws, Milling, Punch press, Drills, Lathes, Sanders"),
      shiny::textAreaInput(ns("trips"), "Trips matrix (rows: from; columns: to)",
                          value = "0,43,26,14,40,0\n0,0,75,60,0,23\n0,0,0,0,45,16\n0,22,0,0,28,0\n0,45,0,30,0,60\n0,12,0,0,0,0", rows = 7),
      shiny::textAreaInput(ns("distances"), "Distance matrix (same department order)",
                          value = "0,18,40,30,65,24\n18,0,38,75,16,30\n40,38,0,22,38,12\n30,75,22,0,50,46\n65,16,38,50,0,60\n24,30,12,46,60,0", rows = 7),
      shiny::numericInput(ns("unit_cost"), "Cost per unit distance per trip",
                          value = 0.2, min = 0, step = 0.01),
      shiny::helpText("Enter one matrix row per line, with values separated by commas. Use a dot for decimals. Both matrices must match the number and order of departments.")
    ),
    shiny::mainPanel(
      shiny::h3("Cost matrix"),
      shiny::p("Cell cost = trips x distance x cost per unit distance."),
      shiny::uiOutput(ns("cost_table")),
      shiny::textOutput(ns("total_cost")),
      shiny::helpText("The three largest positive cell costs are highlighted, including ties at the cutoff. Totals are not included in the highlighting.")
    )
  )
}

from_to_chart_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    parse_matrix <- function(text, n, label) {
      m <- tryCatch(
        as.matrix(utils::read.table(text = text, sep = ",", header = FALSE,
                                    colClasses = "numeric", strip.white = TRUE,
                                    comment.char = "", fill = FALSE)),
        error = function(e) NULL
      )
      shiny::validate(
        shiny::need(!is.null(m), paste(label, "must contain numeric values in comma-separated rows."))
      )
      shiny::validate(
        shiny::need(identical(dim(m), c(n, n)), paste0(label, " must be ", n, " by ", n, ".")),
        shiny::need(all(is.finite(m)) && all(m >= 0), paste(label, "must contain finite, nonnegative values.")),
        shiny::need(all(diag(m) == 0), paste(label, "must have zeros on the diagonal."))
      )
      m
    }

    result <- shiny::reactive({
      departments <- trimws(strsplit(input$departments, ",", fixed = TRUE)[[1]])
      shiny::validate(
        shiny::need(length(departments) >= 2 && all(nzchar(departments)) &&
                      !anyDuplicated(departments), "Enter at least two unique, nonempty department names."),
        shiny::need(length(input$unit_cost) == 1 && is.finite(input$unit_cost) &&
                      input$unit_cost >= 0, "Enter a finite, nonnegative unit cost.")
      )
      n <- length(departments)
      trips <- parse_matrix(input$trips, n, "Trips matrix")
      distances <- parse_matrix(input$distances, n, "Distance matrix")
      costs <- trips * distances * input$unit_cost
      shiny::validate(shiny::need(all(is.finite(costs)) && is.finite(sum(costs)), "Calculated costs are too large."))
      dimnames(costs) <- list(departments, departments)
      list(costs = costs, departments = departments, total = sum(costs))
    })

    output$cost_table <- shiny::renderUI({
      r <- result()
      costs <- r$costs
      n <- nrow(costs)
      positive <- sort(as.vector(costs[costs > 0]), decreasing = TRUE)
      cutoff <- if (length(positive)) positive[min(3L, length(positive))] else Inf
      fmt <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")
      t <- shiny::tags
      header <- do.call(t$tr, c(list(t$th("From / To")),
                               lapply(r$departments, t$th), list(t$th("Row total"))))
      body <- lapply(seq_len(n), function(i) {
        cells <- lapply(seq_len(n), function(j) {
          if (costs[i, j] >= cutoff) {
            t$td(style = "background-color: #ffe4a3; font-weight: bold;", fmt(costs[i, j]))
          } else {
            t$td(fmt(costs[i, j]))
          }
        })
        do.call(t$tr, c(list(t$th(r$departments[i])), cells,
                       list(t$td(t$strong(fmt(sum(costs[i, ])))))))
      })
      footer <- do.call(t$tr, c(list(t$th("Column total")),
                                 lapply(unname(colSums(costs)), function(x) t$td(t$strong(fmt(x)))),
                                 list(t$td(t$strong(fmt(r$total))))))
      t$div(style = "overflow-x: auto;",
            t$table(class = "table table-bordered table-condensed",
                    t$thead(header), do.call(t$tbody, c(body, list(footer)))))
    })

    output$total_cost <- shiny::renderText({
      paste("Total handling cost:", formatC(result()$total, format = "f", digits = 2, big.mark = ","))
    })
  })
}
