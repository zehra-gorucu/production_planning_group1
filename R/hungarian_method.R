# Assignment 4 - Facility Layout: Assignment model (Hungarian method)
# The steps are the ones of the lecture (slides 30-37): row reduction, column reduction,
# assign zeros, cover the zeros with lines, smallest uncovered number, repeat.
# In the code, Inf stands for M (assignment not allowed).

hm_examples <- list(
  "Example 10.3: Melder, Inc. (lecture)" = list(
    machines = "Punch press, Grinder, Lathe, Welder", locations = "A, B, C, D",
    costs = "94,13,62,71\n62,19,84,96\n75,88,18,80\n11,M,81,21"),
  "Problem 9: sheet-metal manufacturer (worksheet)" = list(
    machines = "Laser cutter, Press brake, Welding robot, Powder-coating booth", locations = "A, B, C, D",
    costs = "97,10,M,36\n16,70,58,60\n63,19,82,90\n35,96,44,53")
)

hm_tables <- list(list(label = "costs", pattern = "cost|assign|maliyet|atama"))

hm_example_table <- function(ex) {
  cells <- fl_split_text(ex$costs)
  out <- data.frame(fl_typed_split(ex$machines), cells)
  names(out) <- c("Machine / Location", fl_typed_split(ex$locations))
  out
}

# Largest set of zeros with at most one in each row and column.
# col_of[i] = column of the zero assigned to row i (0 = none).
hm_match <- function(zero, col_of) {
  n <- nrow(zero)
  row_of <- integer(n)
  row_of[col_of[col_of > 0L]] <- which(col_of > 0L)
  for (start in which(col_of == 0L)) {
    # Look for a free zero; if a column is taken, try to move its row to another zero
    from <- integer(n); seen <- rep(FALSE, n); queue <- start; end <- 0L
    while (length(queue) && end == 0L) {
      i <- queue[1L]; queue <- queue[-1L]
      for (j in which(zero[i, ] & !seen)) {
        seen[j] <- TRUE; from[j] <- i
        if (row_of[j] == 0L) { end <- j; break }
        queue <- c(queue, row_of[j])
      }
    }
    while (end > 0L) {
      i <- from[end]; before <- col_of[i]
      col_of[i] <- end; row_of[end] <- i
      end <- before
    }
  }
  col_of
}

# Fewest lines that cover all zeros (their number = number of assigned zeros).
hm_lines <- function(zero, col_of) {
  n <- nrow(zero); k <- sum(col_of > 0L)
  # First as by hand: always cover the row or column with the most zeros left
  rows <- cols <- rep(FALSE, n)
  row0 <- rowSums(zero); col0 <- colSums(zero)
  repeat {
    left <- zero; left[rows, ] <- FALSE; left[, cols] <- FALSE
    if (!any(left)) break
    r <- rowSums(left) + row0 / 1000; c <- colSums(left) + col0 / 1000
    r[rowSums(left) == 0] <- 0; c[colSums(left) == 0] <- 0
    if (max(r) >= max(c)) rows[which.max(r)] <- TRUE else cols[which.max(c)] <- TRUE
  }
  if (sum(rows) + sum(cols) == k) return(list(rows = rows, cols = cols))
  # Otherwise start from the rows without an assigned zero and follow the zeros
  row_of <- integer(n); row_of[col_of[col_of > 0L]] <- which(col_of > 0L)
  rows <- col_of > 0L; cols <- rep(FALSE, n); queue <- which(col_of == 0L)
  while (length(queue)) {
    i <- queue[1L]; queue <- queue[-1L]
    for (j in which(zero[i, ] & !cols)) {
      cols[j] <- TRUE
      if (row_of[j] > 0L && rows[row_of[j]]) { rows[row_of[j]] <- FALSE; queue <- c(queue, row_of[j]) }
    }
  }
  list(rows = rows, cols = cols)
}

# Solve a square cost matrix. Result: assignment (column of each row) and the steps,
# or a message if no assignment is possible.
hungarian_minimize <- function(cost, max_steps = 25L) {
  n <- nrow(cost)
  stopifnot(n >= 1L, ncol(cost) == n)
  scale <- max(1, cost[is.finite(cost)])
  clean <- function(m) { m[is.finite(m) & abs(m) < 1e-10 * scale] <- 0; m }
  steps <- list()
  add <- function(...) if (length(steps) < max_steps) steps[[length(steps) + 1L]] <<- list(...)
  fail <- function(rows, cols) list(assignment = NULL, steps = steps, blocked_rows = rows, blocked_cols = cols)

  low <- apply(cost, 1L, min)
  if (any(is.infinite(low))) return(fail(which(is.infinite(low))[1L], integer(0)))
  m <- clean(cost - low)
  add(type = "rows", matrix = m, low = low)
  low <- apply(m, 2L, min)
  if (any(is.infinite(low))) return(list(assignment = NULL, steps = steps, blocked_rows = integer(0),
                                         blocked_cols = which(is.infinite(low))[1L]))
  m <- clean(sweep(m, 2L, low))
  add(type = "columns", matrix = m, low = low)
  col_of <- integer(n)
  rounds <- 0L
  repeat {
    zero <- m == 0
    col_of <- hm_match(zero, col_of)
    if (all(col_of > 0L)) break
    line <- hm_lines(zero, col_of)
    small <- min(m[!line$rows, !line$cols])
    add(type = "lines", matrix = m, col_of = col_of, rows = line$rows, cols = line$cols, small = small)
    if (is.infinite(small)) return(fail(which(!line$rows), which(line$cols)))
    m[!line$rows, !line$cols] <- m[!line$rows, !line$cols] - small
    m[line$rows, line$cols] <- m[line$rows, line$cols] + small
    m <- clean(m)
    rounds <- rounds + 1L
  }
  list(assignment = col_of, steps = steps, final = m, rounds = rounds)
}

# Greedy rule of the lecture: always take the cheapest remaining cell.
hm_greedy <- function(cost) {
  left <- cost
  out <- data.frame(row = integer(0), col = integer(0), cost = numeric(0))
  while (nrow(out) < nrow(cost)) {
    if (!any(is.finite(left))) return(list(steps = out, complete = FALSE, total = NA_real_))
    best <- which(left == min(left), arr.ind = TRUE)
    best <- best[order(best[, 1L], best[, 2L]), , drop = FALSE][1L, ]
    out[nrow(out) + 1L, ] <- list(best[[1L]], best[[2L]], cost[best[[1L]], best[[2L]]])
    left[best[[1L]], ] <- Inf; left[, best[[2L]]] <- Inf
  }
  list(steps = out, complete = TRUE, total = sum(out$cost))
}

hm_prepare <- function(raw, typed_machines = NULL, typed_locations = NULL) {
  x <- fl_matrix(raw, "Costs", square = FALSE, allow_m = TRUE)
  m <- nrow(x$values); n <- ncol(x$values)
  machines <- if (!is.null(x$rows)) x$rows else if (is.null(typed_machines)) paste("Machine", seq_len(m)) else
    fl_typed_names(typed_machines, m, "Machine names")
  locations <- if (!is.null(x$cols)) x$cols else if (is.null(typed_locations)) paste("Location", seq_len(n)) else
    fl_typed_names(typed_locations, n, "Location names")
  gap <- which(is.na(x$values), arr.ind = TRUE)
  if (nrow(gap)) fl_stop("The cost of ", machines[gap[1L, 1L]], " in location ", locations[gap[1L, 2L]],
                         " is empty. Write a number, or M if this assignment is not allowed.")
  if (m > n) fl_stop("There are more machines (", m, ") than locations (", n, "), so not every machine can get a place. ",
                     "The rows must be the machines and the columns must be the locations.")
  if (n > 60L) fl_stop("Please use at most 60 locations.")
  list(cost = x$values, machines = machines, locations = locations, notes = x$notes)
}

hm_solve <- function(d) {
  m <- nrow(d$cost); n <- ncol(d$cost)
  full <- rbind(d$cost, matrix(0, n - m, n))
  names <- c(d$machines, if (n > m) paste("Dummy", seq_len(n - m)))
  h <- hungarian_minimize(full)
  if (is.null(h$assignment)) {
    if (!length(h$blocked_rows)) fl_stop("No assignment is possible: no machine is allowed in location ",
                                         d$locations[h$blocked_cols], " (all cells are M).")
    if (!length(h$blocked_cols)) fl_stop("No assignment is possible: ", names[h$blocked_rows],
                                         " is not allowed in any location (all cells are M).")
    fl_stop("No assignment is possible: the machines ", fl_list(names[h$blocked_rows], 20L),
            " can only go to ", fl_list(d$locations[h$blocked_cols], 20L), ", and this is not enough for all of them.")
  }
  a <- h$assignment
  # Another best assignment exists if a machine can change its zero and all rows still get one
  zero <- h$final == 0
  other <- FALSE
  for (i in seq_len(m)) {
    z <- zero; z[i, a[i]] <- FALSE
    b <- a; b[i] <- 0L
    if (all(hm_match(z, b) > 0L)) { other <- TRUE; break }
  }
  selected <- full[cbind(seq_len(n), a)]
  list(cost = full, names = names, machines = d$machines, locations = d$locations, m = m, n = n, assignment = a,
       selected = selected, total = sum(selected), other = other, steps = h$steps, final = h$final,
       rounds = h$rounds, greedy = hm_greedy(d$cost), notes = d$notes)
}

hungarian_method_ui <- function(id) {
  ns <- shiny::NS(id)
  ex <- hm_examples[[1L]]
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      shiny::h3("Assignment Model (Hungarian Method)"),
      fl_data_ui(ns, names(hm_examples), tables = hm_tables, templates = c(costs = 1),
        help = "One row per machine and one column per location, with the names in the first column and the first row. Write M for an assignment that is not allowed.",
        typed = shiny::tagList(
          shiny::textInput(ns("machines"), "Machine names", ex$machines),
          shiny::textInput(ns("locations"), "Location names", ex$locations),
          shiny::textAreaInput(ns("costs"), "Cost matrix (rows: machines, columns: locations)", ex$costs, rows = 7),
          shiny::helpText("Write M for an assignment that is not allowed."))),
      shiny::helpText("If there are more locations than machines, dummy machines with zero cost are added.",
                      "A location that gets a dummy machine stays empty.")
    ),
    shiny::mainPanel(
      shiny::h3(shiny::textOutput(ns("summary"))),
      shiny::uiOutput(ns("notes")),
      shiny::h4("Optimal assignment"),
      shiny::tableOutput(ns("assignment")),
      shiny::h4("Cost matrix and selected assignments"),
      shiny::uiOutput(ns("matrix")),
      shiny::helpText("Green = selected. M = not allowed. The total cost is read from the original costs."),
      shiny::plotOutput(ns("heat"), height = "380px"),
      shiny::h4("Why not just pick the cheapest cells?"),
      shiny::textOutput(ns("greedy_text")),
      shiny::tableOutput(ns("greedy")),
      shiny::plotOutput(ns("compare"), height = "380px"),
      shiny::h4("Steps of the Hungarian method"),
      shiny::uiOutput(ns("steps"))
    )
  )
}

hm_plot_compare <- function(r) {
  lab <- fl_short(r$machines, max(6L, floor(90 / r$m)))
  real <- seq_len(r$m)
  low <- apply(r$cost[real, , drop = FALSE], 1L, min)
  y <- rbind(low, r$selected[real])
  text <- c("Cheapest cell of the machine", "Optimal assignment"); col <- fl_col[c("light", "green")]
  if (r$greedy$complete) {
    y <- rbind(y, r$greedy$steps$cost[match(real, r$greedy$steps$row)])
    text <- c(text, "Greedy assignment"); col <- c(col, fl_col[["orange"]])
  }
  old <- graphics::par(mar = c(4.2, 5.5, 3, 15)); on.exit(graphics::par(old))
  b <- graphics::barplot(y, beside = TRUE, names.arg = lab, col = col, border = NA, yaxt = "n", ylim = c(0, max(y, 1) * 1.12),
    main = "Cost of each machine", xlab = "Machine", cex.names = if (r$m > 6L) 0.75 else 0.9)
  fl_axis(2)
  graphics::mtext("Cost", 2, line = 4)
  if (r$m <= 8L) graphics::text(b, y, fl_fmt(y, 1), pos = 3, cex = 0.8, xpd = NA)
  fl_side_legend(text, fill = col, border = NA, cex = 0.95)
}

# One step as text and table: lines are shaded, circled zeros are marked with ( )
hm_step_ui <- function(r, k) {
  s <- r$steps[[k]]
  tags <- shiny::tags
  show <- function(m) matrix(ifelse(is.infinite(m), "M", fl_fmt(m, 4)), nrow(m))
  cells <- show(s$matrix)
  style <- matrix(ifelse(s$matrix == 0, "font-weight:bold;", ""), nrow(cells))
  if (s$type == "rows") {
    title <- "Row reduction"
    text <- paste0("Subtract the smallest number of each row: ", fl_list(paste0(r$names, " ", fl_fmt(s$low, 4)), 20L), ".")
  } else if (s$type == "columns") {
    title <- "Column reduction"
    text <- paste0("Subtract the smallest number of each column: ", fl_list(paste0(r$locations, " ", fl_fmt(s$low, 4)), 20L), ".")
  } else {
    lines <- sum(s$rows) + sum(s$cols)
    title <- "Cover the zeros with lines"
    text <- paste0("Only ", sum(s$col_of > 0L), " zeros can be assigned, but ", r$n, " are needed. ", lines,
      " lines cover all zeros: ",
      paste(c(if (any(s$rows)) paste("rows", fl_list(r$names[s$rows], 20L)), if (any(s$cols)) paste("columns", fl_list(r$locations[s$cols], 20L))),
            collapse = "; "),
      ". Smallest uncovered number: ", fl_fmt(s$small, 4), ". Subtract it from all uncovered numbers and add it where two lines cross.")
    cover <- outer(s$rows, s$cols, "+")
    style[cover == 1] <- paste0(style[cover == 1], "background:#dce6f0;")
    style[cover == 2] <- paste0(style[cover == 2], "background:#9DB4CF;")
    style[cover == 0 & s$matrix == s$small] <- "background:#fbd9c0;font-weight:bold;"
    i <- which(s$col_of > 0L)
    cells[cbind(i, s$col_of[i])] <- paste0("(", cells[cbind(i, s$col_of[i])], ")")
  }
  tags$div(tags$h5(tags$strong(paste0("Step ", k, ": ", title))), tags$p(text),
           fl_html_table(cells, r$names, r$locations, "Machine / Location", style))
}

hungarian_method_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    upload <- fl_upload_server(input, output, session, hm_tables, list(costs = hm_example_table(hm_examples[[1L]])))
    shiny::observeEvent(input$example, {
      ex <- hm_examples[[input$example]]
      shiny::updateTextInput(session, "machines", value = ex$machines)
      shiny::updateTextInput(session, "locations", value = ex$locations)
      shiny::updateTextAreaInput(session, "costs", value = ex$costs)
    }, ignoreInit = TRUE)

    result <- shiny::reactive({
      src <- if (is.null(input$src)) "example" else input$src
      if (src == "upload") {
        u <- upload()
        r <- fl_guard(hm_solve(hm_prepare(u$first)))
        r$notes <- c(u$notes, r$notes)
        return(r)
      }
      ex <- if (src == "type") list(machines = input$machines, locations = input$locations, costs = input$costs) else
        hm_examples[[if (is.null(input$example)) 1L else input$example]]
      fl_guard(hm_solve(hm_prepare(fl_split_text(ex$costs), ex$machines, ex$locations)))
    })

    output$summary <- shiny::renderText(paste("Minimum total cost:", fl_fmt(result()$total)))
    output$notes <- shiny::renderUI({
      r <- result()
      fl_notes(c(r$notes,
        if (r$n > r$m) paste0(r$n - r$m, " dummy machine(s) added. Empty location(s): ",
                              fl_list(r$locations[r$assignment[-seq_len(r$m)]], 20L), "."),
        if (r$other) "There is at least one other assignment with the same total cost."))
    })
    output$assignment <- shiny::renderTable({
      r <- result()
      data.frame(Machine = c(r$names, "Total"), Location = c(r$locations[r$assignment], ""),
                 Cost = fl_fmt(c(r$selected, r$total)),
                 Status = c(ifelse(seq_len(r$n) <= r$m, "Assigned", "Location stays empty"), ""))
    }, align = "llrl")
    output$matrix <- shiny::renderUI({
      r <- result()
      cells <- matrix(ifelse(is.infinite(r$cost), "M", fl_fmt(r$cost)), r$n)
      style <- matrix(ifelse(is.infinite(r$cost), "color:#a94442;background:#f8e6e6;", ""), r$n)
      style[cbind(seq_len(r$n), r$assignment)] <- "background:#d9ead3;font-weight:bold;"
      fl_html_table(cells, r$names, r$locations, "Machine / Location", style)
    })
    output$heat <- shiny::renderPlot(execOnResize = TRUE, {
      r <- result()
      fl_heatmap(r$cost, r$names, r$locations, "Costs (orange frame = optimal assignment)", xlab = "Location", ylab = "",
                 box = cbind(seq_len(r$n), r$assignment))
    })
    output$greedy_text <- shiny::renderText({
      r <- result(); g <- r$greedy
      if (!g$complete) return("Greedy rule: always take the cheapest remaining cell. Here it gets stuck, because the remaining machines are not allowed (M) in the remaining locations.")
      paste0("Greedy rule: always take the cheapest remaining cell. Greedy total: ", fl_fmt(g$total), ". Optimal total: ",
             fl_fmt(r$total), ". The Hungarian method saves ", fl_fmt(g$total - r$total), ".")
    })
    output$greedy <- shiny::renderTable({
      r <- result(); g <- r$greedy$steps
      if (!nrow(g)) return(NULL)
      data.frame(Step = seq_len(nrow(g)), `Smallest remaining cost` = fl_fmt(g$cost),
                 Assignment = paste(r$machines[g$row], "to", r$locations[g$col]), check.names = FALSE)
    }, align = "lrl")
    output$compare <- shiny::renderPlot(execOnResize = TRUE, hm_plot_compare(result()))
    output$steps <- shiny::renderUI({
      r <- result()
      k <- length(r$steps)
      done <- r$rounds + 2L
      cells <- matrix(ifelse(is.infinite(r$final), "M", fl_fmt(r$final, 4)), r$n)
      pick <- cbind(seq_len(r$n), r$assignment)
      cells[pick] <- paste0("(", cells[pick], ")")
      style <- matrix(ifelse(r$final == 0, "font-weight:bold;", ""), r$n)
      style[pick] <- "background:#d9ead3;font-weight:bold;"
      shiny::tagList(
        shiny::helpText("A number in ( ) is an assigned zero. Blue cells are covered by a line, dark blue cells by two lines,",
                        "the orange cell is the smallest uncovered number."),
        lapply(seq_len(k), function(i) hm_step_ui(r, i)),
        if (done > k) shiny::p(paste0("Steps ", k + 1L, " to ", done, " repeat the same rule and are not shown.")),
        shiny::h5(shiny::strong(paste0("Step ", done + 1L, ": Optimal assignment"))),
        shiny::p(paste0("Now ", r$n, " zeros can be assigned (one in every row and column), so the assignment is optimal. ",
          "Cost from the original matrix: ", if (r$m <= 12L) paste0(paste(fl_fmt(r$selected[seq_len(r$m)]), collapse = " + "), " = "),
          fl_fmt(r$total), ".")),
        fl_html_table(cells, r$names, r$locations, "Machine / Location", style))
    })
  })
}
