# =============================================================================
# Disaggregation with the square-root rule   (Aggregate Planning > Disaggregation)
# Nahmias & Olsen Section 3.6; lecture slides 79-81; worksheet problem 19
# The aggregate production X* of a period is split among the product families
# Y_1, ..., Y_J so that the average annual setup cost is as small as possible:
#     minimize  sum_j K_j lambda_j / Y_j
#     s.t.      sum_j Y_j = X*,   a_j <= Y_j <= b_j
# K_j = setup cost of family j, lambda_j = annual demand (usage rate) of family j.
# Without bounds the solution is the square-root rule:
#     Y_j = X* sqrt(K_j lambda_j) / sum_i sqrt(K_i lambda_i)
# With bounds, a family outside its limits is fixed at the limit and the rest of
# X* is split again among the other families with the same rule.
# =============================================================================

ap_family_example <- "Yogurt, 200, 4000\nAyran, 100, 9000\nCheese, 300, 1000"

ap_check_families <- function(out) {
  out$a[is.na(out$a)] <- 0
  out$b[is.na(out$b)] <- Inf
  if (nrow(out) < 2) stop("Enter at least two product families (one per line).")
  if (any(!nzchar(out$Family))) stop("Every family needs a name.")
  if (any(!is.finite(out$K)) || any(!is.finite(out$lambda)) || any(out$K <= 0) || any(out$lambda <= 0)) {
    stop("The setup cost and the annual demand of every family must be positive numbers.")
  }
  if (any(out$a < 0)) stop("Minimum quantities cannot be negative.")
  if (any(out$a > out$b)) stop("A minimum is larger than its maximum.")
  if (anyDuplicated(out$Family)) stop("Family names must be different.")
  out
}

ap_parse_families <- function(text) {
  lines <- trimws(unlist(strsplit(as.character(text %||% ""), "\n")))
  lines <- lines[nzchar(lines)]
  if (length(lines) < 2) stop("Enter at least two product families (one per line).")
  out <- do.call(rbind, lapply(lines, function(l) {
    r <- ap_split_list(l)
    if (length(r) < 3) stop("Each line needs: name, setup cost, annual demand [, minimum, maximum].")
    typed <- nzchar(r[-1])
    num <- fc_to_numeric(r[-1])
    if (length(num) > 4) stop(sprintf("Too many values for %s. With decimal commas write the line as: name; setup cost; annual demand.", r[1]))
    if (any(typed & is.na(num))) stop(sprintf("A value of %s is not a number.", r[1]))
    data.frame(Family = r[1], K = num[1], lambda = num[2], a = num[3], b = num[4])
  }))
  ap_check_families(out)
}

# Uploaded family table -> lines of the text box. Columns are found by name;
# otherwise the order name, setup cost, annual demand, minimum, maximum is used.
ap_families_from_file <- function(df) {
  num <- fc_numeric_columns(df)
  text_cols <- setdiff(names(df), num)
  if (!length(text_cols)) stop("The file needs a column with the family names.")
  name <- ap_pick_column(text_cols, "famil|name|product|item|aile|\u00fcr\u00fcn|urun", default = text_cols[1])
  a <- ap_pick_column(num, "min|lower")
  b <- ap_pick_column(num, "max|upper")
  left <- setdiff(num, c(a, b))
  if (length(left) < 2) stop("The file needs the columns: family name, setup cost and annual demand.")
  K <- ap_pick_column(left, "setup|cost|haz\u0131rl\u0131k|maliyet|^k", default = "")
  lambda <- ap_pick_column(setdiff(left, K), "demand|usage|rate|lambda|talep", default = "")
  if (!nzchar(K)) K <- setdiff(left, lambda)[1]
  if (!nzchar(lambda)) lambda <- setdiff(left, K)[1]
  keep <- !is.na(df[[name]]) & nzchar(trimws(df[[name]])) & !is.na(fc_to_numeric(df[[K]]))
  col <- function(nm) if (nzchar(nm)) fc_to_numeric(df[[nm]])[keep] else rep(NA_real_, sum(keep))
  out <- ap_check_families(data.frame(Family = gsub("[,;\t\n]+", " ", trimws(df[[name]][keep])), K = col(K),
                                      lambda = col(lambda), a = col(a), b = col(b)))
  num_text <- function(x) ifelse(is.finite(x), format(x, trim = TRUE, scientific = FALSE, drop0trailing = TRUE, digits = 12), "")
  bounded <- any(out$a > 0) || any(is.finite(out$b))
  lines <- paste(out$Family, num_text(out$K), num_text(out$lambda), sep = "; ")
  if (bounded) lines <- paste(lines, num_text(out$a), num_text(out$b), sep = "; ")
  paste(sub("[; ]+$", "", lines), collapse = "\n")
}

# Square-root rule with bounds for one aggregate quantity X.
ap_sqrt_rule <- function(X, fam) {
  root <- sqrt(fam$K * fam$lambda)
  if (X < sum(fam$a) - 1e-9 || X > sum(fam$b) + 1e-9) return(rep(NA_real_, nrow(fam)))
  Y <- rep(NA_real_, nrow(fam))
  repeat {
    open <- is.na(Y)
    if (!any(open)) break
    left <- X - sum(Y[!open])
    y <- left * root[open] / sum(root[open])
    low <- pmax(fam$a[open] - y, 0)
    high <- pmax(y - fam$b[open], 0)
    if (sum(low) + sum(high) < 1e-9) {
      Y[open] <- y
      break
    }
    # Fix first the side (minimum or maximum) that is violated more in total.
    if (sum(low) >= sum(high)) Y[open] <- ifelse(low > 0, fam$a[open], NA)
    else Y[open] <- ifelse(high > 0, fam$b[open], NA)
  }
  Y
}

ap_family_colors <- function(n) {
  rep(c("#2C7BB6", "#D95F02", "#1B9E77", "#7570B3", "#9DB4CF", "#3B3B3B"), length.out = n)
}

# Average annual setup cost sum K_j lambda_j / Y_j of a split of X
ap_setup_cost <- function(Y, fam) sum(fam$K * fam$lambda / Y)

disaggregation_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("Disaggregation (square-root rule)"),
      ap_setup_info_ui(ns),
      selectInput(ns("source"), "Aggregate plan to split",
                  choices = c("Chase plan", "Level plan", "Mixed plan", "Linear programming",
                              "Enter quantities manually")),
      conditionalPanel(
        "input.source != 'Enter quantities manually'", ns = ns,
        radioButtons(ns("version"), "Version of the plan",
                     choices = c("Original plan", "Whole workers (rounded up)"),
                     selected = "Whole workers (rounded up)")
      ),
      conditionalPanel(
        "input.source == 'Enter quantities manually'", ns = ns,
        textInput(ns("manual"), "Aggregate production X* per period (one value or a list)", "1200")
      ),
      textAreaInput(ns("families"),
                    "Product families: name, setup cost K_j, annual demand λ_j [, minimum, maximum]",
                    value = ap_family_example, rows = 5),
      fileInput(ns("family_file"), "or upload the families (Excel or CSV)",
                accept = c(".xlsx", ".xls", ".csv", ".txt")),
      uiOutput(ns("file_message")),
      helpText("One family per line. Minimum and maximum (units per period) are optional.",
               "The file needs the columns family name, setup cost and annual demand.")
    ),
    mainPanel(
      h3(textOutput(ns("headline"))),
      uiOutput(ns("notes")),
      h4("Product families"),
      div(style = "overflow-x: auto;", tableOutput(ns("family_table"))),
      h4("Disaggregated plan by period"),
      div(style = "overflow-x: auto;", tableOutput(ns("period_table"))),
      downloadButton(ns("download"), "Download the disaggregated plan (CSV)"),
      plotOutput(ns("plot"), height = "360px"),
      h4("Cost of each item"),
      div(style = "overflow-x: auto;", tableOutput(ns("cost_table"))),
      plotOutput(ns("compare_plot"), height = "340px"),
      plotOutput(ns("runout_plot"), height = "340px"),
      plotOutput(ns("cum_plot"), height = "380px"),
      wellPanel(h4("Method"), withMathJax(
        p("The aggregate production \\(X^*\\) of each period is divided among the families so",
          "that the average annual setup cost is minimized:"),
        p("$$\\min \\sum_j \\frac{K_j \\lambda_j}{Y_j} \\quad \\text{s.t.} \\quad \\sum_j Y_j = X^*,\\ a_j \\le Y_j \\le b_j$$"),
        p("Without bounds the optimal run sizes follow the square-root rule:"),
        p("$$Y_j = X^* \\frac{\\sqrt{K_j \\lambda_j}}{\\sum_i \\sqrt{K_i \\lambda_i}}$$"),
        p("With bounds, a family outside its limits is fixed at the limit and the rest is shared",
          "by the same rule among the other families."),
        p("\\(K_j \\lambda_j / Y_j\\) is a cost per year: family j needs \\(\\lambda_j / Y_j\\) setups per year when",
          "every run makes \\(Y_j\\) units. So the periods are averaged, not added up, and the setup",
          "cost is listed separately from the cost of the aggregate plan. One run of \\(Y_j\\) units",
          "lasts \\(12\\, Y_j / \\lambda_j\\) months.")
      ))
    )
  )
}

disaggregation_server <- function(id, setup, plans) {
  moduleServer(id, function(input, output, session) {
    output$setup_info <- renderUI(ap_setup_info(ap_quiet(setup())))

    # Uploaded families are written into the text box, where they can be edited.
    file_note <- reactiveVal(NULL)
    observeEvent(input$family_file, {
      f <- input$family_file
      text <- tryCatch(ap_families_from_file(fc_read_file(f$datapath, f$name)), error = function(e) e)
      if (inherits(text, "error")) {
        file_note(paste("The family file was not used:", conditionMessage(text)))
      } else {
        file_note("The families of the file are now in the box above.")
        updateTextAreaInput(session, "families", value = text)
      }
    })
    output$file_message <- renderUI(if (!is.null(file_note())) div(class = "text-muted", p(file_note())))

    # Versions of the chosen plan (the chase plan has two whole-worker versions)
    observe({
      req(input$source %in% names(plans))
      p <- ap_quiet(plans[[input$source]]())
      nm <- names(p$plans)
      current <- isolate(input$version)
      updateRadioButtons(session, "version", choices = nm,
                         selected = if (isTRUE(current %in% nm)) current else nm[min(2, length(nm))])
    })

    res <- reactive({
      s <- setup()
      fam <- tryCatch(ap_parse_families(input$families),
                      error = function(e) validate(need(FALSE, conditionMessage(e))))
      if (identical(input$source, "Enter quantities manually")) {
        X <- tryCatch(ap_parse_list(input$manual, s$n, "Aggregate production"),
                      error = function(e) validate(need(FALSE, conditionMessage(e))))
        label <- "manual quantities"
        plan_costs <- NULL
      } else {
        p <- plans[[input$source]]()
        k <- match(input$version %||% "", names(p$plans), nomatch = min(2, length(p$plans)))
        X <- p$plans[[k]]$production
        label <- sprintf("%s – %s", input$source, names(p$plans)[k])
        plan_costs <- p$plans[[k]]$costs
      }
      X[abs(X) < 1e-7] <- 0
      Y <- t(vapply(X, ap_sqrt_rule, numeric(nrow(fam)), fam = fam))
      colnames(Y) <- fam$Family
      # Annual setup cost K_j lambda_j / Y_j of every family in every period
      family_cost <- sweep(1 / Y, 2, fam$K * fam$lambda, "*")
      family_cost[!is.finite(family_cost)] <- NA
      list(s = s, fam = fam, X = X, Y = Y, label = label, setup_cost = rowSums(family_cost),
           family_cost = family_cost, plan_costs = plan_costs)
    })
    quiet <- reactive(ap_quiet(res()))

    output$headline <- renderText({
      r <- res()
      sprintf("Square-root disaggregation of: %s", r$label)
    })

    output$notes <- renderUI({
      r <- quiet()
      notes <- character(0)
      out <- rowSums(is.na(r$Y)) > 0
      if (any(out)) {
        notes <- c(notes, sprintf("In %s the aggregate production is outside the limits of the families together (%s to %s units), so it cannot be split.",
                                  paste(r$s$periods[out], collapse = ", "), ap_num(sum(r$fam$a)),
                                  if (is.finite(sum(r$fam$b))) ap_num(sum(r$fam$b)) else "no maximum"))
      }
      if (any(r$X == 0)) notes <- c(notes, "Periods without production have no setup cost and are not in the averages.")
      root <- sqrt(r$fam$K * r$fam$lambda)
      free <- outer(r$X, root / sum(root))
      if (any(abs(r$Y - free) > 1e-6, na.rm = TRUE)) {
        notes <- c(notes, "A minimum or maximum is active, so the shares differ from the pure square-root rule.")
      } else if (any(!out)) {
        notes <- c(notes, "No limit is active: every period uses the same square-root shares.")
      }
      div(class = "text-muted", lapply(notes, p))
    })

    output$family_table <- renderTable({
      f <- quiet()$fam
      root <- sqrt(f$K * f$lambda)
      ap_format_table(data.frame(Family = f$Family, "Setup cost K_j" = f$K, "Annual demand λ_j" = f$lambda,
                                 "K_j λ_j" = f$K * f$lambda, "sqrt(K_j λ_j)" = root, "Share (%)" = 100 * root / sum(root),
                                 Minimum = f$a, Maximum = ifelse(is.finite(f$b), f$b, NA), check.names = FALSE))
    }, align = "lrrrrrrr")

    # Average over the periods with production
    mean_cost <- reactive({
      r <- quiet()
      ok <- rowSums(is.na(r$family_cost)) == 0
      req(any(ok))
      colMeans(r$family_cost[ok, , drop = FALSE])
    })

    output$cost_table <- renderTable({
      r <- quiet()
      setup <- mean_cost()
      tab <- data.frame(Item = c(paste("Setup cost –", names(setup)), "Total average annual setup cost"),
                        Cost = c(setup, sum(setup)), Basis = "per year", check.names = FALSE)
      if (!is.null(r$plan_costs)) {
        tab <- rbind(tab, data.frame(
          Item = c(paste("Aggregate plan –", names(r$plan_costs)), "Aggregate plan total cost"),
          Cost = c(r$plan_costs, sum(r$plan_costs)), Basis = "planning horizon", check.names = FALSE))
      }
      tab$Cost <- fc_fmt(tab$Cost)
      tab
    }, align = "lrl")

    period_table <- reactive({
      r <- quiet()
      data.frame(Period = r$s$periods, "Aggregate production X*" = r$X, r$Y,
                 "Sum of families" = rowSums(r$Y),
                 "Annual setup cost (sum K λ / Y)" = r$setup_cost, check.names = FALSE)
    })
    output$period_table <- renderTable(ap_format_table(period_table()), align = function() ap_align(period_table()))

    split_matrix <- reactive({
      m <- t(quiet()$Y)
      m[is.na(m)] <- 0
      m
    })

    output$plot <- renderPlot(execOnResize = TRUE, {
      m <- split_matrix()
      ap_bars(m, quiet()$s$periods, ap_family_colors(nrow(m)), ylab = "Units", stacked = TRUE,
              main = "Aggregate production split among the product families")
    })

    # The square-root split against two simple splits of the same quantity
    output$compare_plot <- renderPlot(execOnResize = TRUE, {
      r <- quiet()
      req(any(r$X > 0))
      X <- mean(r$X[r$X > 0])
      f <- r$fam
      root <- sqrt(f$K * f$lambda)
      splits <- list("Square-root rule" = root / sum(root), "In proportion to demand" = f$lambda / sum(f$lambda),
                     "Equal split" = rep(1 / nrow(f), nrow(f)))
      mat <- vapply(splits, function(share) f$K * f$lambda / (X * share), numeric(nrow(f)))
      rownames(mat) <- f$Family
      ap_bars(mat, names(splits), ap_family_colors(nrow(mat)), ylab = "Setup cost per year", stacked = TRUE, max_chars = 24,
              main = sprintf("Annual setup cost of three ways to split %s units (no limits)", ap_num(X, 0)))
    })

    output$runout_plot <- renderPlot(execOnResize = TRUE, {
      m <- split_matrix()
      months <- 12 * m / quiet()$fam$lambda
      ap_bars(months, quiet()$s$periods, ap_family_colors(nrow(m)), ylab = "Months of demand",
              main = "Run-out time: how long the quantity of each family lasts")
    })

    output$cum_plot <- renderPlot(execOnResize = TRUE, {
      r <- quiet()
      m <- split_matrix()
      cum <- t(apply(m, 1, cumsum))
      mat <- rbind("Cumulative net demand" = cumsum(r$s$net), "Cumulative production (all families)" = cumsum(colSums(m)), cum)
      ap_lines(mat, r$s$periods, col = c("#3B3B3B", "#2C7BB6", ap_family_colors(nrow(m) + 1)[-1]),
               ylab = "Cumulative units", main = "Cumulative production vs. cumulative net demand",
               lty = c(1, 2, rep(1, nrow(m))))
    })

    output$download <- downloadHandler(
      filename = function() "disaggregation_square_root.csv",
      content = function(file) utils::write.csv(period_table(), file, row.names = FALSE)
    )
  })
}
