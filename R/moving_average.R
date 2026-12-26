# =============================================================================
# Moving Average - MA(N)            (Forecasting > Stationary series)
# Nahmias & Olsen Section 2.7; lecture slides 28-32 and 37-38
#   F_t = (D_{t-1} + D_{t-2} + ... + D_{t-N}) / N
# Multiple-step-ahead forecasts equal the one-step-ahead forecast.
# =============================================================================

# Computation (no Shiny) --------------------------------------------------------
fc_ma <- function(D, N) {
  n <- length(D)
  F <- rep(NA_real_, n)
  if (n > N) for (t in (N + 1):n) F[t] <- mean(D[(t - N):(t - 1)])
  list(F = F, next_value = mean(D[(n - N + 1):n]))
}

# UI ---------------------------------------------------------------------------
moving_average_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("Moving Average"),
      fc_data_ui(ns, default_example = "Wallace Garden shed sales (Slides)"),
      hr(),
      radioButtons(ns("mode"), "How should N be chosen?",
                   choices = c("I will enter N" = "manual", "Find the best N" = "best")),
      conditionalPanel(
        "input.mode == 'manual'", ns = ns,
        numericInput(ns("N"), "N (number of past periods)", value = 3, min = 1, step = 1)
      ),
      conditionalPanel(
        "input.mode == 'best'", ns = ns,
        numericInput(ns("Nmax"), "Largest N to try", value = 6, min = 2, step = 1),
        fc_criterion_ui(ns)
      ),
      hr(),
      fc_common_ui(ns)
    ),
    mainPanel(
      fc_results_ui(
        ns,
        extra = tagList(
          h4("Effect of N"),
          plotOutput(ns("compare_plot"), height = "340px"),
          p(class = "text-muted", "A larger N gives smoother forecasts, but it reacts more slowly and lags further behind a trend."),
          h4("Periods used in the next forecast"),
          plotOutput(ns("window_plot"), height = "300px"),
          uiOutput(ns("age_text"))
        ),
        method = tagList(
          p("The forecast is the arithmetic average of the N most recent observations:"),
          p("$$F_{t} = \\frac{1}{N}\\sum_{i=t-N}^{t-1} D_i$$"),
          p("Because the series is assumed stationary, the forecast for every future",
            "period equals the next-period forecast. Error: \\(e_t = F_t - D_t\\)."),
          p("Best N: every N from 1 to the largest N is evaluated over the same",
            "periods (those that have a forecast for the largest N), so the",
            "comparison is fair."),
          p("Exponential smoothing uses data of the same average age when",
            "\\(\\alpha = 2/(N+1)\\).")
        ))
    )
  )
}

# Server -----------------------------------------------------------------------
moving_average_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    series <- fc_data_server(input, output, session, gaps = "close")

    res <- reactive({
      s <- series()
      D <- s$values
      n <- length(D)
      h <- fc_horizon(input$h, 1)
      from <- fc_from(input$from, n)
      notes <- s$notes
      search <- NULL

      if (identical(input$mode, "best")) {
        crit <- input$crit
        Nmax <- min(fc_whole(input$Nmax, "The largest N to try", 2), n - 2)
        Ns <- seq_len(Nmax)
        common_from <- max(from, Nmax + 1)
        scores <- t(vapply(Ns, function(N) {
          e <- fc_errors(D, fc_ma(D, N)$F, common_from)
          c(MAD = e$MAD, MSE = e$MSE, MAPE = e$MAPE)
        }, numeric(3)))
        tab <- data.frame(N = as.integer(Ns), scores, check.names = FALSE)
        validate(need(any(!is.na(tab[[crit]])), "The errors cannot be measured in these periods."))
        N <- Ns[which.min(tab[[crit]])]
        from <- common_from
        notes <- c(notes, sprintf(
          "Best N = %d (minimum %s over periods %d to %d).", N, crit, common_from, n))
        search <- list(
          title = sprintf("Search for the best N (criterion: %s)", crit),
          caption = sprintf("All N values are compared over periods %d to %d.", common_from, n),
          plot = function() fc_plot_search_bar(tab$N, tab[[crit]], N, "N", crit),
          table = tab
        )
      } else {
        N <- fc_whole(input$N, "N")
        validate(need(N < n, sprintf("N must be smaller than the number of observations (%d).", n)))
      }

      fit <- fc_ma(D, N)
      list(label = sprintf("MA(%d)", N), series_name = s$name, N = N,
           D = D, F = fit$F, future = rep(fit$next_value, h), from = from,
           extra = NULL, notes = notes, warnings = s$warnings, search = search,
           ts_limit = input$ts_limit)
    })

    # The chosen N next to a longer (or shorter) moving average
    output$compare_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      n <- length(r$D)
      other <- if (2 * r$N < n) 2 * r$N else max(1, r$N %/% 2)
      Ns <- sort(unique(c(r$N, other)))
      lines <- lapply(Ns, function(N) fc_ma(r$D, N)$F)
      names(lines) <- sprintf("MA(%d)", Ns)
      fc_plot_lines(r$D, lines, "Moving averages with different N", r$series_name)
    })

    output$window_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      n <- length(r$D)
      used <- seq_len(n) > n - r$N
      fc_bars(r$D, seq_len(n), xlab = "Period", ylab = r$series_name,
              main = sprintf("Average of the last %d observation(s) = %s", r$N, fc_fmt(r$future[1], fc_digits(r$D))),
              col = ifelse(used, "#2C7BB6", "#9DB4CF"), hline = r$future[1],
              legend = list(legend = c("Used", "Not used", "Next forecast"),
                            col = c("#2C7BB6", "#9DB4CF", "#3B3B3B"), pch = c(15, 15, NA),
                            pt.cex = 1.6, lty = c(NA, NA, 2), lwd = 2))
    })

    output$age_text <- renderUI({
      N <- res()$N
      p(class = "text-muted", sprintf(
        "Average age of the data = (N + 1) / 2 = %s periods. The equivalent smoothing constant is \u03b1 = 2 / (N + 1) = %.3f.",
        format((N + 1) / 2), 2 / (N + 1)))
    })

    fc_results_server(output, session, res, "moving_average")
  })
}
