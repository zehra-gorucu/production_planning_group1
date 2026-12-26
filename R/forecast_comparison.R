# =============================================================================
# Comparison of the forecasting methods          (Forecasting > Comparison)
# Lecture slides 22-26, 46 and 50; Nahmias & Olsen Sections 2.6-2.9
# All methods forecast the same series and their MAD, MSE and MAPE are measured
# over the same periods, so the numbers can be compared directly.
# =============================================================================

fc_compare_choices <- c(
  "Moving Average" = "ma", "Weighted Moving Average" = "wma",
  "Exponential Smoothing" = "es", "Holt's Method" = "holt",
  "Seasonal Factors (quick and dirty)" = "sf",
  "Seasonal Decomposition (multiplicative, CMA)" = "sd",
  "Winters' Method" = "winters", "Box-Jenkins ARIMA(p,d,q)" = "bj"
)

# Computation (no Shiny) --------------------------------------------------------

# First period in which each chosen method has a forecast.
fc_compare_start <- function(methods, par, n, best) {
  first <- c(
    ma = (if (best) min(6, n - 2) else par$N) + 1,
    wma = (if (best) min(3, n - 2) else length(par$w)) + 1,
    es = 1, holt = 1, sf = 1, sd = 1,
    winters = 2 * par$season + 1,
    bj = if (best) 5 else sum(par$order[2], max(0, par$order[c(1, 3)]), 1)
  )
  first[methods]
}

# One method: list(label, F, next_value). In "best" mode the parameters with the
# smallest error (crit) over the periods t >= from are searched.
fc_compare_one <- function(method, D, par, from, best, crit) {
  n <- length(D)
  score <- function(F) {
    value <- fc_errors(D, F, from)[[crit]]
    if (is.na(value)) Inf else value
  }
  N <- par$season
  switch(method,
    ma = {
      k <- if (best) which.min(vapply(seq_len(min(6, n - 2)), function(k) score(fc_ma(D, k)$F), 0)) else par$N
      fit <- fc_ma(D, k)
      list(label = sprintf("MA(%d)", k), F = fit$F, next_value = fit$next_value)
    },
    wma = {
      w <- par$w
      if (best) {
        tried <- lapply(2:min(3, n - 2), function(k) {
          W <- fc_weight_grid(k)
          s <- fc_wma_search(D, W, from)[, crit]
          list(w = W[which.min(s), ], value = min(s))
        })
        w <- tried[[which.min(vapply(tried, `[[`, 0, "value"))]]$w
      }
      fit <- fc_wma(D, w)
      list(label = sprintf("WMA(%s)", paste(format(w, trim = TRUE), collapse = "; ")), F = fit$F, next_value = fit$next_value)
    },
    es = {
      alphas <- seq(0.01, 1, by = 0.01)
      a <- if (best) alphas[which.min(vapply(alphas, function(a) score(fc_ses(D, a, par$S0)$F), 0))] else par$alpha
      fit <- fc_ses(D, a, par$S0)
      list(label = sprintf("ES(\u03b1 = %.2f)", a), F = fit$F, next_value = fit$next_value)
    },
    holt = {
      ab <- if (best) fc_holt_search(D, par$S0, par$G0, from, crit) else list(alpha = par$holt[1], beta = par$holt[2])
      fit <- fc_holt(D, ab$alpha, ab$beta, par$S0, par$G0)
      list(label = sprintf("Holt(%.2f; %.2f)", ab$alpha, ab$beta), F = fit$F, next_value = fit$future[1])
    },
    sf = {
      if (n < 2 * N) stop("at least two complete seasons are needed.")
      sf <- fc_seasonal_factors(D, N)
      F <- sf$mean * sf$factors[fc_season_position(seq_len(n + 1), N)]
      list(label = sprintf("Seasonal factors(N = %d)", N), F = F[seq_len(n)], next_value = F[n + 1])
    },
    sd = {
      fit <- fc_seasonal_decomposition(D, N)
      list(label = sprintf("Decomposition(N = %d)", N), F = fit$fitted, next_value = fc_decomposition_forecast(fit, n, 1))
    },
    winters = {
      if (n < 2 * N + 1) stop("two complete seasons and one more observation are needed.")
      initial <- fc_winters_initial(D, N)
      abc <- if (best) fc_winters_search(D, N, initial, from, crit, "needed") else
        list(alpha = par$winters[1], beta = par$winters[2], gamma = par$winters[3])
      fit <- fc_winters(D, N, abc$alpha, abc$beta, abc$gamma, initial, 1, "needed")
      list(label = sprintf("Winters(%.2f; %.2f; %.2f)", abc$alpha, abc$beta, abc$gamma), F = fit$F, next_value = fit$future)
    },
    bj = {
      order <- if (best) fc_bj_search(D, "ARIMA", 2, 2, 2, crit, from)$order else par$order
      fit <- fc_bj_fit(D, order, 1)
      list(label = fc_bj_order_label(order), F = fit$fitted, next_value = fit$future)
    }
  )
}

# UI ---------------------------------------------------------------------------
forecast_comparison_ui <- function(id) {
  ns <- NS(id)
  shows <- function(...) sprintf("input.methods && (%s)", paste(sprintf("input.methods.indexOf('%s') > -1", c(...)), collapse = " || "))
  sidebarLayout(
    sidebarPanel(
      h4("Comparison of Methods"),
      fc_data_ui(ns, default_example = "Engine failures (Book Example 2.2)"),
      hr(),
      checkboxGroupInput(ns("methods"), "Methods to compare", choices = fc_compare_choices,
                         selected = c("ma", "es", "holt")),
      radioButtons(ns("mode"), "How should the parameters be chosen?",
                   choices = c("I will enter them" = "manual", "Find the best values of each method" = "best")),
      conditionalPanel("input.mode == 'best'", ns = ns, fc_criterion_ui(ns)),
      conditionalPanel(
        "input.mode == 'manual'", ns = ns,
        conditionalPanel(shows("ma"), ns = ns, numericInput(ns("N"), "Moving average: N", value = 3, min = 1, step = 1)),
        conditionalPanel(shows("wma"), ns = ns, textInput(ns("w"), "Weighted moving average: weights, most recent first", value = "3, 2, 1")),
        conditionalPanel(shows("es"), ns = ns, numericInput(ns("alpha"), "Exponential smoothing: α", value = 0.1, min = 0.01, max = 1, step = 0.05)),
        conditionalPanel(shows("holt"), ns = ns, textInput(ns("holt"), "Holt: α, β", value = "0.1, 0.1")),
        conditionalPanel(shows("winters"), ns = ns, textInput(ns("winters"), "Winters: α, β, γ", value = "0.2, 0.1, 0.1")),
        conditionalPanel(shows("bj"), ns = ns, textInput(ns("order"), "ARIMA: p, d, q", value = "1, 1, 1"))
      ),
      conditionalPanel(shows("sf", "sd", "winters"), ns = ns,
                       numericInput(ns("season"), "Season length N", value = 4, min = 2, step = 1)),
      conditionalPanel(
        shows("es", "holt"), ns = ns,
        radioButtons(ns("init"), "Initial level S₀ and slope G₀ (ES and Holt)",
                     choices = c("Fit a regression line (first half of the data)" = "regression",
                                 "Enter manually" = "manual"), selected = "manual"),
        conditionalPanel("input.init == 'manual'", ns = ns,
                         numericInput(ns("S0"), "Initial level S₀", value = 200),
                         numericInput(ns("G0"), "Initial slope G₀ (Holt)", value = 10))
      ),
      hr(),
      numericInput(ns("from"), "Measure errors from period", value = 1, min = 1, step = 1),
      helpText("The errors are measured from the first period in which all chosen methods have a forecast,",
               "or later if you enter a later period.")
    ),
    mainPanel(
      h3(textOutput(ns("headline"))),
      uiOutput(ns("notes")),
      h4("Error measures over the same periods"),
      div(style = "overflow-x: auto;", tableOutput(ns("table"))),
      plotOutput(ns("bar_plot"), height = "320px"),
      h4("Forecasts of all methods"),
      plotOutput(ns("line_plot"), height = "400px"),
      h4("Forecast errors of all methods"),
      plotOutput(ns("error_plot"), height = "360px"),
      p(class = "text-muted", "Errors that stay on one side of zero show a biased forecast."),
      h4("Forecasts by period"),
      div(style = "overflow-x: auto;", tableOutput(ns("period_table"))),
      downloadButton(ns("download"), "Download table (CSV)"),
      br(), br(),
      wellPanel(
        h4("Method"),
        p("MAD is the average absolute error, MSE the average squared error and MAPE the average",
          "absolute error as a percentage of demand. MSE gives more importance to large errors,",
          "so the three measures may choose different methods."),
        p("Moving averages and exponential smoothing suit stationary series, Holt's method a",
          "series with trend, and the seasonal methods a series with a repeating pattern."),
        p("Seasonal factors, seasonal decomposition and ARIMA compute their factors or parameters",
          "from all the data and are then measured on the same data. This gives them an advantage over",
          "methods that forecast each period only from earlier periods."),
        p("Engine failures, periods 4 to 8 (textbook and slide 50): MAD = 57.6 for MA(3), 49.2 for",
          "ES(0.1) and 46.4 for Holt's method. The textbook rounds the ES forecasts to whole",
          "numbers; without rounding the MAD of ES is 49.4.")
      )
    )
  )
}

# Server -----------------------------------------------------------------------
forecast_comparison_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    series <- fc_data_server(input, output, session, min_n = 5)

    res <- reactive({
      s <- series()
      D <- s$values
      n <- length(D)
      methods <- input$methods
      validate(need(length(methods) > 0, "Please choose at least one method."))
      best <- identical(input$mode, "best")
      has <- function(...) any(c(...) %in% methods)
      constants <- function(text, count, label) {
        x <- fc_parse_list(text)
        validate(need(length(x) == count && !anyNA(x) && all(x > 0 & x <= 1), sprintf(
          "%s: please enter %d numbers greater than 0 and at most 1.", label, count)))
        x
      }

      par <- list(season = 2L)
      if (has("sf", "sd", "winters")) par$season <- fc_whole(input$season, "The season length N", 2)
      if (!best) {
        if (has("ma")) {
          par$N <- fc_whole(input$N, "N")
          validate(need(par$N < n, sprintf("N must be smaller than the number of observations (%d).", n)))
        }
        if (has("wma")) {
          par$w <- fc_parse_list(input$w)
          validate(need(length(par$w) >= 1 && length(par$w) < n && !anyNA(par$w) && all(par$w >= 0) && sum(par$w) > 0,
                        "Weights must be non-negative numbers, not all zero, and fewer than the observations."))
        }
        if (has("es")) {
          par$alpha <- input$alpha
          validate(need(is.numeric(par$alpha) && is.finite(par$alpha) && par$alpha > 0 && par$alpha <= 1,
                        "Exponential smoothing: α must be greater than 0 and at most 1."))
        }
        if (has("holt")) par$holt <- constants(input$holt, 2, "Holt")
        if (has("winters")) par$winters <- constants(input$winters, 3, "Winters")
        if (has("bj")) {
          par$order <- fc_parse_list(input$order)
          validate(need(length(par$order) == 3 && !anyNA(par$order) && all(par$order %in% 0:5) && par$order[2] <= 3 && sum(par$order) > 0,
                        "ARIMA: please enter p, d and q as whole numbers, e.g. 1, 1, 1."))
        }
      }
      notes <- s$notes
      if (has("es", "holt")) {
        if (identical(input$init, "manual")) {
          validate(need(is.numeric(input$S0) && is.finite(input$S0) && is.numeric(input$G0) && is.finite(input$G0),
                        "Please enter S0 and G0."))
          par$S0 <- input$S0
          par$G0 <- input$G0
        } else {
          reg <- fc_initial_regression(D, NA)
          par$S0 <- reg$a
          par$G0 <- reg$b
          notes <- c(notes, sprintf("Initial values of ES and Holt from regression on periods 1 to %d: %s.", reg$k, fc_line_text(reg)))
        }
      }

      warnings <- s$warnings
      first <- fc_compare_start(methods, par, n, best)
      long <- methods[first > n]
      for (m in long) warnings <- c(warnings, sprintf(
        "%s was left out: with %d observations there is no period in which its error can be measured.",
        names(fc_compare_choices)[fc_compare_choices == m], n))
      methods <- setdiff(methods, long)
      validate(need(length(methods) > 0, "The series is too short to compare these methods."))
      from <- max(fc_from(input$from, n), first[methods])
      fits <- list()
      for (m in methods) {
        fit <- tryCatch(fc_compare_one(m, D, par, from, best, input$crit), error = function(e) {
          warnings <<- c(warnings, sprintf("%s was left out: %s", names(fc_compare_choices)[fc_compare_choices == m], conditionMessage(e)))
          NULL
        })
        if (!is.null(fit)) fits[[m]] <- fit
      }
      validate(need(length(fits) > 0, paste(c("No method could be used.", warnings), collapse = " ")))
      errors <- lapply(fits, function(f) fc_errors(D, f$F, from))
      table <- data.frame(
        Method = vapply(fits, `[[`, "", "label"),
        MAD = vapply(errors, `[[`, 0, "MAD"), MSE = vapply(errors, `[[`, 0, "MSE"),
        "MAPE (%)" = vapply(errors, `[[`, 0, "MAPE"),
        "Average error" = vapply(fits, function(f) mean((f$F - D)[from:n]), 0),
        forecast = vapply(fits, `[[`, 0, "next_value"),
        check.names = FALSE, row.names = NULL
      )
      names(table)[6] <- sprintf("Forecast for period %d", n + 1)
      list(D = D, name = s$name, fits = fits, table = table, from = from, notes = notes, warnings = warnings)
    })

    output$headline <- renderText({
      tab <- res()$table
      sprintf("Smallest MAD: %s", tab$Method[which.min(tab$MAD)])
    })

    output$notes <- renderUI({
      r <- res()
      tagList(
        if (length(r$warnings)) div(class = "alert alert-warning", lapply(r$warnings, p)),
        div(class = "text-muted", p(sprintf("All errors are measured over periods %d to %d (n = %d).",
                                            r$from, length(r$D), length(r$D) - r$from + 1)), lapply(r$notes, p))
      )
    })

    output$table <- renderTable(res()$table, digits = 2)

    cols <- c("#2C7BB6", "#D95F02", "#1B9E77", "#7570B3", "#9DB4CF", "#F2A766", "#84CDB6", "#B9B4DC")
    # The same color for a method in every plot
    method_col <- function(r) cols[match(names(r$fits), fc_compare_choices)]

    output$bar_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      old_par <- par(mfrow = c(1, 3), cex = 0.9)
      on.exit(par(old_par), add = TRUE)
      short <- c(ma = "MA", wma = "WMA", es = "ES", holt = "Holt", sf = "Factors", sd = "Decomp.", winters = "Winters", bj = "ARIMA")
      for (m in c("MAD", "MSE", "MAPE (%)")) {
        x <- fc_bars(r$table[[m]], rep("", nrow(r$table)), main = m, xlab = "", ylab = "",
                     col = method_col(r), digits = if (nrow(r$table) <= 5) 1)
        text(x, par("usr")[3] - diff(par("usr")[3:4]) * 0.03, short[names(r$fits)], srt = 45, adj = c(1, 1), xpd = NA)
      }
    })

    output$line_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      lines <- lapply(r$fits, `[[`, "F")
      names(lines) <- r$table$Method
      fc_plot_lines(r$D, lines, "Actual series and forecasts", r$name, cols = method_col(r))
      if (r$from > 1) abline(v = r$from - 0.5, lty = 3, col = "grey40")
    })

    output$error_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      n <- length(r$D)
      t <- r$from:n
      E <- lapply(r$fits, function(f) (f$F - r$D)[t])
      fc_canvas(c(r$from - 0.2, n + 0.2), c(unlist(E), 0), "Period", "Error e = F - D", "Forecast error by period",
                legend = list(legend = r$table$Method, col = method_col(r), lwd = 2, lty = 1, pch = 19))
      abline(h = 0, col = "grey40", lwd = 1.5)
      for (i in seq_along(E)) lines(t, E[[i]], type = "o", pch = 19, cex = 0.8, lwd = 2, col = method_col(r)[i])
    })

    period_table <- function(r) {
      tab <- data.frame(Period = seq_along(r$D), Actual = r$D)
      for (i in seq_along(r$fits)) tab[[r$table$Method[i]]] <- r$fits[[i]]$F
      tab
    }
    output$period_table <- renderTable(period_table(res()), digits = 2, na = "")
    output$download <- downloadHandler(
      filename = function() "forecast_comparison.csv",
      content = function(file) utils::write.csv(period_table(res()), file, row.names = FALSE, na = "")
    )
  })
}
