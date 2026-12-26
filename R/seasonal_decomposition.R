# =============================================================================
# Seasonal Decomposition with Moving Averages   (Forecasting > Seasonal series)
# Lecture slides 18-20 and 61-72; Nahmias & Olsen Section 2.9 (Example 2.7)
#   Multiplicative model: D = T x S x C x R     Additive model: D = T + S + C + R
#   (trend, seasonality, cycle, randomness)
#   1. Compute the seasonal indices with centered moving averages (CMA).
#   2. Deseasonalize the data.
#   3. Fit a trend line to the deseasonalized data.
#   4. Forecast future periods with the trend line.
#   5. Multiply by (or add) the seasonal index.
# The data must start with the first period of a season.
# =============================================================================

# Computation (no Shiny) --------------------------------------------------------

# Centered moving average. For an even N the two end periods count half, e.g.
# CMA = (0.5 D1 + D2 + D3 + D4 + 0.5 D5) / 4 for quarterly data (slide 64).
fc_centered_moving_average <- function(D, N) {
  N <- as.integer(N)
  if (N < 2) stop("Season length N must be at least 2.")
  if (length(D) < 2 * N) stop("At least two complete seasons are needed.")
  weights <- if (N %% 2 == 0) c(0.5, rep(1, N - 1), 0.5) / N else rep(1 / N, N)
  half <- length(weights) %/% 2
  n <- length(D)
  cma <- rep(NA_real_, n)
  for (t in (half + 1):(n - half)) cma[t] <- sum(weights * D[(t - half):(t + half)])
  cma
}

# by = "cma": seasonal ratios D / CMA (slides 61-70).
# by = "mean": ratios D / overall mean (slides 71-72, book Example 2.7).
fc_seasonal_decomposition <- function(D, N,
                                      type = c("multiplicative", "additive"),
                                      by = c("cma", "mean")) {
  type <- match.arg(type)
  by <- match.arg(by)
  D <- as.numeric(D)
  N <- as.integer(N)
  n <- length(D)
  if (N < 2) stop("Season length N must be at least 2.")
  if (n < 2 * N) stop("At least two complete seasons are needed.")
  if (type == "multiplicative" && any(D <= 0)) {
    stop("The multiplicative model needs positive observations. Please use the additive model.")
  }
  remove <- if (type == "multiplicative") `/` else `-`
  combine <- if (type == "multiplicative") `*` else `+`

  moving_average <- fc_centered_moving_average(D, N)
  position <- ((seq_len(n) - 1L) %% N) + 1L
  base <- if (by == "cma") moving_average else rep(mean(D[seq_len((n %/% N) * N)]), n)
  raw_seasonal <- remove(D, base)
  if (by == "mean") raw_seasonal[seq_len(n) > (n %/% N) * N] <- NA    # complete seasons only

  average <- vapply(seq_len(N), function(i) mean(raw_seasonal[position == i], na.rm = TRUE), numeric(1))
  # Indices must add up to N (multiplicative) or 0 (additive).
  factors <- if (type == "multiplicative") average * N / sum(average) else average - mean(average)
  seasonal <- factors[position]
  deseasonalized <- remove(D, seasonal)
  regression <- fc_regression(deseasonalized)
  trend <- regression$a + regression$b * seq_len(n)

  list(
    N = N, type = type, by = by, moving_average = moving_average,
    raw_seasonal = raw_seasonal, average = average, factors = factors,
    seasonal = seasonal, deseasonalized = deseasonalized,
    regression = regression, trend = trend, fitted = combine(trend, seasonal),
    cycle = remove(moving_average, trend),
    irregular = remove(remove(D, moving_average), seasonal)
  )
}

fc_decomposition_forecast <- function(fit, n, h) {
  future_t <- n + seq_len(h)
  future_position <- ((future_t - 1L) %% fit$N) + 1L
  future_trend <- fit$regression$a + fit$regression$b * future_t
  if (fit$type == "multiplicative") {
    future_trend * fit$factors[future_position]
  } else {
    future_trend + fit$factors[future_position]
  }
}

# UI ---------------------------------------------------------------------------

seasonal_decomposition_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("Seasonal Decomposition with Moving Averages"),
      fc_data_ui(ns, default_example = "Turner Industries quarterly sales (Slides)"),
      hr(),
      radioButtons(
        ns("type"), "Time series model",
        choices = c("Multiplicative (D = T x S x C x R)" = "multiplicative",
                    "Additive (D = T + S + C + R)" = "additive")
      ),
      radioButtons(
        ns("by"), "Seasonal indices from",
        choices = c("Centered moving averages (CMA)" = "cma",
                    "Overall average of the data (Book Example 2.7)" = "mean")
      ),
      radioButtons(
        ns("mode"), "How should the season length N be chosen?",
        choices = c("I will enter N" = "manual",
                    "Suggest N from the autocorrelations" = "best")
      ),
      conditionalPanel(
        "input.mode == 'manual'", ns = ns,
        numericInput(ns("N"), "Season length N", value = 4, min = 2, step = 1),
        helpText("For example: 4 for quarterly data, 12 for monthly data, 5 for working days.")
      ),
      helpText("The first observation must be the first period of a season.",
               "At least two complete seasons are needed."),
      hr(),
      fc_common_ui(ns, horizon_default = NA,
                   horizon_label = "Number of future periods (empty = one season)")
    ),
    mainPanel(
      fc_results_ui(
        ns,
        extra = tagList(
          h4("Step 1: Seasonal indices"),
          plotOutput(ns("cma_plot"), height = "340px"),
          plotOutput(ns("ratio_plot"), height = "300px"),
          div(style = "overflow-x: auto;", tableOutput(ns("factor_table"))),
          plotOutput(ns("factor_plot"), height = "300px"),
          h4("Steps 2-3: Deseasonalized data and trend line"),
          plotOutput(ns("trend_plot"), height = "340px"),
          h4("Steps 4-5: Forecast of future periods"),
          tableOutput(ns("future_table")),
          h4("Components of the series"),
          plotOutput(ns("component_plot"), height = "560px")
        ),
        method = tagList(
          p("1. Compute the centered moving average (CMA) and the seasonal ratio",
            "\\(D_t / CMA_t\\) (additive model: \\(D_t - CMA_t\\)). Average the ratios of like",
            "periods. If the indices do not add up to N, multiply each by N / (sum of indices)."),
          p("2. Deseasonalize: divide each observation by its seasonal index."),
          p("3. Find the trend line \\(T_t = a + b\\,t\\) of the deseasonalized data by least squares."),
          p("4. Forecast future periods with the trend line."),
          p("5. Multiply the trend forecast by the seasonal index: \\(F_t = T_t S_t\\)",
            "(additive model: \\(F_t = T_t + S_t\\))."),
          p("With the option 'overall average', step 1 uses \\(D_t / \\bar{D}\\) instead of",
            "\\(D_t / CMA_t\\)."),
          p("Turner Industries: the slides round the values during the calculation",
            "(155.2 x 0.85 = 131.92). Without rounding the forecast for period 13 is 131.81."),
          p("Errors are measured on the same data that was used to compute the indices",
            "and the trend line, so they show how well the method fits past data.")
        )
      )
    )
  )
}

# Server -----------------------------------------------------------------------

seasonal_decomposition_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    series <- fc_data_server(input, output, session)

    res <- reactive({
      s <- series()
      D <- s$values
      n <- length(D)
      notes <- s$notes
      warnings <- s$warnings
      search <- NULL

      if (identical(input$mode, "best")) {
        suggestion <- tryCatch(fc_suggest_season_length(D),
                               error = function(e) validate(need(FALSE, conditionMessage(e))))
        N <- suggestion$N
        found <- fc_season_search(suggestion)
        notes <- c(notes, found$note)
        warnings <- c(warnings, found$warning)
        search <- found$search
      } else {
        N <- fc_whole(input$N, "The season length N", 2)
      }

      validate(need(n >= 2 * N, sprintf(
        "At least two complete seasons (2 x %d = %d observations) are needed; the series has %d.",
        N, 2 * N, n
      )))
      fit <- tryCatch(
        fc_seasonal_decomposition(D, N, input$type, if (is.null(input$by)) "cma" else input$by),
        error = function(e) validate(need(FALSE, conditionMessage(e)))
      )
      h <- fc_horizon(input$h, N)
      from <- fc_from(input$from, n)
      future <- fc_decomposition_forecast(fit, n, h)
      all_position <- ((seq_len(n + h) - 1L) %% N) + 1L
      future_trend <- fit$regression$a + fit$regression$b * (n + seq_len(h))

      notes <- c(notes, sprintf(
        "Trend line of the deseasonalized data: T = %s.", fc_line_text(fit$regression, 3)))
      if (n %% N != 0) notes <- c(notes, sprintf(
        "The last %d observation(s) form an incomplete season.%s", n %% N,
        if (fit$by == "mean") " They are not used for the seasonal indices." else ""
      ))

      mult <- fit$type == "multiplicative"
      extra <- data.frame(
        "Position in season" = all_position,
        cma = c(fit$moving_average, rep(NA, h)),
        ratio = c(fit$raw_seasonal, rep(NA, h)),
        "Seasonal index (S)" = fit$factors[all_position],
        deseasonalized = c(fit$deseasonalized, rep(NA, h)),
        "Trend line (T)" = c(fit$trend, future_trend),
        check.names = FALSE
      )
      names(extra)[c(2, 3, 5)] <- c("CMA",
                                    if (fit$by == "cma") { if (mult) "Seasonal ratio (D / CMA)" else "Difference (D - CMA)" }
                                    else { if (mult) "Seasonal ratio (D / mean)" else "Difference (D - mean)" },
                                    if (mult) "Deseasonalized (D / S)" else "Deseasonalized (D - S)")

      list(
        label = sprintf("Seasonal decomposition (%s, N = %d)", fit$type, N),
        series_name = s$name, D = D, F = fit$fitted, future = future,
        from = from, extra = extra, notes = notes, warnings = warnings, search = search, fit = fit,
        ts_limit = input$ts_limit
      )
    })

    output$factor_table <- renderTable({
      fit <- res()$fit
      n <- length(fit$raw_seasonal)
      seasons <- ceiling(n / fit$N)
      raw_matrix <- matrix(c(fit$raw_seasonal, rep(NA, seasons * fit$N - n)), nrow = fit$N)
      tab <- data.frame("Position in season" = as.character(seq_len(fit$N)), check.names = FALSE)
      raw_name <- if (fit$type == "multiplicative") "ratio" else "difference"
      for (j in seq_len(seasons)) {
        tab[[sprintf("Season %d %s", j, raw_name)]] <- raw_matrix[, j]
      }
      tab[["Average"]] <- fit$average
      tab[["Seasonal index"]] <- fit$factors
      total <- as.list(rep(NA, ncol(tab)))
      names(total) <- names(tab)
      total[[1]] <- "Sum"
      total[["Average"]] <- sum(fit$average)
      total[["Seasonal index"]] <- round(sum(fit$factors), 10)
      rbind(tab, as.data.frame(total, check.names = FALSE))
    }, digits = 4, na = "")

    output$future_table <- renderTable({
      r <- res()
      n <- length(r$D)
      i <- n + seq_along(r$future)
      data.frame(Period = i, "Trend line (T)" = r$extra[["Trend line (T)"]][i],
                 "Seasonal index (S)" = r$extra[["Seasonal index (S)"]][i],
                 "Forecast (F)" = r$future, check.names = FALSE)
    }, digits = 3)

    output$cma_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      n <- length(r$D)
      fc_canvas(c(1, n), r$D, "Period", r$series_name, "Original data and centered moving average",
                legend = list(legend = c("Original data", "Centered moving average (CMA)"),
                              col = fc_col[c("dark", "blue")], pch = c(19, NA), lty = 1, lwd = 2.5))
      lines(seq_len(n), r$D, type = "o", pch = 19, cex = 0.8, lwd = 1.5, col = fc_col[["dark"]])
      lines(seq_len(n), r$fit$moving_average, lwd = 3, col = fc_col[["blue"]])
    })

    output$ratio_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      fit <- r$fit
      mult <- fit$type == "multiplicative"
      position <- ((seq_along(r$D) - 1L) %% fit$N) + 1L
      fc_canvas(c(0.7, fit$N + 0.3), c(fit$raw_seasonal, fit$factors, if (mult) 1 else 0), "Position in season",
                if (mult) "Seasonal ratio" else "Seasonal difference",
                "Seasonal ratios of like periods and their average (seasonal index)",
                legend = list(legend = c("One season", "Seasonal index"), col = fc_col[c("light", "orange")],
                              pch = c(19, NA), lty = c(NA, 1), lwd = 3, pt.cex = 1.4))
      abline(h = if (mult) 1 else 0, lty = 2, col = "grey40")
      points(position, fit$raw_seasonal, pch = 19, cex = 1.4, col = fc_col[["light"]])
      segments(seq_len(fit$N) - 0.25, fit$factors, seq_len(fit$N) + 0.25, fit$factors, lwd = 4, col = fc_col[["orange"]])
    })

    output$factor_plot <- renderPlot(execOnResize = TRUE, {
      fit <- res()$fit
      mult <- fit$type == "multiplicative"
      middle <- if (mult) 1 else 0
      fc_bars(fit$factors, seq_len(fit$N), xlab = "Position in season", ylab = "Seasonal index",
              main = sprintf("Seasonal indices (sum = %d)", if (mult) fit$N else 0L),
              col = ifelse(fit$factors >= middle, "#2C7BB6", "#9DB4CF"), hline = middle,
              digits = if (fit$N <= 12) { if (mult) 3 else 2 },
              legend = list(legend = c("Above average", "Below average", "Average"),
                            col = c("#2C7BB6", "#9DB4CF", "#3B3B3B"), pch = c(15, 15, NA),
                            pt.cex = 1.6, lty = c(NA, NA, 2), lwd = 2))
    })

    output$trend_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      fit <- r$fit
      n <- length(r$D)
      all_t <- seq_len(n + length(r$future))
      fc_canvas(range(all_t), c(fit$deseasonalized, r$extra[["Trend line (T)"]], r$future), "Period", r$series_name,
                sprintf("Deseasonalized data and trend line T = %s", fc_line_text(fit$regression, 3)),
                legend = list(legend = c("Deseasonalized data", "Trend line", "Reseasonalized forecast"),
                              col = fc_col[c("blue", "dark", "orange")], pch = c(19, NA, 17),
                              lty = c(1, 1, 2), lwd = 2.5))
      abline(v = n + 0.5, lty = 3, col = "grey50")
      lines(all_t, r$extra[["Trend line (T)"]], lwd = 2.5, col = fc_col[["dark"]])
      lines(seq_len(n), fit$deseasonalized, type = "o", pch = 19, lwd = 1.5, col = fc_col[["blue"]])
      lines(n + seq_along(r$future), r$future, type = "o", pch = 17, cex = 1.3, lty = 2, lwd = 2, col = fc_col[["orange"]])
    })

    # T, S, C and R: together they give the original data back
    output$component_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      fit <- r$fit
      n <- length(r$D)
      mult <- fit$type == "multiplicative"
      old_par <- par(mfrow = c(2, 2))
      on.exit(par(old_par), add = TRUE)
      draw <- function(y, main, ylab, col, middle = NULL) {
        fc_canvas(c(1, n), c(y, middle), "Period", ylab, main)
        if (!is.null(middle)) abline(h = middle, lty = 2, col = "grey40")
        lines(seq_len(n), y, type = "o", pch = 19, cex = 0.7, lwd = 2, col = col)
      }
      m <- if (mult) 1 else 0
      draw(fit$trend, "Trend T (trend line)", r$series_name, fc_col[["dark"]])
      draw(fit$seasonal, "Seasonality S (seasonal index)", "S", fc_col[["blue"]], m)
      draw(fit$cycle, if (mult) "Cycle C = CMA / T" else "Cycle C = CMA - T", "C", fc_col[["green"]], m)
      draw(fit$irregular, if (mult) "Randomness R = D / (CMA x S)" else "Randomness R = D - CMA - S", "R", fc_col[["orange"]], m)
    })

    fc_results_server(output, session, res, "seasonal_decomposition")
  })
}
