# =============================================================================
# Seasonal Factors - "quick and dirty" method   (Forecasting > Stationary series)
# Nahmias & Olsen Section 2.9 (Example 2.6); lecture slides 55-60
# For a seasonal series WITHOUT trend, season length N:
#   1. Compute the sample mean of all data.
#   2. Divide each observation by the mean (a factor for every observation).
#   3. Average the factors of like periods -> c_1, ..., c_N  (they add up to N).
#   Forecast for a period in position i of the season = mean * c_i.
# The data must start with the first period of a season.
# =============================================================================

# Computation (no Shiny) --------------------------------------------------------
fc_seasonal_factors <- function(D, N) {
  m <- floor(length(D) / N)                 # number of complete seasons used
  used <- D[seq_len(m * N)]
  mean_all <- mean(used)
  ratios <- matrix(used / mean_all, nrow = N)   # rows: period of season, cols: season
  factors <- rowMeans(ratios)
  list(N = N, m = m, mean = mean_all, ratios = ratios, factors = factors)
}

fc_season_position <- function(t, N) ((t - 1) %% N) + 1

# One line per season, so that the repeating pattern can be seen.
fc_plot_seasons <- function(D, N, ylab) {
  m <- ceiling(length(D) / N)
  M <- matrix(c(D, rep(NA, m * N - length(D))), nrow = N)
  cols <- if (m <= 5) unname(fc_col[c("blue", "orange", "green", "purple", "dark")])[seq_len(m)] else
    grDevices::colorRampPalette(fc_col[c("light", "blue", "dark")])(m)
  shown <- if (m <= 6) seq_len(m) else c(1, m)
  fc_canvas(c(1, N), D, "Period of season", ylab, "Seasonal pattern: one line per season",
            legend = list(legend = c(paste("Season", shown), "Average"),
                          col = c(cols[shown], "#000000"), lty = c(rep(1, length(shown)), 2), lwd = 2))
  for (j in seq_len(m)) lines(seq_len(N), M[, j], type = "o", pch = 19, cex = 0.7, lwd = 1.6, col = cols[j])
  lines(seq_len(N), rowMeans(M, na.rm = TRUE), lwd = 3, lty = 2, col = "#000000")
}

# UI ---------------------------------------------------------------------------
seasonal_factors_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("Seasonal Factors (quick and dirty)"),
      fc_data_ui(ns, default_example = "Bridge traffic, 4 weeks x 5 days (Book Example 2.6)"),
      hr(),
      radioButtons(ns("mode"), "How should the season length N be chosen?",
                   choices = c("I will enter N" = "manual",
                               "Suggest N from the autocorrelations" = "best")),
      conditionalPanel(
        "input.mode == 'manual'", ns = ns,
        numericInput(ns("N"), "Season length N (periods in one season)", value = 5, min = 2, step = 1),
        helpText("For example 4 for quarterly data, 12 for monthly data, 5 for working days.")
      ),
      conditionalPanel(
        "input.mode == 'best'", ns = ns,
        helpText("The lag k (2 ≤ k ≤ n/2) with the largest autocorrelation",
                 "r_k of the first differences is suggested as the season length.")
      ),
      helpText("The first observation must be the first period of a season.",
               "At least two complete seasons are needed."),
      hr(),
      numericInput(ns("new_mean"), "Expected mean demand in the future (empty = mean of the data)", value = NA),
      fc_common_ui(ns, horizon_default = NA,
                   horizon_label = "Number of future periods (empty = one season)")
    ),
    mainPanel(
      fc_results_ui(
        ns,
        extra = tagList(
          h4("Seasonal factors"),
          div(style = "overflow-x: auto;", tableOutput(ns("factor_table"))),
          plotOutput(ns("factor_plot"), height = "300px"),
          p(class = "text-muted", "A factor of 1.25 means that demand in this period is 25% above the average, 0.75 means 25% below it."),
          h4("Seasonal pattern"),
          plotOutput(ns("season_plot"), height = "340px"),
          h4("Deseasonalized series"),
          plotOutput(ns("deseason_plot"), height = "340px"),
          p(class = "text-muted", "After division by the seasonal factors the series should stay close to its mean. If it goes up or down, there is a trend and Seasonal Decomposition or Winters' Method is more suitable.")
        ),
        method = tagList(
          p("1. Compute the mean \\(\\bar{D}\\) of all observations (complete seasons)."),
          p("2. Divide every observation by the mean: \\(D_t / \\bar{D}\\)."),
          p("3. Average the ratios of like periods in each season to get",
            "\\(c_1, \\dots, c_N\\), with \\(\\sum_{i=1}^{N} c_i = N\\)."),
          p("Forecast for a period in position i of the season: \\(F = \\bar{D}\\, c_i\\).",
            "Deseasonalized series: \\(D_t / c_i\\)."),
          p("Errors are measured on the same data that was used to compute the",
            "factors, so they show how well the method fits past data.")
        ))
    )
  )
}

# Server -----------------------------------------------------------------------
seasonal_factors_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    series <- fc_data_server(input, output, session)

    res <- reactive({
      s <- series()
      D <- s$values
      n <- length(D)
      from <- fc_from(input$from, n)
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
        N, 2 * N, n)))

      sf <- fc_seasonal_factors(D, N)
      validate(need(abs(sf$mean) > 1e-9, "The mean of the series is 0, so seasonal factors cannot be computed."))
      if (n > sf$m * N) notes <- c(notes, sprintf(
        "Only the %d complete seasons (periods 1 to %d) were used to compute the factors.",
        sf$m, sf$m * N))

      future_mean <- sf$mean
      if (!is.null(input$new_mean) && !is.na(input$new_mean)) {
        future_mean <- input$new_mean
        notes <- c(notes, sprintf("Future forecasts use the expected mean %s instead of the mean of the data (%s).",
                                  fc_fmt(future_mean), fc_fmt(sf$mean)))
      }

      h <- fc_horizon(input$h, N)
      pos <- fc_season_position(seq_len(n + h), N)
      c_t <- sf$factors[pos]
      list(label = sprintf("Seasonal factors (N = %d)", N), series_name = s$name,
           D = D, F = sf$mean * c_t[seq_len(n)], future = future_mean * c_t[n + seq_len(h)], from = from,
           extra = data.frame("Position in season" = as.integer(pos),
                              "Seasonal factor (c)" = c_t,
                              "Deseasonalized (D / c)" = c(ifelse(c_t[seq_len(n)] == 0, NA, D / c_t[seq_len(n)]), rep(NA, h)),
                              check.names = FALSE),
           notes = notes, warnings = warnings, search = search, sf = sf, future_mean = future_mean,
           ts_limit = input$ts_limit)
    })

    output$factor_table <- renderTable({
      r <- res()
      sf <- r$sf
      tab <- data.frame("Period of season" = as.character(seq_len(sf$N)), check.names = FALSE)
      for (j in seq_len(sf$m)) tab[[paste("Season", j, "(D / mean)")]] <- sf$ratios[, j]
      tab[["Seasonal factor c"]] <- sf$factors
      tab[["Forecast (mean x c)"]] <- r$future_mean * sf$factors
      total <- as.list(rep(NA, ncol(tab)))
      names(total) <- names(tab)
      total[[1]] <- "Sum"
      total[["Seasonal factor c"]] <- sum(sf$factors)
      rbind(tab, as.data.frame(total, check.names = FALSE))
    }, digits = 4, na = "")

    output$factor_plot <- renderPlot(execOnResize = TRUE, {
      sf <- res()$sf
      fc_bars(sf$factors, seq_len(sf$N), xlab = "Period of season", ylab = "Seasonal factor c",
              main = sprintf("Seasonal factors (mean = %s)", fc_fmt(sf$mean, 3)),
              hline = 1, digits = if (sf$N <= 12) 3,
              col = ifelse(sf$factors >= 1, "#2C7BB6", "#9DB4CF"),
              legend = list(legend = c("Above average", "Below average", "Average (c = 1)"),
                            col = c("#2C7BB6", "#9DB4CF", "#3B3B3B"), pch = c(15, 15, NA),
                            pt.cex = 1.6, lty = c(NA, NA, 2), lwd = 2))
    })

    output$season_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      fc_plot_seasons(r$D, r$sf$N, r$series_name)
    })

    output$deseason_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      n <- length(r$D)
      y <- r$extra[["Deseasonalized (D / c)"]][seq_len(n)]
      fc_canvas(c(1, n), c(r$D, y), "Period", r$series_name, "Original and deseasonalized series",
                legend = list(legend = c("Original D", "Deseasonalized D / c", "Mean"),
                              col = fc_col[c("light", "blue", "dark")], lty = c(1, 1, 2), lwd = 2.5))
      lines(seq_len(n), r$D, type = "o", pch = 19, cex = 0.8, lwd = 1.5, col = fc_col[["light"]])
      lines(seq_len(n), y, type = "o", pch = 17, lwd = 2.2, col = fc_col[["blue"]])
      abline(h = r$sf$mean, lty = 2, lwd = 2, col = fc_col[["dark"]])
    })

    fc_results_server(output, session, res, "seasonal_factors")
  })
}
