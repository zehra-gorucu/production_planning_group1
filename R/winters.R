# =============================================================================
# Winters' Method (triple exponential smoothing)   (Forecasting > Seasonal series)
# Nahmias & Olsen Section 2.9 (Example 2.8); worksheet problem 9
#   S_t = alpha * (D_t / c_{t-N}) + (1 - alpha) * (S_{t-1} + G_{t-1})
#   G_t = beta  * (S_t - S_{t-1}) + (1 - beta) * G_{t-1}
#   c_t = gamma * (D_t / S_t) + (1 - gamma) * c_{t-N}
#   F_{t, t+tau} = (S_t + tau * G_t) * c_{t+tau-N}
# The data must start with the first period of a season.
# =============================================================================

# Computation (no Shiny) --------------------------------------------------------

# Initial values by regression: the first seasons are deseasonalized with
# seasonal indices from centered moving averages and a trend line is fitted.
# Level and slope are the values of the line at the last initialization period.
fc_winters_initial <- function(D, N, seasons = 2) {
  N <- as.integer(N)
  k <- min(floor(length(D) / N), max(2L, as.integer(seasons))) * N
  if (k < 2 * N) stop("At least two complete seasons are needed for the initial values.")
  fit <- fc_seasonal_decomposition(D[seq_len(k)], N, "multiplicative")
  line <- fit$regression
  list(period = k, level = line$a + line$b * k, trend = line$b,
       seasonal = fit$factors, regression = line)
}

# Winters's own initialization (Example 2.8).
#   V_i = mean of season i,  G0 = (V_m - V_1) / ((m - 1) N),
#   S0  = V_m + G0 (N - 1) / 2   (the line through the V's at the last
#                                 initialization period),
#   c_t = D_t / (V_i - ((N + 1) / 2 - j) G0) for period j of season i,
#   averaged over like periods and normed to add up to N.
fc_winters_initial_book <- function(D, N, seasons = 2) {
  N <- as.integer(N)
  m <- min(floor(length(D) / N), max(2L, as.integer(seasons)))
  if (m < 2) stop("At least two complete seasons are needed for the initial values.")
  k <- m * N
  M <- matrix(D[seq_len(k)], nrow = N)          # rows: period j, columns: season i
  V <- colMeans(M)
  G0 <- (V[m] - V[1]) / ((m - 1) * N)
  S0 <- V[m] + G0 * (N - 1) / 2
  line <- outer(seq_len(N), seq_len(m), function(j, i) V[i] - ((N + 1) / 2 - j) * G0)
  if (any(line <= 0)) stop("The line through the season averages is not positive. Please use another option for the initial values.")
  c0 <- rowMeans(M / line)
  list(period = k, level = S0, trend = G0, seasonal = c0 * N / sum(c0), season_means = V,
       regression = list(a = S0 - G0 * k, b = G0))
}

# Winters' method from period initial$period + 1 on. norm: when the last N
# seasonal factors are normed to add up to N:
#   "needed" - only if their sum is more than 1% away from N (Example 2.8)
#   "always" - after every update,  "never" - not at all
fc_winters <- function(D, N, alpha, beta, gamma, initial, h = 1,
                       norm = c("always", "needed", "never")) {
  norm <- match.arg(norm)
  D <- as.numeric(D)
  N <- as.integer(N)
  n <- length(D)
  k <- as.integer(initial$period)
  if (k > n) stop("The initial values need more observations than the series has.")
  if (length(initial$seasonal) != N) stop("Exactly N initial seasonal factors are needed.")
  if (any(initial$seasonal <= 0)) stop("The initial seasonal factors must be positive.")
  if (any(D <= 0)) stop("Winters' method needs positive observations, because it divides by the seasonal factors.")

  position <- ((seq_len(n) - 1L) %% N) + 1L
  S <- G <- c_t <- F <- rep(NA_real_, n)
  S_prev <- initial$level
  G_prev <- initial$trend
  factors <- as.numeric(initial$seasonal)       # latest factor for each position

  # If the initial values use all periods, only future forecasts are computed
  for (t in k + seq_len(n - k)) {
    i <- position[t]
    F[t] <- (S_prev + G_prev) * factors[i]
    S[t] <- alpha * (D[t] / factors[i]) + (1 - alpha) * (S_prev + G_prev)
    G[t] <- beta * (S[t] - S_prev) + (1 - beta) * G_prev
    if (S[t] <= 0) stop("The level became zero or negative. Please use other smoothing constants or initial values.")
    factors[i] <- gamma * (D[t] / S[t]) + (1 - gamma) * factors[i]
    total <- sum(factors)
    if (norm == "always" || (norm == "needed" && abs(total - N) > 0.01 * N)) factors <- factors * N / total
    c_t[t] <- factors[i]
    S_prev <- S[t]
    G_prev <- G[t]
  }

  tau <- seq_len(h)
  future_position <- ((n + tau - 1L) %% N) + 1L
  list(level = S, trend = G, seasonal = c_t, F = F,
       future = (S_prev + tau * G_prev) * factors[future_position],
       latest_seasonal = factors, start = k + 1L, initial = initial)
}

# Grid search: 0.1 steps first, then 0.02 steps around the best point.
fc_winters_search <- function(D, N, initial, from, criterion, norm = "always") {
  score <- function(alpha, beta, gamma) {
    value <- tryCatch(
      fc_errors(D, fc_winters(D, N, alpha, beta, gamma, initial, norm = norm)$F, from)[[criterion]],
      error = function(e) NA_real_)
    if (is.finite(value)) value else Inf
  }
  coarse_values <- seq(0.1, 1, by = 0.1)
  coarse <- expand.grid(alpha = coarse_values, beta = coarse_values, gamma = coarse_values)
  coarse$value <- mapply(score, coarse$alpha, coarse$beta, coarse$gamma)
  if (!any(is.finite(coarse$value))) stop("The errors cannot be measured in these periods.")
  top <- coarse[which.min(coarse$value), ]

  fine_values <- function(x) unique(round(pmin(1, pmax(0.01, x + seq(-0.1, 0.1, by = 0.02))), 2))
  fine <- expand.grid(alpha = fine_values(top$alpha), beta = fine_values(top$beta), gamma = fine_values(top$gamma))
  fine$value <- mapply(score, fine$alpha, fine$beta, fine$gamma)
  fine <- fine[order(fine$value), ]
  # Smallest error over gamma for each (alpha, beta), for the heat map
  Z <- apply(array(coarse$value, rep(length(coarse_values), 3)), c(1, 2), min)
  Z[!is.finite(Z)] <- NA
  list(alpha = fine$alpha[1], beta = fine$beta[1], gamma = fine$gamma[1],
       values = coarse_values, Z = Z, fine = fine)
}

# UI ---------------------------------------------------------------------------

winters_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("Winters' Method"),
      fc_data_ui(ns, default_example = "Turner Industries quarterly sales (Slides)"),
      hr(),
      radioButtons(
        ns("season_mode"), "How should the season length N be chosen?",
        choices = c("I will enter N" = "manual",
                    "Suggest N from the autocorrelations" = "best")
      ),
      conditionalPanel(
        "input.season_mode == 'manual'", ns = ns,
        numericInput(ns("N"), "Season length N", value = 4, min = 2, step = 1)
      ),
      helpText("The first observation must be the first period of a season."),
      hr(),
      radioButtons(
        ns("parameter_mode"), "How should α, β and γ be chosen?",
        choices = c("I will enter them" = "manual", "Find the best values" = "best")
      ),
      conditionalPanel(
        "input.parameter_mode == 'manual'", ns = ns,
        numericInput(ns("alpha"), "α (level)", value = 0.2, min = 0.01, max = 1, step = 0.05),
        numericInput(ns("beta"), "β (slope)", value = 0.1, min = 0.01, max = 1, step = 0.05),
        numericInput(ns("gamma"), "γ (seasonal factors)", value = 0.1, min = 0.01, max = 1, step = 0.05),
        helpText("Values between 0.1 and 0.2 give stable forecasts.")
      ),
      conditionalPanel(
        "input.parameter_mode == 'best'", ns = ns,
        fc_criterion_ui(ns),
        helpText("A 0.10 grid is searched first, followed by a 0.02 grid around the best point.")
      ),
      hr(),
      radioButtons(
        ns("init"), "Initial level S₀, slope G₀ and seasonal factors",
        choices = c("Fit a regression line to the deseasonalized first seasons" = "regression",
                    "Winters's procedure with season averages V₁, V₂ (Book Example 2.8)" = "book",
                    "Enter S₀ and G₀ manually" = "manual")
      ),
      conditionalPanel(
        "input.init == 'manual'", ns = ns,
        numericInput(ns("S0"), "Initial level S₀ (just before period 1)", value = 125),
        numericInput(ns("G0"), "Initial slope G₀", value = 2.3),
        textInput(ns("c0"), "Initial seasonal factors, first period of the season first", value = ""),
        helpText("Example for N = 4: 0.80, 1.20, 1.40, 0.60. If this box is empty, the factors",
                 "are computed from the first seasons of the data.")
      ),
      numericInput(ns("init_seasons"), "Complete seasons used for the initial values",
                   value = 2, min = 2, step = 1),
      radioButtons(
        ns("norm"), "Norm the seasonal factors to add up to N",
        choices = c("If their sum is more than 1% away from N (as in Book Example 2.8)" = "needed",
                    "After every update" = "always", "Never" = "never")
      ),
      hr(),
      fc_common_ui(ns, horizon_default = NA,
                   horizon_label = "Number of future periods (empty = one season)")
    ),
    mainPanel(
      fc_results_ui(
        ns,
        extra = tagList(
          h4("Initial values"),
          tableOutput(ns("init_table")),
          uiOutput(ns("init_ui")),
          h4("Level, slope and seasonal factors"),
          plotOutput(ns("level_plot"), height = "340px"),
          plotOutput(ns("slope_plot"), height = "280px"),
          plotOutput(ns("seasonal_plot"), height = "320px"),
          tableOutput(ns("init_seasonal_table"))
        ),
        method = tagList(
          p("Winters' method updates the level S, the slope G and one seasonal factor c for",
            "each period of the season. The model is \\(D_t = (\\mu + G_t)\\,c_t + \\epsilon_t\\)."),
          p("$$S_t = \\alpha (D_t/c_{t-N}) + (1-\\alpha)(S_{t-1}+G_{t-1})$$"),
          p("$$G_t = \\beta (S_t-S_{t-1}) + (1-\\beta)G_{t-1}$$"),
          p("$$c_t = \\gamma (D_t/S_t) + (1-\\gamma)c_{t-N}$$"),
          p("$$F_{t,t+\\tau} = (S_t+\\tau G_t)\\,c_{t+\\tau-N}$$"),
          p("Regression and Winters's procedure use the first seasons for the initial values;",
            "the forecasts and errors start in the next period. With manual values the method",
            "starts at period 1."),
          p("The N latest seasonal factors should add up to N. The textbook norms them only",
            "when the sum is not close to N.")
        )
      )
    )
  )
}

# Server -----------------------------------------------------------------------

winters_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    series <- fc_data_server(input, output, session, min_n = 1)

    res <- reactive({
      s <- series()
      D <- s$values
      n <- length(D)
      notes <- s$notes
      warnings <- s$warnings
      search <- NULL

      if (identical(input$season_mode, "best")) {
        suggestion <- tryCatch(fc_suggest_season_length(D),
                               error = function(e) validate(need(FALSE, conditionMessage(e))))
        N <- suggestion$N
        found <- fc_season_search(suggestion)
        notes <- c(notes, found$note)
        warnings <- c(warnings, found$warning)
        season_search <- found$search
      } else {
        N <- fc_whole(input$N, "The season length N", 2)
        season_search <- NULL
      }
      validate(need(all(D > 0), "Winters' method needs positive observations, because it divides by the seasonal factors."))

      # Initial values
      m <- fc_whole(input$init_seasons, "The number of seasons used for the initial values", 2)
      manual <- identical(input$init, "manual")
      c0 <- if (manual) fc_parse_list(input$c0) else numeric(0)
      from_data <- !manual || length(c0) == 0
      if (from_data) {
        needed <- m * N + if (!manual && identical(input$parameter_mode, "best")) 1 else 0
        validate(need(n >= needed, sprintf(
          "%d complete seasons%s are needed (at least %d observations); the series has %d.",
          m, if (needed == m * N) "" else " and one more observation", needed, n)))
      }
      initial <- if (from_data) tryCatch(
        if (identical(input$init, "book")) fc_winters_initial_book(D, N, m) else fc_winters_initial(D, N, m),
        error = function(e) validate(need(FALSE, conditionMessage(e)))
      )
      if (manual) {
        validate(
          need(is.numeric(input$S0) && is.finite(input$S0) && is.numeric(input$G0) && is.finite(input$G0),
               "Please enter S0 and G0."),
          need(from_data || (length(c0) == N && !anyNA(c0) && all(c0 > 0)), sprintf(
            "Please enter %d positive seasonal factors (one for each period of the season), or leave the box empty.", N))
        )
        if (from_data) {
          c0 <- initial$seasonal
          notes <- c(notes, sprintf("The initial seasonal factors were computed from periods 1 to %d.", m * N))
        } else if (abs(sum(c0) - N) > 0.01 * N) {
          warnings <- c(warnings, sprintf("The initial seasonal factors add up to %s instead of %d.", format(sum(c0)), N))
        }
        initial <- list(period = 0L, level = input$S0, trend = input$G0, seasonal = c0)
        init_source <- "Entered manually"
      } else if (identical(input$init, "book")) {
        init_source <- sprintf("Season averages V = %s", paste(fc_fmt(initial$season_means, 2), collapse = "; "))
      } else {
        init_source <- paste("Regression on the deseasonalized data:", fc_line_text(initial$regression, 3))
      }

      h <- fc_horizon(input$h, N)
      from <- fc_from(input$from, n)
      norm <- if (is.null(input$norm)) "needed" else input$norm
      if (identical(input$parameter_mode, "best")) {
        criterion <- input$crit
        sr <- tryCatch(
          fc_winters_search(D, N, initial, from, criterion, norm),
          error = function(e) validate(need(FALSE, conditionMessage(e)))
        )
        alpha <- sr$alpha
        beta <- sr$beta
        gamma <- sr$gamma
        top <- head(sr$fine[is.finite(sr$fine$value), ], 10)
        names(top) <- c("α", "β", "γ", criterion)
        notes <- c(notes, sprintf(
          "Best α = %.2f, β = %.2f, γ = %.2f (minimum %s).", alpha, beta, gamma, criterion))
        search <- list(
          title = sprintf("Search for α, β and γ (criterion: %s)", criterion),
          caption = paste("Each cell shows the smallest error over γ on the 0.10 grid; darker cells have a",
                          "smaller error. The orange dot is the best point. The 10 best points of the fine grid:"),
          plot = function() fc_plot_search_map(sr$values, sr$Z, alpha, beta,
                                               sprintf("Smallest %s over gamma for each (alpha, beta)", criterion)),
          table = top
        )
      } else {
        alpha <- input$alpha
        beta <- input$beta
        gamma <- input$gamma
        ok <- function(x) is.numeric(x) && is.finite(x) && x > 0 && x <= 1
        validate(need(ok(alpha) && ok(beta) && ok(gamma),
                      "α, β and γ must be greater than 0 and at most 1."))
        search <- season_search
      }

      fit <- tryCatch(
        fc_winters(D, N, alpha, beta, gamma, initial, h, norm),
        error = function(e) validate(need(FALSE, conditionMessage(e)))
      )
      if (initial$period == n) {
        notes <- c(notes, "All periods are used for the initial values. The future forecasts are computed from them; MAD, MSE and MAPE need at least one more observation.")
      } else if (initial$period > 0) {
        notes <- c(notes, sprintf(
          "Periods 1 to %d are used for the initial values, so the forecasts and errors start at period %d.",
          initial$period, fit$start))
      }

      extra <- data.frame(
        "Position in season" = ((seq_len(n + h) - 1L) %% N) + 1L,
        "Level (S)" = c(fit$level, rep(NA, h)),
        "Slope (G)" = c(fit$trend, rep(NA, h)),
        factor = c(fit$seasonal, fit$latest_seasonal[((n + seq_len(h) - 1L) %% N) + 1L]),
        check.names = FALSE
      )
      names(extra)[4] <- "Seasonal factor (c)"

      list(
        label = sprintf("Winters (N = %d, α = %.2f, β = %.2f, γ = %.2f)", N, alpha, beta, gamma),
        series_name = s$name, D = D, F = fit$F, future = fit$future,
        from = from, extra = extra, notes = notes, warnings = warnings, search = search,
        fit = fit, initial = initial, init_source = init_source, N = N, ts_limit = input$ts_limit
      )
    })

    output$init_table <- renderTable({
      r <- res()
      data.frame(
        Source = r$init_source,
        "Time of the initial values" = sprintf("end of period %d", r$initial$period),
        "S0 (level)" = r$initial$level,
        "G0 (slope)" = r$initial$trend,
        check.names = FALSE
      )
    }, digits = 4)

    output$init_seasonal_table <- renderTable({
      r <- res()
      tab <- data.frame(
        "Position in season" = as.character(seq_len(r$N)),
        "Initial seasonal factor" = r$initial$seasonal,
        "Latest seasonal factor" = r$fit$latest_seasonal,
        check.names = FALSE
      )
      rbind(tab, list("Sum", sum(r$initial$seasonal), sum(r$fit$latest_seasonal)))
    }, digits = 4)

    # The line that gives S0 and G0, as in Figure 2-11 of the textbook
    output$init_ui <- renderUI({
      req(res()$initial$period > 0)
      plotOutput(session$ns("init_plot"), height = "340px")
    })
    output$init_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      k <- r$initial$period
      req(k > 0)
      n <- length(r$D)
      line <- r$initial$regression
      V <- r$initial$season_means
      ends <- line$a + line$b * c(1, k)
      fc_canvas(c(1, n), c(r$D, ends), "Period", r$series_name,
                sprintf("Initial values at the end of period %d: S0 = %s, G0 = %s", k,
                        fc_fmt(r$initial$level), fc_fmt(r$initial$trend, 3)),
                legend = list(legend = c("Used for initial values", "Later data", if (is.null(V)) "Regression line" else "Line through V", "S0"),
                              col = fc_col[c("dark", "light", "orange", "orange")], pch = c(19, 19, NA, 18),
                              lty = c(NA, NA, 1, NA), lwd = 2.5, pt.cex = c(1, 1, 1, 1.8)))
      lines(seq_len(n), r$D, col = fc_col[["light"]])
      points(seq_len(n), r$D, pch = 19, col = ifelse(seq_len(n) <= k, fc_col[["dark"]], fc_col[["light"]]))
      segments(1, ends[1], k, ends[2], lwd = 2.5, col = fc_col[["orange"]])
      if (!is.null(V)) {
        at <- (seq_along(V) - 1) * r$N + (r$N + 1) / 2
        points(at, V, pch = 15, cex = 1.5, col = fc_col[["blue"]])
        text(at, V, paste0("V", seq_along(V)), pos = 3, col = fc_col[["blue"]], xpd = NA)
      }
      points(k, r$initial$level, pch = 18, cex = 2.4, col = fc_col[["orange"]])
    })

    output$level_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      n <- length(r$D)
      h <- length(r$future)
      k <- r$initial$period
      S <- c(r$initial$level, r$fit$level[k + seq_len(n - k)])
      G <- if (n > k) r$fit$trend[n] else r$initial$trend
      line <- S[length(S)] + 0:h * G
      fc_canvas(c(min(1, k), n + h), c(r$D, S, line, r$future), "Period", r$series_name,
                "Level S (deseasonalized series) and forecasts",
                legend = list(legend = c("Actual", "Level S", "S + slope", "Seasonal forecast"),
                              col = fc_col[c("dark", "blue", "green", "orange")], pch = c(19, NA, NA, 17),
                              lty = c(1, 1, 2, 2), lwd = 2.5))
      lines(seq_len(n), r$D, type = "o", pch = 19, cex = 0.8, lwd = 1.3, col = fc_col[["dark"]])
      lines(k:n, S, lwd = 2.8, col = fc_col[["blue"]])
      lines(n + 0:h, line, lwd = 2.5, lty = 2, col = fc_col[["green"]])
      lines(n + seq_len(h), r$future, type = "o", pch = 17, lwd = 2, lty = 2, col = fc_col[["orange"]])
    })

    output$slope_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      n <- length(r$D)
      k <- r$initial$period
      validate(need(n > k, "The slope is updated when there are observations after the initial periods."))
      G <- c(r$initial$trend, r$fit$trend[(k + 1):n])
      fc_canvas(c(k, n), G, "Period", "Slope per period", sprintf("Slope G by period (period %d = initial slope)", k))
      lines(k:n, G, type = "o", pch = 19, lwd = 2, col = fc_col[["green"]])
      if (min(G) < 0 && max(G) > 0) abline(h = 0, col = "grey50")
    })

    output$seasonal_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      fc_bars(cbind(r$initial$seasonal, r$fit$latest_seasonal), seq_len(r$N), xlab = "Position in season",
              ylab = "Seasonal factor c", main = "Initial and latest seasonal factors",
              col = c("#9DB4CF", "#2C7BB6"), hline = 1, digits = if (r$N <= 6) 3,
              legend = list(legend = c("Initial", "Latest", "Average (c = 1)"), col = c("#9DB4CF", "#2C7BB6", "#3B3B3B"),
                            pch = c(15, 15, NA), pt.cex = 1.6, lty = c(NA, NA, 2), lwd = 2))
    })

    fc_results_server(output, session, res, "winters")
  })
}
