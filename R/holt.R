# =============================================================================
# Holt's Method (double exponential smoothing)   (Forecasting > Trend series)
# Nahmias & Olsen Section 2.8; lecture slides 47-50
#   S_t = alpha * D_t + (1 - alpha) * (S_{t-1} + G_{t-1})      (intercept / level)
#   G_t = beta * (S_t - S_{t-1}) + (1 - beta) * G_{t-1}         (slope / trend)
#   F_{t, t+tau} = S_t + tau * G_t   ->  one-step-ahead F_t = S_{t-1} + G_{t-1}
# =============================================================================

# Computation (no Shiny) --------------------------------------------------------
fc_holt <- function(D, alpha, beta, S0, G0, h = 1) {
  n <- length(D)
  S <- numeric(n)
  G <- numeric(n)
  F <- numeric(n)
  S_prev <- S0
  G_prev <- G0
  for (t in seq_len(n)) {
    F[t] <- S_prev + G_prev
    S[t] <- alpha * D[t] + (1 - alpha) * (S_prev + G_prev)
    G[t] <- beta * (S[t] - S_prev) + (1 - beta) * G_prev
    S_prev <- S[t]
    G_prev <- G[t]
  }
  list(S = S, G = G, F = F, future = S[n] + seq_len(h) * G[n])
}

# Grid search for alpha and beta: coarse grid (0.05) and then a fine grid
# (0.01) around the best coarse point.
fc_holt_search <- function(D, S0, G0, from, crit) {
  score <- function(a, b) fc_errors(D, fc_holt(D, a, b, S0, G0)$F, from)[[crit]]
  coarse <- seq(0.05, 1, by = 0.05)
  Z <- outer(coarse, coarse, Vectorize(score))
  if (all(is.na(Z))) stop("The errors cannot be measured in these periods.")
  best <- which(Z == min(Z, na.rm = TRUE), arr.ind = TRUE)[1, ]
  fine_values <- function(x) unique(round(pmin(1, pmax(0.01, x + seq(-0.05, 0.05, by = 0.01))), 2))
  fine <- expand.grid(alpha = fine_values(coarse[best[1]]), beta = fine_values(coarse[best[2]]))
  fine$value <- mapply(score, fine$alpha, fine$beta)
  fine <- fine[order(fine$value), ]
  list(alpha = fine$alpha[1], beta = fine$beta[1], coarse = coarse, Z = Z, fine = fine)
}

# UI ---------------------------------------------------------------------------
holt_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("Holt's Method"),
      fc_data_ui(ns, default_example = "Engine failures (Book Example 2.2)"),
      hr(),
      radioButtons(ns("mode"), "How should α and β be chosen?",
                   choices = c("I will enter α and β" = "manual",
                               "Find the best α and β" = "best")),
      conditionalPanel(
        "input.mode == 'manual'", ns = ns,
        numericInput(ns("alpha"), "α (smoothing constant for the level)",
                     value = 0.1, min = 0.01, max = 1, step = 0.05),
        numericInput(ns("beta"), "β (smoothing constant for the slope)",
                     value = 0.1, min = 0.01, max = 1, step = 0.05),
        helpText("Usually β ≤ α, which gives a more stable slope.")
      ),
      conditionalPanel(
        "input.mode == 'best'", ns = ns,
        fc_criterion_ui(ns),
        helpText("A 0.05 grid is searched first, then a 0.01 grid around the best point.")
      ),
      hr(),
      radioButtons(ns("init"), "Initial level S₀ and slope G₀",
                   choices = c("Fit a regression line" = "regression",
                               "Enter manually" = "manual")),
      conditionalPanel(
        "input.init == 'regression'", ns = ns,
        numericInput(ns("k"), "Regression baseline: first k periods (empty = first half of the data)",
                     value = NA, min = 2, step = 1)
      ),
      conditionalPanel(
        "input.init == 'manual'", ns = ns,
        numericInput(ns("S0"), "Initial level (intercept) S₀", value = 200),
        numericInput(ns("G0"), "Initial slope G₀", value = 10)
      ),
      hr(),
      fc_common_ui(ns, horizon_default = 4)
    ),
    mainPanel(
      fc_results_ui(
        ns,
        extra = tagList(
          h4("Initial values"),
          tableOutput(ns("init_table")),
          uiOutput(ns("init_ui")),
          h4("Level and slope"),
          plotOutput(ns("level_plot"), height = "320px"),
          plotOutput(ns("slope_plot"), height = "280px")
        ),
        method = tagList(
          p("Two smoothing equations, one for the level (intercept) and one for the slope:"),
          p("$$S_t = \\alpha D_t + (1-\\alpha)(S_{t-1} + G_{t-1})$$"),
          p("$$G_t = \\beta (S_t - S_{t-1}) + (1-\\beta) G_{t-1}$$"),
          p("The \\(\\tau\\)-step-ahead forecast made in period t is",
            "\\(F_{t,t+\\tau} = S_t + \\tau G_t\\); the one-step-ahead forecast for",
            "period t is \\(F_t = S_{t-1} + G_{t-1}\\)."),
          p("Regression initial values: a line \\(D_t = a + b\\,t\\) is fitted to the first",
            "k periods by least squares; \\(S_0 = a\\) and \\(G_0 = b\\)."),
          p("Engine failures with α = β = 0.1, S₀ = 200, G₀ = 10: the errors here compare",
            "\\(D_t\\) with the forecast made one period earlier, as in the textbook",
            "(MAD = 46.4 for periods 4 to 8). The table on slide 50 compares \\(D_t\\) with",
            "\\(S_t + G_t\\) from the same row, which is the forecast for period t + 1; this is",
            "why it shows MAD = 39.3.")
        ))
    )
  )
}

# Server -----------------------------------------------------------------------
holt_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    series <- fc_data_server(input, output, session, min_n = 1)

    res <- reactive({
      s <- series()
      D <- s$values
      n <- length(D)
      h <- fc_horizon(input$h, 4)
      from <- fc_from(input$from, n)
      notes <- s$notes
      search <- NULL
      reg <- NULL

      # Initial values
      if (identical(input$init, "regression")) {
        reg <- fc_initial_regression(D, input$k)
        S0 <- reg$a
        G0 <- reg$b
        init_src <- sprintf("Regression on periods 1 to %d", reg$k)
      } else {
        validate(need(is.numeric(input$S0) && is.finite(input$S0) &&
                        is.numeric(input$G0) && is.finite(input$G0), "Please enter S0 and G0."))
        S0 <- input$S0
        G0 <- input$G0
        init_src <- "Entered manually"
      }

      # Smoothing constants
      if (identical(input$mode, "best")) {
        crit <- input$crit
        sr <- tryCatch(fc_holt_search(D, S0, G0, from, crit),
                       error = function(e) validate(need(FALSE, conditionMessage(e))))
        alpha <- sr$alpha
        beta <- sr$beta
        top <- head(sr$fine, 10)
        names(top) <- c("α", "β", crit)
        notes <- c(notes, sprintf("Best α = %.2f, β = %.2f (minimum %s).", alpha, beta, crit))
        search <- list(
          title = sprintf("Search for the best α and β (criterion: %s)", crit),
          caption = paste("Darker cells have a smaller error on the 0.05 grid;",
                          "the orange dot is the best point. The 10 best points of the fine grid:"),
          plot = function() fc_plot_search_map(sr$coarse, sr$Z, alpha, beta,
                                               sprintf("%s for each (alpha, beta)", crit)),
          table = top
        )
      } else {
        alpha <- input$alpha
        beta <- input$beta
        ok <- function(x) is.numeric(x) && is.finite(x) && x > 0 && x <= 1
        validate(need(ok(alpha) && ok(beta), "α and β must be greater than 0 and at most 1."))
      }

      fit <- fc_holt(D, alpha, beta, S0, G0, h)
      list(label = sprintf("Holt (α = %.2f, β = %.2f)", alpha, beta),
           series_name = s$name, D = D, F = fit$F, future = fit$future, from = from,
           extra = data.frame("Level (S)" = c(fit$S, rep(NA, h)),
                              "Slope (G)" = c(fit$G, rep(NA, h)), check.names = FALSE),
           notes = notes, warnings = s$warnings, search = search, reg = reg, fit = fit, S0 = S0, G0 = G0,
           init = data.frame(Source = init_src, "S0 (level)" = S0, "G0 (slope)" = G0,
                             check.names = FALSE),
           ts_limit = input$ts_limit)
    })

    output$init_table <- renderTable(res()$init, digits = 3)

    output$init_ui <- renderUI({
      req(res()$reg)
      plotOutput(session$ns("init_plot"), height = "320px")
    })
    output$init_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      req(r$reg)
      fc_plot_initial(r$D, r$reg, r$series_name)
    })

    # Level S_t with the trend line S_n + tau G_n that gives the future forecasts
    output$level_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      n <- length(r$D)
      h <- length(r$future)
      fc_canvas(c(0, n + h), c(r$D, r$S0, r$fit$S, r$future), "Period", r$series_name,
                "Level S and the line used for future forecasts",
                legend = list(legend = c("Actual", "Level S", "Forecast line"), col = fc_col[c("dark", "blue", "orange")],
                              pch = c(19, NA, NA), lty = c(NA, 1, 2), lwd = 2.5))
      points(seq_len(n), r$D, pch = 19, col = fc_col[["dark"]])
      lines(0:n, c(r$S0, r$fit$S), lwd = 2.5, col = fc_col[["blue"]])
      lines(n + 0:h, c(r$fit$S[n], r$future), lwd = 2.5, lty = 2, col = fc_col[["orange"]])
    })

    output$slope_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      n <- length(r$D)
      fc_canvas(c(0, n), c(r$G0, r$fit$G), "Period", "Slope per period", "Slope G by period (period 0 = initial slope)")
      lines(0:n, c(r$G0, r$fit$G), type = "o", pch = 19, lwd = 2, col = fc_col[["green"]])
      if (min(r$G0, r$fit$G) < 0 && max(r$G0, r$fit$G) > 0) abline(h = 0, col = "grey50")
    })

    fc_results_server(output, session, res, "holt")
  })
}
