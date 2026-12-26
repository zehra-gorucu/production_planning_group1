# =============================================================================
# Box-Jenkins models: AR, MA, ARMA and ARIMA      (Forecasting > Box-Jenkins)
# Nahmias & Olsen Section 2.10; lecture slides 76-91 and 102-104
#   AR(p):     D_t = a0 + a1 D_{t-1} + ... + ap D_{t-p} + eps_t
#   MA(q):     D_t = b0 - b1 eps_{t-1} - ... - bq eps_{t-q} + eps_t
#   ARMA(p,q): D_t = c + (AR terms) - (MA terms) + eps_t
#   ARIMA(p,d,q): ARMA(p,q) for the series differenced d times,
#                 U_t = D_t - D_{t-1} for d = 1
# The weights b are shown with negative signs, as in the course. R's arima()
# uses plus signs, so b = -(R's ma coefficient).
# The parameters are computed by R's arima() (maximum likelihood, Section 2.10).
# =============================================================================

# Computation (no Shiny) --------------------------------------------------------

# Difference d times / go back from forecasts of the differences to the series.
fc_bj_difference <- function(D, d) if (d > 0) diff(D, differences = d) else D

fc_bj_undo_difference <- function(U_future, D, d) {
  x <- U_future
  for (j in rev(seq_len(d))) {
    before <- fc_bj_difference(D, j - 1)
    x <- before[length(before)] + cumsum(x)
  }
  x
}

fc_bj_fit <- function(D, order, h = 1, constant = TRUE) {
  D <- as.numeric(D)
  p <- order[1]
  d <- order[2]
  q <- order[3]
  n <- length(D)
  U <- fc_bj_difference(D, d)
  if (length(U) < p + q + 5) stop("The series is too short for this model.")
  if (stats::sd(U) < 1e-9 * max(1, abs(mean(U)))) {
    stop(if (d > 0) "The differenced series is constant, so there is nothing left to model. Please use a smaller d."
         else "The series is constant, so a Box-Jenkins model is not needed.")
  }

  fit <- tryCatch(
    suppressWarnings(stats::arima(U, order = c(p, 0, q), include.mean = constant, method = "ML")),
    error = function(e) stop("R could not compute the parameters. Please try another order (for a series with trend, use d = 1).")
  )
  coefs <- stats::coef(fit)
  se <- sqrt(pmax(0, diag(as.matrix(stats::vcov(fit)))))
  a <- coefs[seq_len(p)]
  b <- -coefs[p + seq_len(q)]                      # course sign: - b eps
  mu <- if (constant) coefs[[length(coefs)]] else 0
  const <- mu * (1 - sum(a))                       # a0, b0 or c in the equation

  residuals <- c(rep(NA_real_, d), as.numeric(fit$residuals))    # eps_t = D_t - F_t
  fitted <- D - residuals
  burn <- d + max(p, q)                            # no full history before this period
  if (burn > 0) fitted[seq_len(burn)] <- NA_real_
  U_future <- as.numeric(stats::predict(fit, n.ahead = h, se.fit = FALSE))

  names_ab <- c(if (p) paste0("a", seq_len(p)), if (q) paste0("b", seq_len(q)))
  coefficients <- data.frame(
    Parameter = c(names_ab, if (constant) c(if (d > 0) "Mean of the differenced series" else "Mean of the series", "Constant term")),
    Estimate = c(a, b, if (constant) c(mu, const)),
    "Standard error" = c(se[seq_len(p + q)], if (constant) c(se[length(se)], NA)),
    check.names = FALSE, row.names = NULL
  )
  list(order = c(p, d, q), a = as.numeric(a), b = as.numeric(b), mean = mu, const = const,
       constant = constant, U = U, fitted = fitted, residuals = residuals, burn = burn,
       U_future = U_future, future = fc_bj_undo_difference(U_future, D, d),
       coefficients = coefficients, converged = is.null(fit$code) || fit$code == 0)
}

# Model equation with the estimated numbers, course signs.
fc_bj_equation <- function(fit) {
  d <- fit$order[2]
  y <- if (d > 0) "U" else "D"
  num <- function(x) format(round(abs(x), 4), nsmall = 2)
  term <- function(x, what) sprintf(" %s %s %s", if (x < 0) "-" else "+", num(x), what)
  right <- c(if (fit$constant) paste0(if (fit$const < 0) "-", num(fit$const)),
             mapply(function(x, i) term(x, sprintf("%s(t-%d)", y, i)), fit$a, seq_along(fit$a)),
             mapply(function(x, i) term(-x, sprintf("\u03b5(t-%d)", i)), fit$b, seq_along(fit$b)))
  right <- sub("^ - ", "-", sub("^ [+] ", "", paste(unlist(right), collapse = "")))
  text <- sprintf("%s(t) = %s%s\u03b5(t)", y, right, if (nzchar(right)) " + " else "")
  if (d == 1) text <- paste0(text, ",   where U(t) = D(t) - D(t-1)")
  if (d == 2) text <- paste0(text, ",   where U(t) = D(t) - 2 D(t-1) + D(t-2)")
  if (d > 2) text <- paste0(text, sprintf(",   where U(t) is the series differenced %d times", d))
  text
}

fc_bj_candidates <- function(family, max_p = 2, max_d = 2, max_q = 2) {
  grid <- switch(family,
    AR   = expand.grid(p = seq_len(max_p), d = 0L, q = 0L),
    MA   = expand.grid(p = 0L, d = 0L, q = seq_len(max_q)),
    ARMA = expand.grid(p = seq_len(max_p), d = 0L, q = seq_len(max_q)),
    expand.grid(p = 0:max_p, d = 0:max_d, q = 0:max_q)
  )
  grid[rowSums(grid) > 0, , drop = FALSE]
}

# Order search with the error measures of the course. All models are compared
# over the same periods. Among the models whose error is at most `tolerance`
# percent above the smallest one, the model with the fewest terms is chosen
# (parsimony: as few terms as possible, slide 84).
fc_bj_search <- function(D, family, max_p, max_d, max_q, criterion, from = 1,
                         constant = TRUE, tolerance = 2) {
  candidates <- fc_bj_candidates(family, max_p, max_d, max_q)
  start <- max(from, max(candidates$d) + max(candidates$p, candidates$q) + 1)
  if (start > length(D)) stop("The series is too short for this search.")
  rows <- lapply(seq_len(nrow(candidates)), function(i) {
    order <- as.integer(candidates[i, ])
    fit <- tryCatch(fc_bj_fit(D, order, 1, constant), error = function(e) NULL)
    if (is.null(fit)) return(NULL)
    e <- fc_errors(D, fit$fitted, start)
    data.frame(p = order[1], d = order[2], q = order[3], MAD = e$MAD, MSE = e$MSE, MAPE = e$MAPE)
  })
  table <- do.call(rbind, rows)
  table <- table[is.finite(table[[criterion]]), , drop = FALSE]
  if (is.null(table) || nrow(table) == 0) stop("No model could be fitted. Please check the data.")
  table <- table[order(table[[criterion]]), ]
  close <- table[table[[criterion]] <= table[[criterion]][1] * (1 + tolerance / 100), ]
  best <- close[order(close$p + close$q, close$d, close[[criterion]])[1], ]
  list(order = as.integer(best[1:3]), table = table, start = start,
       chosen = which(table$p == best$p & table$d == best$d & table$q == best$q))
}

fc_bj_order_label <- function(order, family = "ARIMA") {
  switch(family,
    AR   = sprintf("AR(%d)", order[1]),
    MA   = sprintf("MA(%d)", order[3]),
    ARMA = sprintf("ARMA(%d,%d)", order[1], order[3]),
    sprintf("ARIMA(%d,%d,%d)", order[1], order[2], order[3])
  )
}

# ACF or PACF bars with the limits +-2/sqrt(n) of slide 104.
fc_plot_acf <- function(y, type = c("ACF", "PACF"), of) {
  type <- match.arg(type)
  y <- y[is.finite(y)]
  n <- length(y)
  lags <- min(20, n - 1)
  r <- if (type == "ACF") fc_acf(y, lags) else as.numeric(stats::pacf(y, lag.max = lags, plot = FALSE)$acf)
  limit <- 2 / sqrt(n)
  fc_canvas(c(0.5, lags + 0.5), c(r, 0, -limit, limit), "Lag k", if (type == "ACF") "Autocorrelation" else "Partial autocorr.",
            sprintf("%s of %s", type, of))
  rect(seq_len(lags) - 0.3, pmin(0, r), seq_len(lags) + 0.3, pmax(0, r), border = NA,
       col = ifelse(abs(r) > limit, "#D95F02", "#9DB4CF"))
  abline(h = 0, col = "grey50")
  abline(h = c(-limit, limit), lty = 2, lwd = 1.8, col = "#3B3B3B")
  invisible(r)
}

# UI ---------------------------------------------------------------------------

box_jenkins_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("Box-Jenkins: AR, MA, ARMA and ARIMA"),
      fc_data_ui(ns, default_example = "Mutual Savings Bank balance, 60 months (Slide 88)"),
      hr(),
      radioButtons(
        ns("family"), "Model",
        choices = c("AR(p)" = "AR", "MA(q)" = "MA",
                    "ARMA(p,q)" = "ARMA", "ARIMA(p,d,q)" = "ARIMA"),
        selected = "ARIMA"
      ),
      radioButtons(
        ns("mode"), "How should the order be chosen?",
        choices = c("I will enter the order" = "manual",
                    "Search for the best order" = "best")
      ),
      conditionalPanel(
        "input.mode == 'manual' && input.family != 'MA'", ns = ns,
        numericInput(ns("p"), "p: number of autoregressive (AR) terms", value = 1, min = 0, max = 5, step = 1)
      ),
      conditionalPanel(
        "input.mode == 'manual' && input.family == 'ARIMA'", ns = ns,
        numericInput(ns("d"), "d: order of differencing", value = 1, min = 0, max = 3, step = 1),
        helpText("d = 1 removes a linear trend, d = 2 a quadratic trend.")
      ),
      conditionalPanel(
        "input.mode == 'manual' && input.family != 'AR'", ns = ns,
        numericInput(ns("q"), "q: number of moving-average (MA) terms", value = 1, min = 0, max = 5, step = 1)
      ),
      conditionalPanel(
        "input.mode == 'best'", ns = ns,
        fc_criterion_ui(ns),
        conditionalPanel("input.family != 'MA'", ns = ns,
          numericInput(ns("max_p"), "Largest p", value = 2, min = 1, max = 4, step = 1)),
        conditionalPanel("input.family == 'ARIMA'", ns = ns,
          numericInput(ns("max_d"), "Largest d", value = 2, min = 0, max = 2, step = 1)),
        conditionalPanel("input.family != 'AR'", ns = ns,
          numericInput(ns("max_q"), "Largest q", value = 2, min = 1, max = 4, step = 1)),
        numericInput(ns("tolerance"), "Prefer fewer terms if the error is at most ...% larger", value = 2, min = 0, step = 1),
        helpText("In practice p, d and q are rarely larger than 2.")
      ),
      checkboxInput(ns("constant"), "Include the constant term (a0, b0 or c)", value = TRUE),
      hr(),
      fc_common_ui(ns, horizon_default = 6)
    ),
    mainPanel(
      fc_results_ui(
        ns,
        extra = tagList(
          h4("1. Is the series stationary?"),
          plotOutput(ns("series_plot"), height = "300px"),
          plotOutput(ns("diff_plot"), height = "300px"),
          p(class = "text-muted", "A Box-Jenkins model needs a stationary series: no trend or seasonality and a constant variance. If the original series has a trend, use its differences (d = 1)."),
          h4("2. Identification: ACF and PACF"),
          plotOutput(ns("acf_plot"), height = "560px"),
          tags$ul(class = "text-muted",
            tags$li("ACF falls very slowly: the series is not stationary, take differences."),
            tags$li("ACF dies out and PACF is cut off after lag p: AR(p)."),
            tags$li("ACF is cut off after lag q and PACF dies out: MA(q)."),
            tags$li("Both die out: ARMA(p,q)."),
            tags$li("Orange bars are outside the limits \u00b12/\u221an.")),
          h4("3. Parameter estimates"),
          verbatimTextOutput(ns("equation")),
          div(style = "overflow-x: auto;", tableOutput(ns("coefficients"))),
          h4("4. Residuals"),
          plotOutput(ns("residual_plot"), height = "560px"),
          uiOutput(ns("residual_text"))
        ),
        method = tagList(
          p("$$AR(p):\\; D_t = a_0 + a_1 D_{t-1} + \\dots + a_p D_{t-p} + \\epsilon_t$$"),
          p("$$MA(q):\\; D_t = b_0 - b_1 \\epsilon_{t-1} - \\dots - b_q \\epsilon_{t-q} + \\epsilon_t$$"),
          p("$$ARMA(1,1):\\; D_t = c + a_1 D_{t-1} - b_1 \\epsilon_{t-1} + \\epsilon_t$$"),
          p("ARIMA(p,d,q) is an ARMA(p,q) model for the series differenced d times;",
            "for d = 1 this is \\(U_t = D_t - D_{t-1}\\)."),
          p("Signs: the weights \\(b_1, \\dots, b_q\\) are shown with negative signs, as in the",
            "course. Some programs (also R) write the MA terms with plus signs; their",
            "coefficients have the opposite sign."),
          p("Constant term = mean x \\((1 - a_1 - \\dots - a_p)\\). Here \\(\\epsilon_t = D_t - F_t\\)."),
          p("The autocorrelation of lag k is",
            "\\(r_k = \\sum_{t=k+1}^{n}(D_t-\\bar{D})(D_{t-k}-\\bar{D}) \\,/\\, \\sum_{t=1}^{n}(D_t-\\bar{D})^2\\).",
            "The partial autocorrelation of lag k is the correlation between \\(D_t\\) and",
            "\\(D_{t-k}\\) that is left after the values between them are taken into account."),
          p("The parameters are computed by maximum likelihood with R. For forecasts more than",
            "one period ahead, unknown demands are replaced by their forecasts and unknown",
            "errors by zero."),
          p("Best order: all models up to the largest p, d and q are compared over the same",
            "periods. More terms always fit past data a little better, so the model with the",
            "fewest terms is chosen among those with nearly the smallest error (parsimony).")
        )
      )
    )
  )
}

# Server -----------------------------------------------------------------------

box_jenkins_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    series <- fc_data_server(input, output, session)

    res <- reactive({
      s <- series()
      D <- s$values
      n <- length(D)
      h <- fc_horizon(input$h, 6)
      from <- fc_from(input$from, n)
      notes <- s$notes
      warnings <- s$warnings
      search <- NULL
      constant <- isTRUE(input$constant)
      family <- input$family

      validate(need(n >= 10, "Box-Jenkins models need at least 10 observations here (72 or more are recommended)."))
      if (n < 72) warnings <- c(warnings, sprintf(
        "The series has %d observations. Box-Jenkins models are recommended when at least 72 data points are available, so use the results with care.", n))

      if (identical(input$mode, "best")) {
        crit <- input$crit
        max_p <- if (family == "MA") 0L else fc_whole(input$max_p, "The largest p", 1, 4)
        max_d <- if (family == "ARIMA") fc_whole(input$max_d, "The largest d", 0, 2) else 0L
        max_q <- if (family == "AR") 0L else fc_whole(input$max_q, "The largest q", 1, 4)
        tolerance <- if (is.null(input$tolerance) || is.na(input$tolerance)) 0 else max(0, input$tolerance)
        sr <- tryCatch(
          fc_bj_search(D, family, max_p, max_d, max_q, crit, from, constant, tolerance),
          error = function(e) validate(need(FALSE, conditionMessage(e)))
        )
        order <- sr$order
        from <- sr$start
        model_names <- sprintf("(%d,%d,%d)", sr$table$p, sr$table$d, sr$table$q)
        shown <- sort(unique(c(seq_len(min(10, nrow(sr$table))), sr$chosen)))
        notes <- c(notes, sprintf(
          "%s was chosen among %d models, compared over periods %d to %d. The smallest %s is %s, with (p,d,q) = %s; the chosen model has %s and is the one with the fewest terms within %s%% of it.",
          fc_bj_order_label(order, family), nrow(sr$table), sr$start, n, crit,
          fc_fmt(sr$table[[crit]][1], 3), model_names[1], fc_fmt(sr$table[[crit]][sr$chosen], 3), format(tolerance)))
        search <- list(
          title = sprintf("Search for the best order (criterion: %s)", crit),
          caption = "Models with the smallest errors. The orange model is chosen.",
          plot = function() fc_bars(sr$table[[crit]][shown], model_names[shown], xlab = "(p,d,q)", ylab = crit,
                                    main = paste(crit, "of the best models"), digits = 2,
                                    col = ifelse(shown == sr$chosen, "#D95F02", "#9DB4CF")),
          table = data.frame("(p,d,q)" = model_names, "AR and MA terms" = as.integer(sr$table$p + sr$table$q),
                             sr$table[c("MAD", "MSE", "MAPE")], check.names = FALSE)[shown, ]
        )
      } else {
        p <- if (family == "MA") 0L else fc_whole(input$p, "p", if (family == "ARIMA") 0 else 1, 5)
        d <- if (family == "ARIMA") fc_whole(input$d, "d", 0, 3) else 0L
        q <- if (family == "AR") 0L else fc_whole(input$q, "q", if (family == "ARIMA") 0 else 1, 5)
        order <- c(p, d, q)
        validate(need(sum(order) > 0, "At least one of p, d and q must be greater than zero."))
      }

      fit <- tryCatch(
        fc_bj_fit(D, order, h, constant),
        error = function(e) validate(need(FALSE, conditionMessage(e)))
      )
      if (!fit$converged) warnings <- c(warnings, "The parameter estimates may not be exact. Please try a model with fewer terms.")
      if (fit$burn >= from) notes <- c(notes, sprintf(
        "The first %d period(s) have no forecast, because the model needs earlier observations.", fit$burn))

      d <- order[2]
      extra <- data.frame(
        "Differenced series (U)" = if (d > 0) c(rep(NA, d), fit$U, fit$U_future) else NA_real_,
        residual = c(ifelse(is.na(fit$fitted), NA, fit$residuals), rep(NA, h)),
        check.names = FALSE
      )
      names(extra)[2] <- "Residual (\u03b5 = D - F)"
      if (d == 0) extra <- extra[2]

      list(
        label = fc_bj_order_label(order, family), series_name = s$name, D = D, F = fit$fitted,
        future = fit$future, from = from, extra = extra,
        notes = notes, warnings = warnings, search = search, bj = fit, ts_limit = input$ts_limit
      )
    })

    output$equation <- renderText(fc_bj_equation(res()$bj))
    output$coefficients <- renderTable(res()$bj$coefficients, digits = 4, na = "")

    draw_series <- function(y, first, main, ylab, col) {
      t <- first - 1 + seq_along(y)
      fc_canvas(c(1, max(t)), y, "Period", ylab, main,
                legend = list(legend = c("Series", "Mean"), col = c(col, fc_col[["orange"]]), lty = c(1, 2), lwd = 2))
      lines(t, y, type = "o", pch = 19, cex = 0.6, lwd = 1.8, col = col)
      abline(h = mean(y), lty = 2, lwd = 2, col = fc_col[["orange"]])
    }
    output$series_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      draw_series(r$D, 1, "Original series D", r$series_name, fc_col[["dark"]])
    })
    output$diff_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      d <- max(1, r$bj$order[2])
      draw_series(fc_bj_difference(r$D, d), d + 1,
                  if (d == 1) "First differences U(t) = D(t) - D(t-1)" else sprintf("Series differenced %d times", d),
                  "Change", fc_col[["blue"]])
    })

    output$acf_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      d <- max(1, r$bj$order[2])
      U <- fc_bj_difference(r$D, d)
      validate(need(stats::sd(U) > 0, "The differences are constant, so the autocorrelations cannot be computed."))
      old_par <- par(mfrow = c(2, 2))
      on.exit(par(old_par), add = TRUE)
      name <- if (d == 1) "the first differences" else sprintf("the series differenced %d times", d)
      fc_plot_acf(r$D, "ACF", "the original series")
      fc_plot_acf(r$D, "PACF", "the original series")
      fc_plot_acf(U, "ACF", name)
      fc_plot_acf(U, "PACF", name)
    })

    residuals_used <- function(r) r$bj$residuals[!is.na(r$bj$fitted)]
    output$residual_plot <- renderPlot(execOnResize = TRUE, {
      r <- res()
      e <- residuals_used(r)
      old_par <- par(mfrow = c(2, 2))
      on.exit(par(old_par), add = TRUE)
      t <- which(!is.na(r$bj$fitted))
      fc_canvas(range(t), c(e, 0), "Period", "Residual", "Residuals by period")
      abline(h = 0, lty = 2, lwd = 2, col = fc_col[["orange"]])
      lines(t, e, type = "o", pch = 19, cex = 0.6, lwd = 1.5, col = fc_col[["dark"]])
      fc_plot_acf(e, "ACF", "the residuals")
      classes <- graphics::hist(e, plot = FALSE)
      fc_canvas(range(classes$breaks), c(0, classes$counts), "Residual", "Number of periods", "Distribution of the residuals")
      rect(utils::head(classes$breaks, -1), 0, classes$breaks[-1], classes$counts, col = "#9DB4CF", border = "white")
      fc_canvas(range(r$bj$fitted, na.rm = TRUE), c(e, 0), "Forecast F", "Residual", "Residuals against forecasts")
      abline(h = 0, lty = 2, lwd = 2, col = fc_col[["orange"]])
      points(r$bj$fitted[t], e, pch = 19, cex = 0.8, col = fc_col[["blue"]])
    })
    output$residual_text <- renderUI({
      e <- residuals_used(res())
      lags <- min(20, length(e) - 1)
      out <- which(abs(fc_acf(e, lags)) > 2 / sqrt(length(e)))
      p(class = "text-muted", sprintf(
        "Average residual = %s. %s The residuals of a good model look random: no pattern, mean close to zero and autocorrelations inside \u00b12/\u221an = \u00b1%.2f.",
        fc_fmt(mean(e), 3),
        if (length(out) == 0) sprintf("All %d residual autocorrelations are inside the limits.", lags)
        else sprintf("%d of %d residual autocorrelations are outside the limits (lag %s), so the model may be improved.",
                     length(out), lags, paste(out, collapse = ", ")),
        2 / sqrt(length(e))))
    })

    fc_results_server(output, session, res, "box_jenkins")
  })
}
