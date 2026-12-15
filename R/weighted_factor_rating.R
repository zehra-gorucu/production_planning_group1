# Assignment 4 - Facility Location: Weighted factor rating
# Default data: Cookie factory example (Facility Location lecture).

weighted_factor_rating_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      shiny::h3("Weighted Factor Rating"),
      shiny::helpText("Default data: Cookie factory example from the Facility Location lecture. Higher scores indicate more desirable sites."),
      shiny::textAreaInput(ns("factors"), "Location factors (comma separated)",
        "Material supply, Quality of life, Mild climate, Labor skills", rows = 3),
      shiny::textInput(ns("weights"), "Factor weights (same order)", "0.1, 0.2, 0.3, 0.4"),
      shiny::textAreaInput(ns("sites"), "Candidate sites (comma separated)",
        "The Neighborhood, Sesame Street, Ronald's Playhouse", rows = 2),
      shiny::textAreaInput(ns("scores"), "Score matrix (rows: factors; columns: sites)",
        "5,9,8\n9,8,4\n10,6,8\n3,4,7", rows = 6),
      shiny::helpText("Use comma-separated values and a dot for decimals. Give every site scores on the same scale. Weights must be nonnegative with a positive total; use weights summing to 1 or 100 as in the lecture. Weights are used as entered.")
    ),
    shiny::mainPanel(
      shiny::h3("Weighted factor rating results"),
      shiny::textOutput(ns("summary")),
      shiny::helpText("Weighted score = sum of (factor weight x site score). The highest weighted score is preferred."),
      shiny::h4("Weighted scores by factor"),
      shiny::div(style = "overflow-x:auto;", shiny::tableOutput(ns("details"))),
      shiny::h4("Site ranking"),
      shiny::tableOutput(ns("ranking")),
      shiny::plotOutput(ns("plot"), height = "350px")
    )
  )
}

weighted_factor_rating_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    split_values <- function(x) trimws(strsplit(x, ",", fixed = TRUE)[[1]])
    result <- shiny::reactive({
      factors <- split_values(input$factors)
      sites <- split_values(input$sites)
      weights <- suppressWarnings(as.numeric(split_values(input$weights)))
      shiny::validate(
        shiny::need(length(factors) >= 1L && all(nzchar(factors)) && !anyDuplicated(factors), "Enter unique, nonempty factor names."),
        shiny::need(length(sites) >= 1L && all(nzchar(sites)) && !anyDuplicated(sites), "Enter unique, nonempty site names."),
        shiny::need(length(weights) == length(factors) && all(is.finite(weights)) && all(weights >= 0), "Enter one finite nonnegative weight per factor."))
      shiny::validate(shiny::need(is.finite(sum(weights)) && sum(weights) > 0, "The total weight must be finite and positive."))
      scores <- tryCatch(as.matrix(utils::read.table(text = input$scores, sep = ",", header = FALSE,
        colClasses = "numeric", strip.white = TRUE, comment.char = "", fill = FALSE)), error = function(e) NULL)
      shiny::validate(shiny::need(!is.null(scores), "Enter a numeric comma-separated score matrix."))
      shiny::validate(shiny::need(all(dim(scores) == c(length(factors), length(sites))),
        paste("The score matrix must have", length(factors), "rows and", length(sites), "columns.")),
        shiny::need(all(is.finite(scores)) && all(scores >= 0), "Scores must be finite and nonnegative."))
      contributions <- sweep(scores, 1, weights, "*")
      totals <- colSums(contributions)
      shiny::validate(shiny::need(all(is.finite(totals)), "The inputs are too large to compute scores."))
      ord <- order(-totals, seq_along(totals))
      best <- abs(totals - max(totals)) <= 1e-10 * max(abs(max(totals)), .Machine$double.xmin)
      ranks <- rank(-totals, ties.method = "min")
      ranks[best] <- 1L
      list(factors = factors, sites = sites, weights = weights, scores = scores,
        contributions = contributions, totals = totals, ord = ord, best = best, ranks = ranks)
    })
    output$summary <- shiny::renderText({
      r <- result()
      paste0("Preferred site", if (sum(r$best) > 1L) "s" else "", ": ", paste(r$sites[r$best], collapse = "; "),
        " | Weighted score: ", format(max(r$totals), digits = 10),
        " | Total weight: ", format(sum(r$weights), digits = 10))
    })
    output$details <- shiny::renderTable({
      r <- result()
      tab <- data.frame(Factor = c(r$factors, "Total"), Weight = c(r$weights, sum(r$weights)), check.names = FALSE)
      for (j in seq_along(r$sites)) {
        tab[[ncol(tab) + 1L]] <- c(r$scores[, j], NA_real_)
        names(tab)[ncol(tab)] <- paste(r$sites[j], "score", sep = " - ")
        tab[[ncol(tab) + 1L]] <- c(r$contributions[, j], r$totals[j])
        names(tab)[ncol(tab)] <- paste(r$sites[j], "weighted", sep = " - ")
      }
      tab
    }, digits = 4, na = "")
    output$ranking <- shiny::renderTable({
      r <- result(); i <- r$ord
      data.frame(Rank = r$ranks[i], Site = r$sites[i], `Weighted score` = r$totals[i],
        Status = ifelse(r$best[i], "Preferred", "Alternative"), check.names = FALSE)
    }, digits = 4)
    output$plot <- shiny::renderPlot({
      r <- result(); i <- rev(r$ord)
      old <- graphics::par(mar = c(4, 12, 3, 2)); on.exit(graphics::par(old))
      graphics::barplot(r$totals[i], names.arg = r$sites[i], horiz = TRUE, las = 1,
        col = ifelse(r$best[i], "#4F9B72", "#9DB4CF"), border = NA,
        xlim = c(0, if (max(r$totals) > 0) max(r$totals) * 1.08 else 1),
        xlab = "Weighted score", main = "Candidate site comparison", cex.names = 0.85)
    })
  })
}
