# Assignment 4 - Facility Location: Weighted factor rating
# Weighted score of a site = sum of (factor weight x score of the site).
# Examples: cookie factory and Health-Watch (Facility Location lecture, slides 7-8).

wf_examples <- list(
  "Cookie factory: three sites (lecture)" = list(
    factors = "Material supply, Quality of life, Mild climate, Labor skills", weights = "0.1, 0.2, 0.3, 0.4",
    sites = "The Neighborhood, Sesame Street, Ronald's Playhouse", scores = "5,9,8\n9,8,4\n10,6,8\n3,4,7"),
  "Health-Watch: one site (lecture)" = list(
    factors = paste("Total patient miles per month, Facility utilization, Average time per emergency trip,",
                    "Expressway accessibility, Land and construction costs, Employee preferences"),
    weights = "25, 20, 20, 15, 10, 10", sites = "Erie", scores = "4\n3\n3\n4\n1\n5")
)

wf_tables <- list(list(label = "factors, weights and scores", pattern = "weight|factor|score|rating|agirlik|faktor|puan"))

wf_example_table <- function(ex) {
  out <- data.frame(fl_typed_split(ex$factors), fl_typed_split(ex$weights), fl_split_text(ex$scores))
  names(out) <- c("Factor", "Weight", fl_typed_split(ex$sites))
  out
}

# Read an uploaded table: factor names, one weight column and one score column per site.
wf_read <- function(raw) {
  notes <- character(0)
  raw <- fl_drop_titles(raw)
  dec <- attr(raw, "dec")
  raw <- raw[, colSums(raw != "") > 0, drop = FALSE]
  if (nrow(raw) < 2L || ncol(raw) < 3L || all(fl_is_number(raw[1L, -1L]))) {
    fl_stop("The table needs a first row with the column names: Factor, Weight and one column for each site.")
  }
  # Column names are in the row just above the first row that has numbers in two columns
  is_num <- matrix(fl_is_number(raw), nrow(raw))
  first <- which(rowSums(is_num) >= 2L)
  if (!length(first) || first[1L] == 1L) fl_stop("The table needs columns for the factor, the weight and the score of each site.")
  head <- raw[first[1L] - 1L, ]
  body <- raw[first[1L]:nrow(raw), , drop = FALSE]
  key <- fl_key(head)
  numeric_col <- vapply(seq_len(ncol(body)), function(j) {
    x <- body[!fl_blank(body[, j]), j]
    length(x) > 0L && mean(fl_is_number(x)) >= 0.5
  }, logical(1))
  index <- numeric_col & key %in% c("", "no", "nr", "id", "sno", "sira", "sirano", "number") &
    vapply(seq_len(ncol(body)), function(j) all(body[fl_is_number(body[, j]), j] == as.character(seq_len(sum(fl_is_number(body[, j]))))), logical(1))
  # Columns "weight x score" are results, not data
  result <- grepl("weighted|^ws$|^wxs$|weight.*score|score.*weight", key)
  if (any(result & numeric_col)) notes <- c(notes, paste0("Columns not used: ", fl_list(unique(head[result & numeric_col])), "."))
  text <- which(!numeric_col & !result)
  if (!length(text)) fl_stop("The table needs a column with the factor names.")
  factor_col <- text[1L]
  w <- setdiff(which(grepl("weight|agirlik|^w$|^wi$|onem", key) & !result), factor_col)
  if (length(w) > 1L) fl_stop("There is more than one weight column (", fl_list(head[w]), "). Keep only one of them.")
  sites <- setdiff(which(numeric_col & !result & !index), w)
  if (!length(w)) {
    # Without a column called "Weight", only a first column that adds up to 1 or 100 is accepted
    w <- sites[1L]; sites <- sites[-1L]
    total <- if (is.na(w)) 0 else sum(fl_numbers(body[!fl_is_total(body[, factor_col]), w], dec), na.rm = TRUE)
    if (min(abs(total - c(1, 100))) > 1e-4) fl_stop("The table needs a column with the name \"Weight\".")
    notes <- c(notes, paste0("The column \"", head[w], "\" was used as the weight."))
  }
  if (!length(sites)) fl_stop("No score column was found. Add one column with scores for each site.")
  factors <- body[, factor_col]
  use <- c(w, sites)
  drop <- fl_is_total(factors)
  if (any(drop)) notes <- c(notes, "The total row was not used.")
  empty <- rowSums(matrix(!fl_blank(body[, use, drop = FALSE]), nrow(body))) == 0
  if (any(empty & !drop)) notes <- c(notes, paste0("Rows without numbers were not used (", fl_list(factors[empty & !drop]), ")."))
  body <- body[!(drop | empty), use, drop = FALSE]; factors <- factors[!(drop | empty)]
  if (!length(factors)) fl_stop("No factors were found.")
  sites <- head[sites]
  if (any(sites == "")) fl_stop("Every score column needs a site name in the first row.")
  bad <- which(matrix(!fl_is_number(body), nrow(body)), arr.ind = TRUE)
  if (nrow(bad)) {
    v <- body[bad[1L, 1L], bad[1L, 2L]]
    fl_stop("The ", if (bad[1L, 2L] == 1L) "weight" else paste0("score of ", sites[bad[1L, 2L] - 1L]), " for \"", factors[bad[1L, 1L]],
            "\" is ", if (fl_blank(v)) "missing." else paste0("not a number (\"", v, "\")."))
  }
  list(factors = factors, sites = sites, weights = fl_numbers(body[, 1L], dec),
       scores = matrix(fl_numbers(body[, -1L], dec), nrow(body)), notes = notes)
}

wf_typed <- function(factors, weights, sites, scores) {
  s <- fl_matrix(fl_split_text(scores), "Score matrix", square = FALSE)
  f <- fl_typed_split(factors)
  names <- fl_typed_split(sites)
  w <- fl_typed_numbers(weights, "Weights")
  if (length(w) != length(f)) fl_stop("There are ", length(f), " factors but ", length(w), " weights.")
  if (nrow(s$values) != length(f) || ncol(s$values) != length(names)) {
    fl_stop("The score matrix must have ", length(f), " rows (factors) and ", length(names), " columns (sites), but it has ",
            nrow(s$values), " rows and ", ncol(s$values), " columns.")
  }
  if (anyNA(s$values)) fl_stop("Every site needs a score for every factor.")
  list(factors = f, sites = names, weights = w, scores = s$values, notes = character(0))
}

wf_solve <- function(d) {
  fl_check_names(d$factors, "Factors")
  fl_check_names(d$sites, "Sites")
  if (any(d$weights < 0) || sum(d$weights) <= 0) fl_stop("Weights cannot be negative and their sum must be larger than zero.")
  if (any(d$scores < 0)) fl_stop("Scores cannot be negative.")
  weighted <- d$scores * d$weights
  totals <- colSums(weighted)
  shown <- round(totals / max(totals, 1e-300), 10)      # equal scores get the same rank
  total_w <- sum(d$weights)
  if (abs(total_w - 1) > 1e-6 && abs(total_w - 100) > 1e-4) {
    d$notes <- c(d$notes, paste0("Warning: the weights add up to ", fl_fmt(total_w, 4), ", not to 1 or 100. ",
      "They are used as entered. The ranking is not affected, but please check that no weight is wrong or missing."))
  }
  c(d, list(weighted = weighted, totals = totals, rank = rank(-shown, ties.method = "min"),
            best = shown == max(shown), order = order(-shown, seq_along(shown))))
}

weighted_factor_rating_ui <- function(id) {
  ns <- shiny::NS(id)
  ex <- wf_examples[[1L]]
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      shiny::h3("Weighted Factor Rating"),
      fl_data_ui(ns, names(wf_examples), tables = wf_tables, templates = c(scores = 1),
        help = "One row per factor. Columns: Factor, Weight and one column with the scores of each site. The first row has the column names.",
        typed = shiny::tagList(
          shiny::textAreaInput(ns("factors"), "Location factors", ex$factors, rows = 3),
          shiny::textInput(ns("weights"), "Factor weights (same order)", ex$weights),
          shiny::textAreaInput(ns("sites"), "Candidate sites", ex$sites, rows = 2),
          shiny::textAreaInput(ns("scores"), "Score matrix (rows: factors, columns: sites)", ex$scores, rows = 6))),
      shiny::helpText("Give all sites scores on the same scale; a higher score is better. The weights should add up to 1 or 100.")
    ),
    shiny::mainPanel(
      shiny::h3(shiny::textOutput(ns("summary"))),
      shiny::uiOutput(ns("notes")),
      shiny::helpText("Weighted score = sum of (factor weight x site score). The site with the highest weighted score is preferred."),
      shiny::h4("Site ranking"),
      shiny::tableOutput(ns("ranking")),
      shiny::plotOutput(ns("plot"), height = "320px"),
      shiny::h4("Weighted scores by factor"),
      shiny::div(style = "overflow-x:auto;", shiny::tableOutput(ns("details"))),
      shiny::plotOutput(ns("stack"), height = "380px"),
      shiny::h4("Scores before weighting"),
      shiny::plotOutput(ns("raw_plot"), height = "380px"),
      shiny::helpText("The weights and scores are subjective, so check how the ranking changes if you change an important weight.")
    )
  )
}

wf_plot_stack <- function(r) {
  i <- rev(r$order)
  m <- r$weighted[, i, drop = FALSE]
  sites <- fl_short(r$sites[i], 24L)
  col <- fl_colours(length(r$factors))
  old <- graphics::par(mar = c(4.2, fl_margin(sites), 3, 17)); on.exit(graphics::par(old))
  top <- max(r$totals, 1e-9)
  b <- graphics::barplot(m, names.arg = sites, horiz = TRUE, las = 1, col = col, border = "white", xaxt = "n",
    xlim = c(0, top * 1.12), xlab = "Weighted score", main = "Share of each factor in the weighted score")
  fl_axis(1)
  graphics::text(r$totals[i], b, fl_fmt(r$totals[i], 3), pos = 4, xpd = NA)
  mid <- apply(m, 2L, cumsum) - m / 2
  if (nrow(m) == 1L) mid <- matrix(mid, 1L)
  for (j in seq_len(ncol(m))) {
    big <- m[, j] > 0.06 * top
    graphics::text(mid[big, j], b[j], fl_fmt(m[big, j], 2), cex = 0.8,
                   col = ifelse(col[big] %in% c("#9DB4CF", "#F4B183", "#8FD0BC", "#BDBADB"), fl_col[["dark"]], "white"))
  }
  fl_side_legend(fl_short(r$factors, 30L), fill = col, border = NA, cex = 0.95)
}

wf_plot_raw <- function(r) {
  n <- length(r$factors); m <- length(r$sites)
  col <- fl_colours(m)
  lab <- paste0(fl_short(r$factors, 30L), " (w = ", fl_fmt(r$weights, 3), ")")
  cex <- if (n > 8L) 0.75 else 0.9
  old <- graphics::par(mar = c(4.2, min(16, fl_margin(lab, cex) + 3), 3, 14)); on.exit(graphics::par(old))
  # Rows are turned around, so the first factor and the first site are on top
  graphics::barplot(t(r$scores)[m:1, n:1, drop = FALSE], beside = TRUE, horiz = TRUE, names.arg = rev(lab), col = rev(col), border = NA,
    las = 1, xlim = c(0, max(r$scores, 1) * 1.05), xlab = "Score", main = "Score of each site for each factor (w = weight)", cex.names = cex)
  fl_side_legend(fl_short(r$sites, 22L), fill = col, border = NA, cex = 0.95)
}

weighted_factor_rating_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    upload <- fl_upload_server(input, output, session, wf_tables, list(scores = wf_example_table(wf_examples[[1L]])))
    shiny::observeEvent(input$example, {
      ex <- wf_examples[[input$example]]
      shiny::updateTextAreaInput(session, "factors", value = ex$factors)
      shiny::updateTextInput(session, "weights", value = ex$weights)
      shiny::updateTextAreaInput(session, "sites", value = ex$sites)
      shiny::updateTextAreaInput(session, "scores", value = ex$scores)
    }, ignoreInit = TRUE)

    result <- shiny::reactive({
      src <- if (is.null(input$src)) "example" else input$src
      if (src == "upload") {
        u <- upload()
        r <- fl_guard(wf_solve(wf_read(u$first)))
        r$notes <- c(u$notes, r$notes)
        return(r)
      }
      ex <- if (src == "type") list(factors = input$factors, weights = input$weights, sites = input$sites, scores = input$scores) else
        wf_examples[[if (is.null(input$example)) 1L else input$example]]
      fl_guard(wf_solve(wf_typed(ex$factors, ex$weights, ex$sites, ex$scores)))
    })
    output$summary <- shiny::renderText({
      r <- result()
      paste0(if (sum(r$best) > 1L) "Preferred sites (tie): " else "Preferred site: ", paste(r$sites[r$best], collapse = "; "),
             ", weighted score ", fl_fmt(max(r$totals), 4))
    })
    output$notes <- shiny::renderUI(fl_notes(result()$notes))
    output$details <- shiny::renderTable({
      r <- result()
      tab <- data.frame(Factor = c(r$factors, "Total"), Weight = fl_fmt(c(r$weights, sum(r$weights)), 4), check.names = FALSE)
      for (j in seq_along(r$sites)) {
        tab[[paste(r$sites[j], "- score")]] <- c(fl_fmt(r$scores[, j], 4), "")
        tab[[paste(r$sites[j], "- weight x score")]] <- fl_fmt(c(r$weighted[, j], r$totals[j]), 4)
      }
      tab
    }, align = "r")
    output$ranking <- shiny::renderTable({
      r <- result(); i <- r$order
      data.frame(Rank = r$rank[i], Site = r$sites[i], `Weighted score` = fl_fmt(r$totals[i], 4),
        Status = ifelse(r$best[i], if (sum(r$best) > 1L) "Preferred (tie)" else "Preferred", "Alternative"), check.names = FALSE)
    }, align = "llrl")
    output$plot <- shiny::renderPlot(execOnResize = TRUE, {
      r <- result(); i <- r$order
      fl_hbars(r$totals[i], r$sites[i], "Weighted score of each site", "Weighted score",
               col = ifelse(r$best[i], fl_col[["green"]], fl_col[["light"]]), digits = 3)
    })
    output$stack <- shiny::renderPlot(execOnResize = TRUE, wf_plot_stack(result()))
    output$raw_plot <- shiny::renderPlot(execOnResize = TRUE, wf_plot_raw(result()))
  })
}
