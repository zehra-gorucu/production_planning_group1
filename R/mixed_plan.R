# =============================================================================
# Mixed Plan                               (Aggregate Planning > Heuristic plans)
# Lecture slides "Cost Reduction in Constant Work Force Plan"; worksheet problem 15
# The user chooses the periods in which the workforce changes. Between two
# changes the workforce is constant and is the smallest level that causes no
# shortage, starting from the inventory left by the previous segment:
#   W_seg = max over t in segment of
#           (cumulative net demand from segment start to t - inventory carried in)
#           / (K * cumulative working days from segment start to t)
# With no change periods the mixed plan equals the level plan.
# =============================================================================

ap_mixed_workers <- function(s, change_periods, round_up = FALSE) {
  n <- s$n
  starts <- sort(unique(c(1L, as.integer(change_periods))))
  starts <- starts[starts >= 1 & starts <= n]
  ends <- c(starts[-1] - 1L, n)
  cum_net <- cumsum(s$net)
  W <- numeric(n)
  needed <- numeric(n)
  critical <- integer(0)
  cum_p <- 0
  segments <- vector("list", length(starts))
  for (k in seq_along(starts)) {
    idx <- starts[k]:ends[k]
    # Net demand still to be covered until each period of the segment
    need <- cum_net[idx] - cum_p
    ratio <- need / cumsum(s$kn[idx])
    w <- if (round_up) ap_whole_workers(s, need, idx) else max(0, ratio)
    W[idx] <- w
    needed[idx] <- ratio
    critical <- c(critical, idx[which.max(ratio)])
    carried <- cum_p - (if (starts[k] > 1) cum_net[starts[k] - 1] else 0)
    cum_p <- cum_p + sum(if (round_up) ap_output(s, w, idx) else w * s$kn[idx])
    segments[[k]] <- data.frame(Segment = sprintf("%s to %s", s$periods[starts[k]], s$periods[ends[k]]),
                                "Inventory carried in" = carried, "Critical period" = s$periods[idx[which.max(ratio)]],
                                Workers = w, check.names = FALSE)
  }
  list(W = W, segments = do.call(rbind, segments), needed = needed, critical = critical)
}

# Slides' idea: keep the workforce until the critical period, then plan the rest
# again. Returns the periods that follow each critical period.
ap_suggest_changes <- function(s) {
  cum_net <- cumsum(s$net)
  changes <- integer(0)
  start <- 1
  covered <- 0
  while (start <= s$n) {
    idx <- start:s$n
    ratio <- (cum_net[idx] - covered) / cumsum(s$kn[idx])
    crit <- idx[max(which(ratio > max(ratio) - 1e-9))]
    covered <- max(covered, cum_net[crit])
    start <- crit + 1
    if (start <= s$n) changes <- c(changes, start)
  }
  changes
}

mixed_plan_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("Mixed Plan"),
      ap_setup_info_ui(ns),
      selectizeInput(ns("changes"), "Periods in which the workforce changes",
                     choices = NULL, multiple = TRUE,
                     options = list(placeholder = "Choose one or more periods")),
      helpText("The workforce is constant between two chosen periods and changes at the start of",
               "a chosen period."),
      uiOutput(ns("suggestion")),
      h4("Workforce of each segment"),
      div(style = "overflow-x: auto;", tableOutput(ns("segment_table")))
    ),
    mainPanel(
      ap_results_ui(ns, extra = plotOutput(ns("ratio_plot"), height = "320px"), method = tagList(
        p("A level plan is used inside each segment between the chosen change periods. The",
          "workforce of a segment is the smallest that causes no shortage until the segment ends,",
          "taking into account the inventory carried in from the previous segment:"),
        p("$$W_{seg} = \\max_{t \\in seg} \\frac{\\sum_{i=a}^{t} D'_i - I_{carried}}{K \\sum_{i=a}^{t} n_i}$$"),
        p("where a is the first period of the segment. Workers are hired or fired only at the",
          "start of a segment. The whole-worker plan rounds every segment's workforce up."),
        p("The dotted lines in the cumulative graph show where the workforce changes.")
      ))
    )
  )
}

mixed_plan_server <- function(id, setup) {
  moduleServer(id, function(input, output, session) {
    # Offer periods 2..n as change points. The choice is kept while only costs or
    # names change; new planning data start with the example's own choice.
    last_key <- reactiveVal("")
    observeEvent(setup(), {
      s <- setup()
      key <- ap_data_key(s)
      choices <- setNames(as.character(2:s$n), s$periods[-1])
      keep <- if (identical(key, last_key())) intersect(input$changes, choices)
              else as.character(if (is.null(s$preset)) NULL else ap_examples[[s$preset]]$changes)
      last_key(key)
      updateSelectizeInput(session, "changes", choices = choices, selected = keep)
    })

    output$suggestion <- renderUI({
      s <- ap_quiet(setup())
      changes <- ap_suggest_changes(s)
      helpText(if (length(changes) == 0) {
        sprintf("The critical period of the level plan is the last one (%s). A change after an earlier peak of the workers needed (see the Level Plan) can still be tried.",
                s$periods[s$n])
      } else {
        sprintf("Changing the workforce after each critical period (slides) means changes in: %s.",
                paste(s$periods[changes], collapse = ", "))
      })
    })

    res <- reactive({
      s <- setup()
      changes <- as.integer(input$changes %||% character(0))
      changes <- sort(changes[!is.na(changes) & changes >= 2 & changes <= s$n])
      exact <- ap_mixed_workers(s, changes, FALSE)
      rounded <- ap_mixed_workers(s, changes, TRUE)
      plans <- ap_two_plans(s, exact$W, rounded$W)
      notes <- if (length(changes) == 0) {
        "No change period is chosen, so this is the same as the constant-workforce plan."
      } else {
        sprintf("Workforce changes at the start of: %s.", paste(s$periods[changes], collapse = ", "))
      }
      list(title = "Mixed Plan", plans = plans, segments = exact$segments, segments_rounded = rounded$segments,
           needed = exact$needed, critical = exact$critical, changes = changes,
           notes = c(notes, ap_rounding_note(plans), ap_compare_notes(s, plans[[2]], function(s2) {
             ap_evaluate_workforce(s2, ap_mixed_workers(s2, changes, TRUE)$W, whole = TRUE)
           })))
    })

    output$segment_table <- renderTable({
      r <- ap_quiet(res())
      tab <- r$segments[, c("Segment", "Critical period", "Workers")]
      tab[["Whole workers"]] <- r$segments_rounded$Workers
      ap_format_table(tab)
    }, align = "llrr")

    output$ratio_plot <- renderPlot(execOnResize = TRUE, {
      r <- ap_quiet(res())
      ap_plot_ratio(setup(), r$needed, r$critical, "Workforce needed inside each segment")
    })

    ap_results_server(input, output, session, setup, res, "mixed_plan")
    res
  })
}
