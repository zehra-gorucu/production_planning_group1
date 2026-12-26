# =============================================================================
# ap_utils.R
# Shared code for the Aggregate Planning modules (Assignment 3).
#
# Notation follows Nahmias & Olsen, Chapter 3:
#   D_t  demand forecast in period t        n_t  working days in period t
#   K    units produced by one worker in one day, so one worker makes K n_t units
#   W_t  workers, H_t hired, F_t fired, P_t production, I_t ending inventory
#   O_t  overtime units, U_t idle units, S_t subcontracted units
# Net demand: the starting inventory I_0 is subtracted from period 1 and the
# required ending inventory I_T is added to the last period. Shortages are not
# allowed: cumulative production must stay above cumulative net demand.
#
# The "Plan Setup" tab (ap_setup_ui / ap_setup_server) collects the data and
# costs once; every planning module receives the same setup reactive.
# =============================================================================

# ---- Example data sets ----------------------------------------------------------
# changes  = periods in which the mixed plan changes the workforce
# round_units = TRUE: round as the book's and slides' tables do (see ap_output)
ap_examples <- list(
  "Densepack (Book Example 3.1)" = list(
    data = data.frame(
      Month = c("January", "February", "March", "April", "May", "June"),
      Demand = c(1280, 640, 900, 1200, 2000, 1400),
      "Working days" = c(20, 24, 18, 26, 22, 15), check.names = FALSE),
    params = list(k_mode = "past", K = 0.14653, past_units = 245, past_workers = 76,
                  past_days = 22, W0 = 300, I0 = 500, IT = 600,
                  c_hire = 500, c_fire = 1000, c_hold = 80, c_reg = 0, reg_basis = "unit",
                  c_ot = 0, c_sc = 0, c_idle = 0, round_units = TRUE),
    changes = 5
  ),
  "Constant workforce example, 8 months (Slides)" = list(
    data = data.frame(
      Month = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug"),
      Demand = c(220, 280, 460, 190, 310, 145, 110, 225),
      "Working days" = c(22, 16, 23, 20, 21, 22, 21, 22), check.names = FALSE),
    params = list(k_mode = "past", K = 0.3421, past_units = 520, past_workers = 38,
                  past_days = 40, W0 = 40, I0 = 0, IT = 0,
                  c_hire = 800, c_fire = 1250, c_hold = 8.5, c_reg = 75,
                  reg_basis = "worker_day", c_ot = 0, c_sc = 0, c_idle = 0, round_units = TRUE),
    changes = c(4, 6)
  ),
  "Level, chase and hybrid problems, 4 months (Worksheet 13-15)" = list(
    data = data.frame(
      Month = c("January", "February", "March", "April"),
      Demand = c(1200, 1800, 1000, 1400),
      "Working days" = c(20, 22, 18, 21), check.names = FALSE),
    params = list(k_mode = "past", K = 0.4, past_units = 400, past_workers = 50,
                  past_days = 20, W0 = 120, I0 = 300, IT = 400,
                  c_hire = 800, c_fire = 1200, c_hold = 10, c_reg = 75,
                  reg_basis = "worker_day", c_ot = 0, c_sc = 0, c_idle = 0, round_units = FALSE),
    changes = 3
  ),
  "Transportation example, 3 years (Slides)" = list(
    data = data.frame(
      Year = c("Year 1", "Year 2", "Year 3"),
      Demand = c(1500, 2200, 1300),
      "Working days" = c(250, 250, 250), check.names = FALSE),
    params = list(k_mode = "direct", K = 0.048, past_units = 1200, past_workers = 100,
                  past_days = 250, W0 = 100, I0 = 200, IT = 0,
                  c_hire = 0, c_fire = 0, c_hold = 4, c_reg = 80, reg_basis = "unit",
                  c_ot = 100, c_sc = 140, c_idle = 0, round_units = FALSE),
    transport = list(rt_mode = "units", rt_units = "1200", workforce = "100",
                     ot_mode = "units", ot_units = "80", sc_units = "500")
  ),
  "Transportation problem, 3 years (Worksheet 17)" = list(
    data = data.frame(
      Year = c("Year 1", "Year 2", "Year 3"),
      Demand = c(1200, 1800, 1200),
      "Working days" = c(250, 250, 250), check.names = FALSE),
    params = list(k_mode = "direct", K = 0.04, past_units = 1000, past_workers = 100,
                  past_days = 250, W0 = 100, I0 = 200, IT = 0,
                  c_hire = 0, c_fire = 0, c_hold = 5, c_reg = 50, reg_basis = "unit",
                  c_ot = 75, c_sc = 100, c_idle = 0, round_units = FALSE),
    transport = list(rt_mode = "units", rt_units = "1000", workforce = "100",
                     ot_mode = "units", ot_units = "200", sc_units = "300")
  )
)

# ---- Plan Setup: UI -----------------------------------------------------------------
ap_setup_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("Plan Setup"),
      helpText("The data, productivity and costs entered here are used by every",
               "aggregate planning method in this menu."),
      radioButtons(ns("src"), "Data source",
                   choices = c("Example data" = "example", "Upload a file" = "upload"),
                   inline = TRUE),
      conditionalPanel(
        "input.src == 'example'", ns = ns,
        selectInput(ns("example"), "Example data set", choices = names(ap_examples))
      ),
      conditionalPanel(
        "input.src == 'upload'", ns = ns,
        fileInput(ns("file"), "Excel (.xlsx, .xls) or CSV file",
                  accept = c(".xlsx", ".xls", ".csv", ".txt")),
        selectInput(ns("numfmt"), "Numbers written as text",
                    choices = c("Detect automatically" = "auto",
                                "Decimal point: 1,250.5" = ".",
                                "Decimal comma: 1.250,5" = ",")),
        helpText("One row per period with columns for the period name, the demand",
                 "forecast and the number of working days. Check the chosen columns below."),
        uiOutput(ns("sheet_ui")),
        uiOutput(ns("column_ui"))
      ),
      textAreaInput(ns("period_names"), "Period names (one per line, editable)",
                    value = "", rows = 6),
      hr(),
      h4("Productivity K"),
      radioButtons(ns("k_mode"), NULL,
                   choices = c("Enter K directly" = "direct",
                               "Compute K from past data" = "past")),
      conditionalPanel(
        "input.k_mode == 'direct'", ns = ns,
        numericInput(ns("K"), "K = units produced by one worker in one day",
                     value = 0.14653, min = 0, step = 0.01)
      ),
      conditionalPanel(
        "input.k_mode == 'past'", ns = ns,
        numericInput(ns("past_units"), "Units produced in the past period", value = 245, min = 0),
        numericInput(ns("past_workers"), "Number of workers", value = 76, min = 0),
        numericInput(ns("past_days"), "Number of working days", value = 22, min = 0),
        helpText("K = units / (workers × working days)")
      ),
      hr(),
      h4("Plant data"),
      numericInput(ns("W0"), "Starting workforce (workers)", value = 300, min = 0, step = 1),
      numericInput(ns("I0"), "Starting inventory (units)", value = 500, min = 0),
      numericInput(ns("IT"), "Required ending inventory (units)", value = 600, min = 0),
      hr(),
      h4("Costs"),
      numericInput(ns("c_hire"), "Hiring cost per worker", value = 500, min = 0),
      numericInput(ns("c_fire"), "Firing cost per worker", value = 1000, min = 0),
      numericInput(ns("c_hold"), "Holding cost per unit per period", value = 80, min = 0),
      numericInput(ns("c_reg"), "Regular time cost", value = 0, min = 0),
      radioButtons(ns("reg_basis"), NULL,
                   choices = c("per unit produced" = "unit",
                               "per worker per day (payroll)" = "worker_day"),
                   inline = TRUE),
      numericInput(ns("c_ot"), "Overtime cost per unit (full cost, not only the extra pay)", value = 0, min = 0),
      numericInput(ns("c_sc"), "Subcontracting cost per unit", value = 0, min = 0),
      numericInput(ns("c_idle"), "Idle time cost per unit (linear programming)", value = 0, min = 0),
      hr(),
      h4("Rounding"),
      checkboxInput(ns("round_units"), "Round whole-worker plans to whole units of production", TRUE),
      helpText("The tables in the book and slides are rounded this way: K n with 4 digits and",
               "production in whole units. Leave it off for the exact production K n W",
               "(worksheet problems 13-15).")
    ),
    mainPanel(
      h3(textOutput(ns("headline"))),
      uiOutput(ns("notes")),
      h4("Planning data"),
      div(style = "overflow-x: auto;", tableOutput(ns("data_table"))),
      plotOutput(ns("demand_plot"), height = "320px"),
      plotOutput(ns("net_plot"), height = "320px"),
      wellPanel(
        h4("Definitions"),
        withMathJax(
          p("Units one worker produces in period t: \\(K n_t\\)."),
          p("Net demand: \\(D'_1 = D_1 - I_0\\), \\(D'_T = D_T + I_T\\), otherwise \\(D'_t = D_t\\)."),
          p("No shortages: cumulative production must be at least cumulative net demand",
            "in every period. Ending inventory is computed with the original demand:",
            "\\(I_t = I_{t-1} + P_t - D_t\\)."),
          p("Overtime and subcontracting costs are the full cost of one unit.",
            "Holding cost is charged on the ending inventory of every period.")
        )
      )
    )
  )
}

# ---- Plan Setup: server ---------------------------------------------------------------

# Best guess for a column, by name; the user can change it in the app.
ap_pick_column <- function(pool, pattern, avoid = NULL, default = "") {
  hit <- grep(pattern, pool, ignore.case = TRUE, value = TRUE)
  if (!is.null(avoid)) hit <- hit[!grepl(avoid, hit, ignore.case = TRUE)]
  if (length(hit)) hit[1] else default
}

ap_guess_columns <- function(df) {
  cols <- names(df)
  num <- fc_numeric_columns(df)
  text_cols <- setdiff(cols, num)
  day_words <- "day|g\u00fcn|gun"
  demand_words <- "demand|forecast|talep|tahmin|sales|sat\u0131\u015f|satis"
  period_words <- "period|month|name|year|quarter|week|d\u00f6nem|donem|y\u0131l|hafta|^ay$|^aylar$"
  days <- ap_pick_column(num, day_words)
  period <- ap_pick_column(text_cols, period_words)
  if (!nzchar(period)) {
    period <- ap_pick_column(setdiff(num, days), period_words, avoid = demand_words,
                             default = if (length(text_cols)) text_cols[1] else "")
  }
  left <- setdiff(num, c(days, period))
  if (!nzchar(days) && length(left) > 1) {     # no name says "day": whole numbers from 1 to 31
    day_like <- vapply(left, function(nm) {
      v <- fc_to_numeric(df[[nm]])
      v <- v[!is.na(v)]
      all(v >= 1 & v <= 31 & v == round(v))
    }, logical(1)) & !grepl(demand_words, left, ignore.case = TRUE)
    if (sum(day_like) == 1) {
      days <- left[day_like]
      left <- setdiff(left, days)
    }
  }
  demand <- ap_pick_column(left, demand_words, avoid = "net|cum|k\u00fcm",
                           default = ap_pick_column(left, demand_words,
                                                    default = if (length(left)) left[1] else num[1]))
  list(period = period, demand = demand, days = days)
}

# Take the chosen columns out of an uploaded table. Empty rows and a "Total" row
# are left out; a missing or wrong number in a period stops with a clear message.
ap_clean_table <- function(df, period = "", demand, days = "", days_all = 20) {
  has <- function(col) !is.null(col) && nzchar(col) && col %in% names(df)
  text <- function(col) {
    x <- trimws(as.character(df[[col]]))
    ifelse(is.na(x) | x == "NA", "", x)
  }
  d_text <- text(demand)
  n_text <- if (has(days)) text(days) else rep("", nrow(df))
  p_text <- if (has(period)) text(period) else rep("", nrow(df))
  notes <- character(0)

  total <- grepl("^(grand )?(total|sum|toplam)", p_text, ignore.case = TRUE)
  empty <- !nzchar(d_text) & !nzchar(n_text) & !nzchar(p_text)
  last <- max(0, which(nzchar(d_text) & !total))
  footer <- !nzchar(d_text) & !nzchar(n_text) & !empty & !total & seq_len(nrow(df)) > last
  if (any(total)) notes <- c(notes, "The total row of the file is not used as a period.")
  if (any(footer)) {
    notes <- c(notes, paste("Rows without numbers at the end of the file are left out:",
                            paste(p_text[footer], collapse = "; ")))
  }
  keep <- which(!(total | empty | footer))
  if (!length(keep)) stop("No demand data was found in the chosen columns.")

  label <- ifelse(nzchar(p_text[keep]), p_text[keep], paste("Period", seq_along(keep)))
  d <- fc_to_numeric(df[[demand]])[keep]
  n <- if (has(days)) fc_to_numeric(df[[days]])[keep] else rep(days_all, length(keep))
  bad <- which(!is.finite(d) | d < 0)
  if (length(bad)) {
    stop(sprintf("The demand of %s is missing or is not a non-negative number. Please correct the file.",
                 paste(label[bad], collapse = ", ")))
  }
  bad <- which(!is.finite(n) | n <= 0)
  if (length(bad)) {
    stop(sprintf("The working days of %s are missing or are not a positive number. Please correct the file.",
                 paste(label[bad], collapse = ", ")))
  }
  if (!has(days)) {
    notes <- c(notes, sprintf("No working days column is chosen: %s days are used in every period.",
                              ap_num(days_all)))
  }
  list(names = label, demand = d, days = n, notes = notes)
}

ap_setup_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    is_excel <- function(name) tolower(tools::file_ext(name)) %in% c("xlsx", "xls")
    sheets_of <- function(file) {
      if (!is_excel(file$name)) return(character(0))
      tryCatch(readxl::excel_sheets(file$datapath), error = function(e) character(0))
    }

    output$sheet_ui <- renderUI({
      req(input$src == "upload", input$file)
      sheets <- sheets_of(input$file)
      if (length(sheets) <= 1) return(NULL)
      selectInput(ns("sheet"), "Sheet", choices = sheets)
    })

    raw <- reactive({
      if (identical(input$src, "example")) {
        req(input$example)
        return(ap_examples[[input$example]]$data)
      }
      validate(need(!is.null(input$file), "Please upload an Excel or CSV file (or choose 'Example data')."))
      # A sheet chosen for an earlier file may not exist in the new one.
      sheets <- sheets_of(input$file)
      sheet <- if (!is.null(input$sheet) && input$sheet %in% sheets) input$sheet else NULL
      dec <- if (is.null(input$numfmt) || input$numfmt == "auto") NULL else input$numfmt
      df <- tryCatch(fc_read_file(input$file$datapath, input$file$name, sheet, dec),
                     error = function(e) validate(need(FALSE, paste("Could not read the file:", conditionMessage(e)))))
      validate(need(nrow(df) > 0 && length(fc_numeric_columns(df)) > 0,
                    "No numeric column was found in the file. It needs a demand column with one row per period."))
      df
    })

    output$column_ui <- renderUI({
      df <- raw()
      cols <- names(df)
      num <- fc_numeric_columns(df)
      guess <- ap_guess_columns(df)
      tagList(
        selectInput(ns("col_period"), "Period name column",
                    choices = c("(number the periods 1, 2, ...)" = "", cols), selected = guess$period),
        selectInput(ns("col_demand"), "Demand forecast column", choices = num, selected = guess$demand),
        selectInput(ns("col_days"), "Working days column",
                    choices = c("(same number in every period)" = "", num), selected = guess$days),
        conditionalPanel(
          "input.col_days == ''", ns = ns,
          numericInput(ns("days_all"), "Working days in every period", value = 20, min = 1)
        )
      )
    })

    # Columns of the planning data: names, demand, working days
    base <- reactive({
      df <- raw()
      if (identical(input$src, "example")) {
        return(list(names = as.character(df[[1]]), demand = df$Demand, days = df[["Working days"]],
                    notes = character(0)))
      }
      req(input$col_demand, input$col_demand %in% names(df))
      validate(need(!identical(input$col_demand, input$col_days),
                    "The demand and the working days must be two different columns."))
      if (identical(input$col_days, "")) {
        validate(need(isTRUE(input$days_all > 0), "Enter a positive number of working days."))
      }
      b <- tryCatch(ap_clean_table(df, input$col_period, input$col_demand, input$col_days, input$days_all),
                    error = function(e) validate(need(FALSE, conditionMessage(e))))
      # Remarks of the file reader, e.g. how "1.250" was read
      remarks <- attr(df, "fc_notes")
      b$notes <- c(remarks$file, remarks[[input$col_demand]],
                   if (nzchar(input$col_days %||% "")) remarks[[input$col_days]], b$notes)
      b
    })

    # Put the period names from the data into the editable box. Only new names
    # overwrite the box, so names typed by the user are kept.
    loaded_names <- reactiveVal(NULL)
    observeEvent(base(), {
      nm <- base()$names
      if (identical(nm, loaded_names())) return()
      loaded_names(nm)
      updateTextAreaInput(session, "period_names", value = paste(nm, collapse = "\n"))
    })

    # Example data sets also fill in K, plant data and costs
    observeEvent(list(input$src, input$example), {
      if (identical(input$src, "upload")) updateCheckboxInput(session, "round_units", value = FALSE)
      if (!identical(input$src, "example") || is.null(input$example)) return()
      p <- ap_examples[[input$example]]$params
      updateRadioButtons(session, "k_mode", selected = p$k_mode)
      updateNumericInput(session, "K", value = p$K)
      updateNumericInput(session, "past_units", value = p$past_units)
      updateNumericInput(session, "past_workers", value = p$past_workers)
      updateNumericInput(session, "past_days", value = p$past_days)
      for (nm in c("W0", "I0", "IT", "c_hire", "c_fire", "c_hold", "c_reg", "c_ot", "c_sc", "c_idle")) {
        updateNumericInput(session, nm, value = p[[nm]])
      }
      updateRadioButtons(session, "reg_basis", selected = p$reg_basis)
      updateCheckboxInput(session, "round_units", value = p$round_units)
    })

    setup <- reactive({
      b <- base()
      n <- length(b$demand)
      validate(need(n >= 2, "At least two periods are needed."),
               need(sum(b$demand) > 0, "The demand is zero in every period."))
      notes <- b$notes
      typed <- trimws(strsplit(input$period_names %||% "", "\n")[[1]])
      typed <- typed[nzchar(typed)]
      periods <- if (length(typed) == n) typed else b$names
      if (length(typed) > 0 && length(typed) != n) {
        notes <- c(notes, sprintf("The period-name box has %d lines but there are %d periods; the names from the data are used.",
                                  length(typed), n))
      }

      if (identical(input$k_mode, "past")) {
        validate(need(all(is.finite(c(input$past_units, input$past_workers, input$past_days))) &&
                        input$past_workers > 0 && input$past_days > 0 && input$past_units > 0,
                      "Enter positive past production, workers and working days to compute K."))
        K <- input$past_units / (input$past_workers * input$past_days)
        notes <- c(notes, sprintf("K = %s / (%s × %s) = %.5f units per worker per day.",
                                  ap_num(input$past_units), ap_num(input$past_workers),
                                  ap_num(input$past_days), K))
      } else {
        validate(need(is.finite(input$K) && input$K > 0, "K must be a positive number."))
        K <- input$K
      }

      vals <- c(input$W0, input$I0, input$IT, input$c_hire, input$c_fire, input$c_hold,
                input$c_reg, input$c_ot, input$c_sc, input$c_idle)
      validate(need(length(vals) == 10 && all(is.finite(vals)) && all(vals >= 0),
                    "Plant data and costs must be non-negative numbers."))

      net <- b$demand
      net[1] <- net[1] - input$I0
      net[n] <- net[n] + input$IT

      list(
        periods = periods, demand = b$demand, days = b$days, n = n, K = K,
        kn = K * b$days, net = net, W0 = input$W0, I0 = input$I0, IT = input$IT,
        costs = list(hire = input$c_hire, fire = input$c_fire, hold = input$c_hold,
                     reg = input$c_reg, reg_basis = input$reg_basis %||% "unit",
                     ot = input$c_ot, sc = input$c_sc, idle = input$c_idle),
        round_units = isTRUE(input$round_units),
        preset = if (identical(input$src, "example")) input$example else NULL,
        notes = notes
      )
    })

    # The message of a wrong input is shown once (headline), not under every output.
    quiet <- reactive(ap_quiet(setup()))

    output$headline <- renderText({
      s <- setup()
      sprintf("%d periods — total demand %s units, K = %.5f", s$n, ap_num(sum(s$demand)), s$K)
    })
    output$notes <- renderUI({
      notes <- quiet()$notes
      if (length(notes) == 0) return(NULL)
      div(class = "text-muted", lapply(notes, p))
    })
    output$data_table <- renderTable({
      s <- quiet()
      ap_format_table(data.frame(
        Period = s$periods, "Working days (n)" = s$days, "Demand (D)" = s$demand,
        "Net demand (D')" = s$net, "Cumulative net demand" = cumsum(s$net),
        "Units per worker (K n)" = s$kn, check.names = FALSE
      ))
    }, align = "lrrrrr")
    output$demand_plot <- renderPlot(execOnResize = TRUE, {
      s <- quiet()
      ap_bars(rbind("Demand forecast" = s$demand, "Net demand" = pmax(s$net, 0)), s$periods,
              col = c("#9DB4CF", "#2C7BB6"), ylab = "Units", main = "Demand and net demand by period")
    })
    output$net_plot <- renderPlot(execOnResize = TRUE, {
      s <- quiet()
      ap_lines(rbind("Cumulative net demand" = cumsum(s$net)), s$periods, col = "#3B3B3B",
               ylab = "Cumulative units", main = "Cumulative net demand")
    })

    setup
  })
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# Value of a reactive, or nothing (no message) when its inputs are not valid.
ap_quiet <- function(expr) tryCatch(expr, error = function(e) req(FALSE))

# Text that changes only when the planning data (not the costs or names) change.
ap_data_key <- function(s, plant_data = FALSE) {
  paste(c(s$preset %||% "upload", s$demand, s$days, if (plant_data) c(s$K, s$I0, s$IT)), collapse = "|")
}

# ---- Number formats -------------------------------------------------------------------

# 1234.5 -> "1,234.5", 300 -> "300"
ap_num <- function(x, digits = 2) {
  vapply(x, function(v) {
    if (is.na(v)) return("")
    v <- round(v, digits)
    if (v == 0) v <- 0
    format(v, big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE, nsmall = 0, digits = 15)
  }, character(1), USE.NAMES = FALSE)
}

# Whole columns are shown without decimals, the others with a fixed number.
ap_format_table <- function(tab, digits = 2) {
  for (j in seq_along(tab)) {
    x <- tab[[j]]
    if (all(is.na(x))) tab[[j]] <- rep("", nrow(tab))
    if (!is.numeric(x) || all(is.na(x))) next
    whole <- all(abs(x - round(x)) < 1e-6, na.rm = TRUE)
    d <- if (whole) 0 else if (grepl("K n", names(tab)[j], fixed = TRUE)) 4 else digits
    x[!is.na(x) & abs(x) < 0.5 * 10^-d] <- 0
    tab[[j]] <- ifelse(is.na(x), "", formatC(x, format = "f", digits = d, big.mark = ","))
  }
  tab
}

# First column left, all others right
ap_align <- function(tab) paste0("l", strrep("r", ncol(tab) - 1))

# Plan table with a row of totals (only for columns that can be added up).
ap_total_row <- function(tab) {
  no_sum <- c("Workers", "Cumulative production", "Cumulative net demand", "Units per worker (K n)")
  total <- tab[1, , drop = FALSE]
  for (j in seq_along(tab)) {
    total[[j]] <- if (!is.numeric(tab[[j]])) "Total" else if (names(tab)[j] %in% no_sum) NA else sum(tab[[j]])
  }
  rbind(tab, total)
}

# ---- Plan evaluation ------------------------------------------------------------------

# Units one worker makes in each period. With round_units = TRUE K n is rounded
# to 4 digits (2.931, 3.517, ...) as in the book's and slides' tables.
ap_units_per_worker <- function(s) if (isTRUE(s$round_units)) signif(s$kn, 4) else s$kn

# Regular-time output of whole workers; whole units when round_units = TRUE.
ap_output <- function(s, W, idx = seq_len(s$n)) {
  P <- W * ap_units_per_worker(s)[idx]
  if (isTRUE(s$round_units)) round(P) else P
}

# Smallest whole workforce that covers "need" (cumulative units needed in the
# periods idx). The ratio is rounded up. With round_units = TRUE the ratio is
# first written with two decimals, so 46.003 workers become 46 as in the slides.
ap_whole_workers <- function(s, need, idx) {
  w <- max(0, need / cumsum(ap_units_per_worker(s)[idx]))
  if (!isTRUE(s$round_units)) return(ceiling(w - 1e-7))
  w <- ceiling(round(w, 2) - 1e-7)
  while (any(cumsum(ap_output(s, w, idx)) < need - 1e-6)) w <- w + 1
  w
}

# Order of the cost items in tables and graphs
ap_item_order <- c("Hiring", "Firing", "Holding", "Regular time", "Overtime", "Subcontracting", "Idle time")

# Cost of each item for a plan.
ap_cost_items <- function(s, W, H, F, inv, regular_units, overtime = NULL,
                          subcontract = NULL, idle = NULL) {
  c <- s$costs
  regular <- if (identical(c$reg_basis, "worker_day")) c$reg * sum(W * s$days) else c$reg * sum(regular_units)
  items <- c("Hiring" = c$hire * sum(H), "Firing" = c$fire * sum(F),
             "Holding" = c$hold * sum(pmax(inv, 0)), "Regular time" = regular)
  if (!is.null(overtime)) items["Overtime"] <- c$ot * sum(overtime)
  if (!is.null(subcontract)) items["Subcontracting"] <- c$sc * sum(subcontract)
  if (!is.null(idle)) items["Idle time"] <- c$idle * sum(idle)
  items
}

# A workforce-only plan (chase, level, mixed): production = K n_t W_t.
ap_evaluate_workforce <- function(s, W, whole = FALSE) {
  n <- s$n
  P <- if (whole) ap_output(s, W) else W * s$kn
  prevW <- c(s$W0, W[-n])
  H <- pmax(W - prevW, 0)
  F <- pmax(prevW - W, 0)
  inv <- s$I0 + cumsum(P - s$demand)
  tab <- data.frame(
    Period = s$periods, "Working days" = s$days, Demand = s$demand,
    "Net demand" = s$net, "Units per worker (K n)" = if (whole) ap_units_per_worker(s) else s$kn,
    Workers = W, Hired = H, Fired = F, Production = P,
    "Cumulative production" = cumsum(P), "Cumulative net demand" = cumsum(s$net),
    "Ending inventory" = inv, check.names = FALSE
  )
  list(table = tab, production = P, cum_production = cumsum(P), inventory = inv,
       workers = W, sources = rbind("Regular time" = P),
       costs = ap_cost_items(s, W, H, F, inv, regular_units = P),
       hired = sum(H), fired = sum(F), shortage = any(inv < -1e-6))
}

# Two versions of a workforce plan: the original (fractional) and whole workers.
ap_two_plans <- function(s, W_original, W_rounded) {
  list("Original plan" = ap_evaluate_workforce(s, W_original),
       "Whole workers (rounded up)" = ap_evaluate_workforce(s, W_rounded, whole = TRUE))
}

ap_total <- function(plan) sum(plan$costs)

ap_rounding_note <- function(plans) {
  w1 <- plans[[1]]$workers
  if (all(abs(w1 - round(w1)) < 1e-6)) {
    return("The original plan already uses whole workers, so rounding up changes nothing.")
  }
  sprintf("Whole workers: rounding up changes the total cost from %s to %s.",
          fc_fmt(ap_total(plans[[1]])), fc_fmt(ap_total(plans[[2]])))
}

# Notes that help to compare the totals with the book, slides and worksheet.
# other_plan(s) gives the whole-worker plan for the other rounding choice.
ap_compare_notes <- function(s, plan, other_plan = NULL) {
  notes <- character(0)
  total <- ap_total(plan)
  if (s$IT > 0 && s$costs$hold > 0) {
    extra <- s$costs$hold * s$IT
    notes <- c(notes, sprintf(paste("The holding cost includes %s for the required ending inventory (%s units),",
                                    "as in the book and the worksheet. Without it the whole-worker total is %s."),
                              ap_num(extra), ap_num(s$IT), fc_fmt(total - extra)))
  }
  if (!is.null(other_plan)) {
    s$round_units <- !isTRUE(s$round_units)
    other <- tryCatch(other_plan(s), error = function(e) NULL)
    if (!is.null(other) && abs(ap_total(other) - total) > 0.5) {
      workers <- unique(ap_num(range(other$workers)))
      notes <- c(notes, sprintf("%s the whole-worker plan uses %s workers and costs %s.",
                                if (s$round_units) "If production is rounded to whole units (option in Plan Setup, as in the book's and slides' tables),"
                                else "Without rounding production to whole units (option in Plan Setup),",
                                paste(workers, collapse = " to "), fc_fmt(ap_total(other))))
    }
  }
  notes
}

# ---- Graphs -----------------------------------------------------------------------------
# Base R graphics. The legend is drawn above the plot, so it never covers the data.

ap_plan_colors <- c("#2C7BB6", "#D95F02", "#1B9E77", "#7570B3")
ap_source_colors <- c("Regular time" = "#2C7BB6", "Overtime" = "#D95F02", "Subcontracting" = "#7570B3")

ap_short_names <- function(x, max_chars = 14) {
  ifelse(nchar(x) > max_chars, paste0(substr(x, 1, max_chars - 1), "…"), x)
}

# Margins, and the number of legend columns that fit in the plot width.
ap_plot_area <- function(legend, labels, max_chars = 14) {
  width <- grDevices::dev.size("in")[1]
  labels <- ap_short_names(labels, max_chars)
  turn <- max(nchar(labels)) * 0.095 > (width - 1.3) / length(labels)
  cols <- max(1, min(length(legend), floor((width - 1.2) / (max(nchar(legend)) * 0.078 + 0.45))))
  rows <- ceiling(length(legend) / cols)
  bottom <- if (turn) 1.8 + 0.42 * max(nchar(labels)) else 3
  graphics::par(mar = c(bottom, 6, 2.6 + 1.1 * rows, 1))
  list(labels = labels, las = if (turn) 2 else 1, cols = cols)
}

ap_top_legend <- function(legend, n_columns, ...) {
  graphics::legend("bottom", inset = c(0, 1), xpd = TRUE, bty = "n", ncol = n_columns, cex = 0.85, legend = legend, ...)
}

# Number axis with thousands separators and light grid lines
ap_y_axis <- function(ylab) {
  at <- pretty(graphics::par("usr")[3:4])
  graphics::axis(2, at = at, labels = ap_num(at), las = 1, cex.axis = 0.85)
  graphics::mtext(ylab, side = 2, line = 4.6, cex = 0.9)
  graphics::abline(h = at, col = "#E5E5E5")
}

ap_title <- function(main) graphics::title(main = main, line = graphics::par("mar")[3] - 1.3, cex.main = 1.05)

# Bars by period; one row of mat = one series. line = optional line over the bars,
# room = 1.1 leaves 10% free space above the highest bar.
ap_bars <- function(mat, labels, col, ylab, main, stacked = FALSE, line = NULL, line_label = NULL,
                    room = 1.04, max_chars = 14) {
  area <- ap_plot_area(c(rownames(mat), line_label), labels, max_chars)
  top <- if (stacked) colSums(mat) else mat
  yr <- range(0, top, line)
  if (diff(yr) == 0) yr <- c(0, 1)
  draw <- function(add) {
    graphics::barplot(mat, beside = !stacked, col = col, border = NA, ylim = yr * room, axes = FALSE,
                      add = add, space = if (stacked) 0.4 else c(0, 0.5), names.arg = rep("", ncol(mat)))
  }
  draw(FALSE)
  ap_y_axis(ylab)
  mid <- draw(TRUE)
  if (!stacked) mid <- colMeans(mid)
  graphics::axis(1, at = mid, labels = area$labels, las = area$las, tick = FALSE, line = -0.6, cex.axis = 0.85)
  graphics::abline(h = 0, col = "#3B3B3B")
  if (!is.null(line)) {
    graphics::lines(mid, line, type = "o", pch = 19, lwd = 2, col = "#3B3B3B")
    ap_top_legend(c(rownames(mat), line_label), area$cols, col = c(col, "#3B3B3B"),
                  pch = c(rep(15, nrow(mat)), 19), lty = c(rep(NA, nrow(mat)), 1), pt.cex = 1.2)
  } else {
    ap_top_legend(rownames(mat), area$cols, col = col, pch = 15, pt.cex = 1.4)
  }
  ap_title(main)
  invisible(mid)
}

# Lines by period; one row of mat = one series.
ap_lines <- function(mat, labels, col, ylab, main, lty = seq_len(nrow(mat)), vlines = NULL) {
  n <- ncol(mat)
  area <- ap_plot_area(rownames(mat), labels)
  graphics::plot(NA, xlim = c(0.8, n + 0.2), ylim = range(0, mat) * 1.04, axes = FALSE, xlab = "", ylab = "")
  ap_y_axis(ylab)
  if (length(vlines)) graphics::abline(v = vlines, lty = 3, col = "#7570B3")
  graphics::axis(1, at = seq_len(n), labels = area$labels, las = area$las, cex.axis = 0.85)
  graphics::box(col = "#E5E5E5")
  pch <- c(19, 17, 15, 18, 25, 8)[(seq_len(nrow(mat)) - 1) %% 6 + 1]
  for (i in seq_len(nrow(mat))) {
    graphics::lines(seq_len(n), mat[i, ], type = "o", col = col[i], lty = lty[i], pch = pch[i], lwd = 2)
  }
  ap_top_legend(rownames(mat), area$cols, col = col, lty = lty, pch = pch, lwd = 2)
  ap_title(main)
}

ap_plot_cumulative <- function(s, plans, vlines = NULL) {
  mat <- do.call(rbind, c(list("Cumulative net demand" = cumsum(s$net)),
                          lapply(plans, function(p) cumsum(p$production))))
  ap_lines(mat, s$periods, col = c("#3B3B3B", ap_plan_colors[seq_along(plans)]),
           ylab = "Cumulative units", main = "Cumulative production vs. cumulative net demand", vlines = vlines)
}

ap_plot_inventory <- function(s, plans) {
  mat <- do.call(rbind, lapply(plans, function(p) p$inventory))
  mat[abs(mat) < 1e-6] <- 0
  ap_bars(mat, s$periods, ap_plan_colors[seq_along(plans)], ylab = "Units",
          main = "Ending inventory by period")
}

ap_plot_costs <- function(plans) {
  items <- intersect(ap_item_order, unlist(lapply(plans, function(p) names(p$costs))))
  mat <- do.call(rbind, lapply(plans, function(p) {
    v <- p$costs[items]
    v[is.na(v)] <- 0
    c(v, sum(v))
  }))
  used <- colSums(mat) > 0 | seq_len(ncol(mat)) == ncol(mat)
  colnames(mat) <- c(items, "Total")
  mat <- mat[, used, drop = FALSE]
  ap_bars(mat, colnames(mat), ap_plan_colors[seq_along(plans)], ylab = "Cost", main = "Cost of each item")
}

# Workers in every period with the hires (+) and fires (-) written on the bars
ap_plot_workforce <- function(s, plan, name) {
  W <- c(s$W0, plan$workers)
  change <- diff(W)
  area <- ap_plot_area(c("Workers", "+ hired", "- fired"), c("Start", s$periods))
  mid <- graphics::barplot(W, col = c("#9DB4CF", rep("#2C7BB6", s$n)), border = NA, axes = FALSE,
                           ylim = c(0, max(W, 1) * 1.15), space = 0.4)
  ap_y_axis("Workers")
  graphics::barplot(W, col = c("#9DB4CF", rep("#2C7BB6", s$n)), border = NA, axes = FALSE, space = 0.4, add = TRUE)
  graphics::axis(1, at = mid, labels = area$labels, las = area$las, tick = FALSE, line = -0.6, cex.axis = 0.85)
  graphics::abline(h = 0, col = "#3B3B3B")
  show <- abs(change) > 1e-6
  if (any(show)) {
    graphics::text(mid[-1][show], W[-1][show], pos = 3, offset = 0.3, font = 2, cex = if (s$n > 8) 0.7 else 0.85,
                   labels = paste0(ifelse(change > 0, "+", "-"), ap_num(abs(change), 1))[show],
                   col = ifelse(change > 0, "#1B9E77", "#D95F02")[show])
  }
  ap_top_legend(c("Workers", "+ hired", "- fired"), area$cols, col = c("#2C7BB6", "#1B9E77", "#D95F02"),
                pch = 15, pt.cex = 1.4)
  ap_title(paste0("Workforce: ", name))
}

# Regular time, overtime and subcontracting as stacked bars with the net demand
ap_plot_production <- function(s, plan, name) {
  src <- plan$sources
  src[src < 1e-6] <- 0
  keep <- rowSums(src) > 0 | seq_len(nrow(src)) == 1
  src <- src[keep, , drop = FALSE]
  ap_bars(src, s$periods, ap_source_colors[rownames(src)], ylab = "Units", stacked = TRUE,
          line = pmax(s$net, 0), line_label = "Net demand", main = paste0("Production: ", name))
}

# Workers needed until each period; the highest bar of a segment sets the workforce.
ap_plot_ratio <- function(s, ratio, critical, main) {
  mat <- rbind("Workers needed up to this period" = pmax(ratio, 0))
  area <- ap_plot_area(c(rownames(mat), "Critical period"), s$periods)
  col <- ifelse(seq_len(s$n) %in% critical, "#D95F02", "#9DB4CF")
  mid <- graphics::barplot(mat[1, ], col = col, border = NA, axes = FALSE, space = 0.4,
                           ylim = c(0, max(mat, 1) * 1.15))
  ap_y_axis("Workers")
  graphics::barplot(mat[1, ], col = col, border = NA, axes = FALSE, space = 0.4, add = TRUE)
  graphics::text(mid, mat[1, ], ap_num(mat[1, ]), pos = 3, offset = 0.3, cex = if (s$n > 8) 0.7 else 0.85)
  graphics::axis(1, at = mid, labels = area$labels, las = area$las, tick = FALSE, line = -0.6, cex.axis = 0.85)
  graphics::abline(h = 0, col = "#3B3B3B")
  ap_top_legend(c(rownames(mat), "Critical period"), area$cols, col = c("#9DB4CF", "#D95F02"), pch = 15, pt.cex = 1.4)
  ap_title(main)
}

# ---- Shared results area for the plan modules -------------------------------------------

ap_setup_info_ui <- function(ns) {
  tagList(uiOutput(ns("setup_info")), hr())
}

# extra = graphs or tables that only one module has
ap_results_ui <- function(ns, method = NULL, extra = NULL) {
  tagList(
    h3(textOutput(ns("headline"))),
    uiOutput(ns("notes")),
    h4("Cost of each item"),
    div(style = "overflow-x: auto;", tableOutput(ns("costs"))),
    plotOutput(ns("cost_plot"), height = "320px"),
    plotOutput(ns("cum_plot"), height = "380px"),
    plotOutput(ns("inv_plot"), height = "320px"),
    extra,
    h4("Plan by period"),
    uiOutput(ns("plan_tabs")),
    downloadButton(ns("download"), "Download the plans (CSV)"),
    br(), br(),
    if (!is.null(method)) wellPanel(h4("Method"), withMathJax(method))
  )
}

ap_setup_info <- function(s) {
  div(class = "text-muted",
      p(sprintf("Data: %d periods, K = %.5f, starting workforce %s, starting inventory %s, ending inventory %s.",
                s$n, s$K, ap_num(s$W0), ap_num(s$I0), ap_num(s$IT))),
      p("Change the data, K and costs in Aggregate Planning → Plan Setup."))
}

# res() returns list(title, plans = named list of plan objects, notes, changes (optional))
# A plan object has: table, production (total supply per period), costs (named
# vector), inventory, workers (or NULL) and sources (units by source and period)
ap_results_server <- function(input, output, session, setup, res, prefix) {
  ns <- session$ns
  max_plans <- 4
  # The message of a wrong input is shown once (headline), not under every output.
  quiet <- reactive(ap_quiet(res()))

  output$setup_info <- renderUI(ap_setup_info(ap_quiet(setup())))

  output$headline <- renderText({
    r <- res()
    totals <- vapply(r$plans, ap_total, numeric(1))
    paste0(r$title, " — total cost: ",
           paste(sprintf("%s: %s", names(totals), fc_fmt(totals)), collapse = " | "))
  })

  output$notes <- renderUI({
    notes <- quiet()$notes
    if (length(notes) == 0) return(NULL)
    div(class = "text-muted", lapply(notes, p))
  })

  output$costs <- renderTable({
    r <- quiet()
    items <- intersect(ap_item_order, unlist(lapply(r$plans, function(p) names(p$costs))))
    tab <- data.frame(Item = c(items, "Total cost"), check.names = FALSE)
    for (nm in names(r$plans)) {
      v <- r$plans[[nm]]$costs[items]
      v[is.na(v)] <- 0
      tab[[nm]] <- fc_fmt(c(v, sum(v)))
    }
    tab
  }, align = function() paste0("l", strrep("r", length(quiet()$plans))))

  output$cost_plot <- renderPlot(execOnResize = TRUE, ap_plot_costs(quiet()$plans))
  output$cum_plot <- renderPlot(execOnResize = TRUE, {
    r <- quiet()
    ap_plot_cumulative(setup(), r$plans, vlines = r$changes)
  })
  output$inv_plot <- renderPlot(execOnResize = TRUE, ap_plot_inventory(setup(), quiet()$plans))

  output$plan_tabs <- renderUI({
    r <- quiet()
    tabs <- lapply(seq_along(r$plans), function(i) {
      tabPanel(names(r$plans)[i],
               div(style = "overflow-x: auto;", tableOutput(ns(paste0("plan_table_", i)))),
               fluidRow(
                 if (!is.null(r$plans[[i]]$workers)) {
                   column(6, plotOutput(ns(paste0("plan_workers_", i)), height = "320px"))
                 },
                 column(6, plotOutput(ns(paste0("plan_production_", i)), height = "320px"))
               ))
    })
    do.call(tabsetPanel, c(tabs, id = ns("plan_tab"), selected = isolate(input$plan_tab)))
  })

  lapply(seq_len(max_plans), function(k) {
    plan <- reactive({
      req(k <= length(quiet()$plans))
      quiet()$plans[[k]]
    })
    output[[paste0("plan_table_", k)]] <- renderTable(ap_format_table(ap_total_row(plan()$table)),
                                                            align = function() ap_align(plan()$table))
    output[[paste0("plan_workers_", k)]] <- renderPlot(execOnResize = TRUE, {
      req(!is.null(plan()$workers))
      ap_plot_workforce(setup(), plan(), names(quiet()$plans)[k])
    })
    output[[paste0("plan_production_", k)]] <- renderPlot(execOnResize = TRUE, {
      ap_plot_production(setup(), plan(), names(quiet()$plans)[k])
    })
  })

  output$download <- downloadHandler(
    filename = function() paste0(prefix, "_plans.csv"),
    content = function(file) {
      r <- res()
      out <- do.call(rbind, lapply(names(r$plans), function(nm) {
        cbind(Plan = nm, r$plans[[nm]]$table)
      }))
      utils::write.csv(out, file, row.names = FALSE)
    }
  )
}
