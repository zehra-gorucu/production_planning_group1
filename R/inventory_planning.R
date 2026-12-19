# ================================================================
# ASSIGNMENT 5 - INVENTORY PLANNING
# Production Planning Group 1
# ================================================================

library(shiny)

# ================================================================
# 1. COMMON FUNCTIONS
# ================================================================

ip_check <- function(condition, message) {
  if (!isTRUE(condition)) {
    stop(message, call. = FALSE)
  }
}

ip_num <- function(x, label, positive = FALSE) {
  
  value <- suppressWarnings(
    as.numeric(as.character(x))
  )
  
  ip_check(
    length(value) > 0 &&
      !anyNA(value),
    paste(label, "is missing. Enter a number.")
  )

  ip_check(
    all(is.finite(value)),
    paste(label, "must be a finite number.")
  )

  ip_check(
    all(value >= 0),
    paste(label, "cannot be negative.")
  )
  
  if (positive) {
    ip_check(
      all(value > 0),
      paste(label, "must be greater than zero.")
    )
  }
  
  value
}

ip_ceil <- function(x) {
  ifelse(
    x > 0 & x < 1,
    1,
    ceiling(x - 1e-10)
  )
}

ip_fmt <- function(x, digits = 2) {
  
  formatC(
    x,
    format = "f",
    digits = digits,
    big.mark = ","
  )
}

ip_periods <- function(days) {
  
  ip_check(
    is.finite(days) &&
      days > 0 &&
      days <= 366 &&
      days == floor(days),
    "Working days must be a whole number from 1 to 366."
  )
  
  c(
    day = days,
    week = 52,
    month = 12,
    year = 1
  )
}

ip_read <- function(file, sheet = 1) {
  
  ip_check(
    !is.null(file),
    "Please upload an Excel or CSV file."
  )
  
  ext <- tolower(
    tools::file_ext(file$name)
  )
  
  if (ext %in% c("xlsx", "xls")) {
    
    ip_check(
      requireNamespace("readxl", quietly = TRUE),
      "Install the readxl package to read Excel files."
    )
    
    df <- as.data.frame(
      readxl::read_excel(
        file$datapath,
        sheet = sheet,
        col_types = "text"
      )
    )
    
  } else if (ext == "csv") {
    
    first_line <- readLines(
      file$datapath,
      n = 1,
      warn = FALSE
    )
    
    separator <- if (
      grepl(";", first_line, fixed = TRUE)
    ) ";" else ","
    
    # Files saved by Excel on a Turkish Windows are not UTF-8 (code page
    # 1254); reading them as UTF-8 would silently drop rows.
    raw_lines <- readLines(
      file$datapath,
      warn = FALSE,
      encoding = "bytes"
    )

    encoding <- if (
      all(validUTF8(raw_lines))
    ) "UTF-8-BOM" else "CP1254"

    df <- read.csv(
      file$datapath,
      sep = separator,
      check.names = FALSE,
      colClasses = "character",
      stringsAsFactors = FALSE,
      fileEncoding = encoding
    )

    # Local number formats: "2,5" (decimal comma) in ';' files and
    # "1,200" (thousands separator) in ',' files become plain numbers.
    num_like <- function(x) {
      x <- trimws(x)
      if (separator == ";") {
        sub("^(-?[0-9]*),([0-9]+)$", "\\1.\\2", x)
      } else {
        gsub("(?<=[0-9]),(?=[0-9]{3}(\\D|$))", "", x, perl = TRUE)
      }
    }

    df[] <- lapply(df, num_like)

  } else {

    stop("Supported file types are CSV, XLS and XLSX.")
  }

  # Drop completely empty rows (";;" lines, formatted blank Excel rows).
  if (nrow(df) > 0) {
    filled <- !is.na(as.matrix(df)) &
      nzchar(trimws(as.matrix(df)))
    df <- df[rowSums(filled) > 0, , drop = FALSE]
  }

  ip_check(
    nrow(df) > 0 && ncol(df) >= 2,
    "The uploaded file must include headers and data."
  )
  
  ip_check(
    !anyDuplicated(names(df)),
    "Column names must be unique."
  )
  
  df
}

# One-sentence policy summary shared by the EOQ, EPQ and discount modules,
# e.g. "Order 200 units when the stock falls to 75 units; this happens
# about every 4 weeks." When the lead time is longer than the cycle, the
# trigger on hand is R - n Q and the n orders on the way are named.
ip_policy_sentence <- function(item, verb, Q, R, outstanding, cycle,
                               time_unit, cost, price = NULL) {

  on_hand <- R - outstanding * Q

  sentence <- sprintf(
    "%s: %s %s units%s when the stock on hand falls to %s units",
    item,
    verb,
    ip_fmt(Q, 0),
    if (is.null(price)) "" else paste0(" at ", ip_fmt(price), " per unit"),
    ip_fmt(on_hand, 0)
  )

  if (outstanding > 0) {
    sentence <- paste0(
      sentence,
      sprintf(
        " (%s %s already on the way; inventory position %s units)",
        outstanding,
        if (outstanding == 1) "order is" else "orders are",
        ip_fmt(R, 0)
      )
    )
  }

  paste0(
    sentence,
    sprintf(
      "; this happens about every %s %s(s) and costs %s per year.",
      ip_fmt(cycle),
      time_unit,
      ip_fmt(cost)
    )
  )
}

ip_csv <- function(df, file) {
  
  for (i in which(
    vapply(df, is.character, logical(1))
  )) {
    
    unsafe <- grepl(
      "^[[:space:]]*[=+@-]",
      df[[i]]
    )
    
    df[[i]][unsafe] <- paste0(
      "'",
      df[[i]][unsafe]
    )
  }
  
  write.csv(
    df,
    file,
    row.names = FALSE,
    na = "",
    fileEncoding = "UTF-8"
  )
}

# ================================================================
# 2. ABC ANALYSIS
# ================================================================

ip_abc <- function(code, demand, cost, a, b) {
  
  code <- trimws(as.character(code))
  
  ip_check(
    length(code) > 0 &&
      !anyNA(code) &&
      all(nzchar(code)),
    "Every item must have an item code."
  )
  
  ip_check(
    !anyDuplicated(code),
    "Item codes must be unique."
  )
  
  ip_check(
    0 < a && a < b && b < 100,
    "Class limits must satisfy 0 < A < B < 100."
  )
  
  demand <- ip_num(
    demand,
    "Annual demand"
  )
  
  cost <- ip_num(
    cost,
    "Unit cost"
  )
  
  result <- data.frame(
    Item = code,
    Annual_demand = demand,
    Unit_cost = cost,
    Annual_value = demand * cost,
    stringsAsFactors = FALSE
  )
  
  total <- sum(result$Annual_value)
  
  ip_check(
    is.finite(total) && total > 0,
    "Total annual dollar volume must be positive."
  )
  
  result <- result[
    order(
      -result$Annual_value,
      result$Item
    ),
  ]
  
  result$Rank <- seq_len(nrow(result))
  
  result$Share_pct <-
    100 * result$Annual_value / total
  
  result$Cumulative_value <-
    cumsum(result$Annual_value)
  
  result$Cumulative_pct <-
    cumsum(result$Share_pct)
  
  previous_percentage <- c(
    0,
    head(result$Cumulative_pct, -1)
  )
  
  result$Class <- ifelse(
    previous_percentage < a - 1e-9,
    "A",
    ifelse(
      previous_percentage < b - 1e-9,
      "B",
      "C"
    )
  )
  
  result <- result[, c(
    "Rank",
    "Item",
    "Annual_demand",
    "Unit_cost",
    "Annual_value",
    "Share_pct",
    "Cumulative_value",
    "Cumulative_pct",
    "Class"
  )]
  
  rownames(result) <- NULL
  
  result
}

# ================================================================
# 3. EOQ AND EPQ CALCULATIONS
# ================================================================

ip_lot <- function(
    D,
    K,
    h,
    cost,
    lead,
    safety,
    P = Inf,
    custom_q = NULL
) {
  
  ip_check(
    D > 0 && K > 0 && h > 0,
    "Demand, ordering cost and holding cost must be positive."
  )
  
  ip_check(
    P > D,
    "Production rate P must exceed demand rate."
  )
  
  factor <- 1 - D / P
  
  optimal_q <- sqrt(
    (2 * D * K) / (h * factor)
  )
  
  calculate_policy <- function(Q, S, R) {
    
    cycle <- Q / D
    
    orders <- D / Q
    
    # Orders already on the way when a new order is placed:
    # floor(tau / T), as in Nahmias (R = lambda * tau - floor(tau / T) * Q)
    outstanding <- floor(
      lead / cycle + 1e-10
    )
    
    on_hand_trigger <-
      R - outstanding * Q
    
    effective_safety <- max(
      S,
      R - D * lead
    )
    
    maximum_inventory <-
      Q * factor + effective_safety
    
    average_inventory <-
      Q * factor / 2 + effective_safety
    
    ordering_cost <- K * D / Q
    
    holding_cost <- h * average_inventory
    
    purchase_cost <- D * cost
    
    relevant_cost <-
      ordering_cost + holding_cost
    
    total_cost <-
      relevant_cost + purchase_cost
    
    data.frame(
      Quantity = Q,
      Safety_stock = S,
      Effective_buffer = effective_safety,
      Reorder_point = R,
      Outstanding_orders = outstanding,
      On_hand_trigger = on_hand_trigger,
      Orders_per_year = orders,
      Cycle_years = cycle,
      Uptime_years = Q / P,
      Downtime_years = cycle - Q / P,
      Maximum_inventory = maximum_inventory,
      Average_inventory = average_inventory,
      Annual_ordering_cost = ordering_cost,
      Annual_holding_cost = holding_cost,
      Annual_purchase_cost = purchase_cost,
      Annual_relevant_cost = relevant_cost,
      Total_annual_cost = total_cost
    )
  }
  
  continuous <- calculate_policy(
    optimal_q,
    safety,
    D * lead + safety
  )
  
  rounded <- calculate_policy(
    ip_ceil(optimal_q),
    ip_ceil(safety),
    ip_ceil(D * lead + ip_ceil(safety))
  )
  
  result <- data.frame(
    Policy = c(
      "Optimal continuous",
      "Rounded optimal"
    ),
    rbind(continuous, rounded)
  )
  
  if (!is.null(custom_q)) {
    
    custom_q <- ip_num(
      custom_q,
      "Custom quantity",
      TRUE
    )
    
    manual <- calculate_policy(
      custom_q,
      safety,
      D * lead + safety
    )
    
    manual_rounded <- calculate_policy(
      ip_ceil(custom_q),
      ip_ceil(safety),
      ip_ceil(D * lead + ip_ceil(safety))
    )
    
    result <- rbind(
      result,
      data.frame(
        Policy = c(
          "Manual quantity",
          "Rounded manual"
        ),
        rbind(manual, manual_rounded)
      )
    )
  }
  
  result$Extra_cost_vs_optimum <-
    result$Total_annual_cost -
    result$Total_annual_cost[1]
  
  rownames(result) <- NULL
  
  result
}

# ================================================================
# 4. ALL-UNITS QUANTITY DISCOUNT
# ================================================================

ip_discount <- function(
    D,
    K,
    lower,
    price,
    rate = NULL,
    h = NULL,
    safety = 0,
    lead = 0
) {
  
  lower <- ip_num(
    lower,
    "Minimum order quantities"
  )
  
  price <- ip_num(
    price,
    "Unit prices",
    TRUE
  )
  
  ip_check(
    length(lower) == length(price),
    "Each price range must have a unit price."
  )
  
  ip_check(
    lower[1] %in% c(0, 1),
    "The first price range must start at 0 or 1."
  )
  
  ip_check(
    all(lower == floor(lower)) &&
      all(diff(lower) > 0),
    "Price breaks must be strictly increasing whole numbers."
  )
  
  lower[1] <- 1
  
  ip_check(
    all(diff(lower) > 0),
    "Each price range must contain at least one unit."
  )
  
  ip_check(
    all(diff(price) <= 0),
    "Unit prices must decrease or remain constant."
  )
  
  upper <- c(
    lower[-1] - 1,
    Inf
  )
  
  holding <- if (is.null(rate)) {
    
    rep(h, length(price))
    
  } else {
    
    rate * price
  }
  
  ip_check(
    all(is.finite(holding)) &&
      all(holding > 0),
    "Holding costs must be positive."
  )
  
  eoq <- sqrt(
    2 * D * K / holding
  )
  
  realizable <- ifelse(
    eoq >= lower & eoq < upper + 1,
    "Yes",
    "No"
  )
  
  candidate <- pmax(
    lower,
    pmin(
      upper,
      ip_ceil(eoq)
    )
  )
  
  reorder <- ip_ceil(
    D * lead + ip_ceil(safety)
  )
  
  effective_safety <-
    reorder - D * lead
  
  ordering_cost <-
    D * K / candidate
  
  holding_cost <-
    holding * (
      candidate / 2 + effective_safety
    )
  
  purchase_cost <-
    D * price
  
  total_cost <-
    ordering_cost +
    holding_cost +
    purchase_cost
  
  result <- data.frame(
    Minimum_quantity = lower,
    Maximum_quantity = upper,
    Unit_price = price,
    Annual_holding_cost_per_unit = holding,
    EOQ = eoq,
    Realizable = realizable,
    Candidate_quantity = candidate,
    Safety_stock = ip_ceil(safety),
    Reorder_point = reorder,
    Orders_per_year = D / candidate,
    Annual_ordering_cost = ordering_cost,
    Annual_holding_cost = holding_cost,
    Annual_purchase_cost = purchase_cost,
    Total_annual_cost = total_cost
  )
  
  result$Selected <- ifelse(
    seq_len(nrow(result)) ==
      which.min(total_cost),
    "BEST",
    ""
  )
  
  result$Extra_cost <-
    total_cost - min(total_cost)
  
  result
}

# ================================================================
# 5. SINGLE PERIOD - NEWSVENDOR MODEL
# ================================================================

ip_news <- function(
    cost,
    sell,
    salvage,
    penalty,
    starting,
    mu = NULL,
    sd = NULL,
    demand = NULL,
    probability = NULL
) {
  
  co <- cost - salvage
  
  cu <- sell - cost + penalty
  
  ip_check(
    co > 0,
    "Unit cost must exceed salvage value."
  )
  
  ip_check(
    cu > 0,
    "The underage cost must be positive."
  )
  
  critical_ratio <- cu / (cu + co)
  
  if (is.null(demand)) {
    
    mu <- ip_num(
      mu,
      "Mean demand"
    )
    
    sd <- ip_num(
      sd,
      "Standard deviation",
      TRUE
    )
    
    optimal_stock <- max(
      0,
      qnorm(
        critical_ratio,
        mean = mu,
        sd = sd
      )
    )
    
    expected_loss <- function(stock) {
      
      z <- (stock - mu) / sd
      
      overage <-
        (stock - mu) * pnorm(z) +
        sd * dnorm(z)
      
      shortage <-
        (mu - stock) * pnorm(
          z,
          lower.tail = FALSE
        ) +
        sd * dnorm(z)
      
      c(overage, shortage)
    }
    
    grid <- seq(
      0,
      max(
        mu + 4 * sd,
        starting,
        optimal_stock + 1
      ),
      length.out = 300
    )
    
    distribution_table <- NULL
    
  } else {
    
    demand <- ip_num(
      demand,
      "Demand outcomes"
    )
    
    probability <- ip_num(
      probability,
      "Probabilities"
    )
    
    ip_check(
      length(demand) == length(probability),
      "Every demand outcome must have a probability."
    )
    
    ip_check(
      abs(sum(probability) - 1) < 0.005,
      "The probabilities must sum to 1."
    )
    
    index <- order(demand)
    
    demand <- demand[index]
    
    probability <-
      probability[index] / sum(probability)
    
    cumulative <- cumsum(probability)
    
    optimal_stock <- demand[
      which(
        probability > 0 &
          cumulative >= critical_ratio - 1e-12
      )[1]
    ]
    
    mu <- sum(
      demand * probability
    )
    
    expected_loss <- function(stock) {
      
      overage <- sum(
        probability *
          pmax(stock - demand, 0)
      )
      
      shortage <- sum(
        probability *
          pmax(demand - stock, 0)
      )
      
      c(overage, shortage)
    }
    
    grid <- sort(
      unique(
        c(
          0,
          demand,
          starting,
          ceiling(optimal_stock),
          max(demand, starting) + 1
        )
      )
    )
    
    distribution_table <- data.frame(
      Demand = demand,
      Probability = probability,
      Cumulative_probability = cumulative
    )
  }
  
  order_quantity <- max(
    0,
    optimal_stock - starting
  )
  
  quantities <- c(
    order_quantity,
    ip_ceil(order_quantity)
  )
  
  stock <- starting + quantities
  
  losses <- vapply(
    stock,
    expected_loss,
    numeric(2)
  )
  
  expected_overage <- losses[1, ]
  
  expected_shortage <- losses[2, ]
  
  expected_sales <-
    mu - expected_shortage
  
  mismatch_cost <-
    co * expected_overage +
    cu * expected_shortage
  
  purchase_cost <-
    cost * quantities
  
  expected_profit <-
    sell * expected_sales +
    salvage * expected_overage -
    penalty * expected_shortage -
    purchase_cost
  
  result <- data.frame(
    Policy = c(
      "Continuous",
      "Rounded"
    ),
    Overage_cost = co,
    Underage_cost = cu,
    Critical_ratio = critical_ratio,
    Optimal_stock = optimal_stock,
    Starting_inventory = starting,
    Order_quantity = quantities,
    Available_inventory = stock,
    Expected_sales = expected_sales,
    Expected_leftover = expected_overage,
    Expected_lost_sales = expected_shortage,
    Purchase_cost = purchase_cost,
    Expected_mismatch_cost = mismatch_cost,
    Expected_profit = expected_profit
  )
  
  curve <- vapply(
    grid,
    function(q) {
      
      loss <- expected_loss(q)
      
      co * loss[1] + cu * loss[2]
    },
    numeric(1)
  )
  
  list(
    table = result,
    distribution = distribution_table,
    grid = grid,
    curve = curve
  )
}

# ================================================================
# 6. INVENTORY PLANNING MENU
# ================================================================

ip_methods <- c(
  abc = "ABC Analysis",
  eoq = "EOQ and Reorder Point",
  epq = "Production Lot Size (EPQ)",
  discount = "All-Units Quantity Discount",
  news = "Single Period (Newsvendor)"
)

inventory_menu <- function() {
  
  panels <- lapply(
    names(ip_methods),
    function(k) {
      
      tabPanel(
        ip_methods[[k]],
        ip_ui(
          paste0("inventory_", k),
          k
        )
      )
    }
  )
  
  do.call(
    navbarMenu,
    c(
      list("Inventory Planning"),
      panels
    )
  )
}

inventory_server <- function() {
  
  for (k in names(ip_methods)) {
    
    ip_server(
      paste0("inventory_", k),
      k
    )
  }
}

# ================================================================
# 7. USER INTERFACE
# ================================================================

ip_ui <- function(id, k) {
  
  ns <- NS(id)
  
  num <- function(
    key,
    label,
    value,
    min = 0,
    step = "any"
  ) {
    
    numericInput(
      ns(key),
      label,
      value = value,
      min = min,
      step = step
    )
  }
  
  unit <- function(
    key,
    title,
    default
  ) {
    
    selectInput(
      ns(key),
      title,
      choices = c(
        "day",
        "week",
        "month",
        "year"
      ),
      selected = default
    )
  }
  
  lot <- k %in% c(
    "eoq",
    "epq",
    "discount"
  )
  
  sidebarLayout(
    
    sidebarPanel(
      
      h3(ip_methods[[k]]),
      
      hr(),
      
      # ----------------------------------------------------------
      # ABC INPUTS
      # ----------------------------------------------------------
      
      if (k == "abc") {
        
        tagList(
          
          num(
            "a",
            "Class A cutoff (%)",
            80
          ),
          
          num(
            "b",
            "Class B cumulative cutoff (%)",
            95
          ),
          
          helpText(
            "The item crossing a cutoff remains",
            "in the class in which it started."
          ),
          
          radioButtons(
            ns("source"),
            "Data source",
            choices = c(
              "Editable table" = "manual",
              "Upload Excel or CSV" = "upload"
            )
          )
        )
        
      } else {
        
        checkboxInput(
          ns("import"),
          "Load item data from Excel or CSV",
          FALSE
        )
      },
      
      # ----------------------------------------------------------
      # FILE UPLOAD
      # ----------------------------------------------------------
      
      conditionalPanel(
        
        if (k == "abc") {
          "input.source == 'upload'"
        } else {
          "input.import"
        },
        
        ns = ns,
        
        fileInput(
          ns("file"),
          "Upload item file",
          accept = c(
            ".csv",
            ".xlsx",
            ".xls"
          )
        ),
        
        num(
          "sheet",
          "Excel sheet number",
          1,
          1,
          1
        ),
        
        uiOutput(ns("columns")),
        
        if (k != "abc") {
          
          tagList(
            
            actionButton(
              ns("load"),
              "Load selected item"
            ),
            
            helpText(
              "Select the columns and item row.",
              "All imported values remain editable."
            ),
            
            textOutput(ns("loaded"))
          )
        },
        
        downloadButton(
          ns("template"),
          "Download example CSV"
        )
      ),
      
      # ----------------------------------------------------------
      # SINGLE ITEM INPUTS
      # ----------------------------------------------------------
      
      if (k != "abc") {
        
        tagList(
          
          textInput(
            ns("item"),
            "Item code",
            "SKU-01"
          ),
          
          if (k != "discount") {
            
            num(
              "cost",
              "Unit cost",
              if (k == "news") 12 else 20
            )
          }
        )
      },
      
      # ----------------------------------------------------------
      # DEMAND AND TIME PARAMETERS
      # ----------------------------------------------------------
      
      if (lot) {
        
        tagList(
          
          hr(),
          
          h4("Demand and timing"),
          
          num(
            "d",
            "Demand per selected time unit",
            10000
          ),
          
          unit(
            "du",
            "Demand time unit",
            "year"
          ),
          
          num(
            "lead",
            if (k == "epq") {
              "Delay before production starts"
            } else {
              "Delivery lead time"
            },
            5
          ),
          
          unit(
            "lu",
            "Lead time unit",
            "day"
          ),
          
          num(
            "days",
            "Working days per year",
            250,
            1,
            1
          ),
          
          unit(
            "display",
            "Display cycle times in",
            "day"
          ),
          
          helpText(
            "One year equals the selected number",
            "of working days, 52 weeks or 12 months."
          ),
          
          if (k == "epq") {
            
            tagList(
              
              num(
                "P",
                "Production rate P",
                25000
              ),
              
              unit(
                "pu",
                "Production time unit",
                "year"
              )
            )
          },
          
          num(
            "ss",
            "Safety stock (units)",
            0
          ),
          
          hr(),
          
          h4("Cost parameters"),
          
          num(
            "K",
            if (k == "epq") {
              "Setup cost per production run"
            } else {
              "Ordering cost per order"
            },
            50
          ),
          
          radioButtons(
            ns("basis"),
            "Annual holding cost",
            choices = c(
              "Direct holding cost h" = "direct",
              "Interest rate I × unit cost" = "rate"
            ),
            selected = if (
              k == "discount"
            ) "rate" else "direct"
          ),
          
          conditionalPanel(
            "input.basis == 'direct'",
            ns = ns,
            
            num(
              "h",
              "Holding cost per unit per year",
              4
            )
          ),
          
          conditionalPanel(
            "input.basis == 'rate'",
            ns = ns,
            
            num(
              "rate",
              "Annual carrying rate (%)",
              20
            )
          ),
          
          if (k != "discount") {
            
            tagList(
              
              num(
                "cycles",
                "Number of cycles to plot",
                4,
                1,
                1
              ),
              
              checkboxInput(
                ns("tryq"),
                "Compare a manual order quantity",
                FALSE
              ),
              
              conditionalPanel(
                "input.tryq",
                ns = ns,
                
                num(
                  "q",
                  "Manual quantity",
                  600
                )
              )
            )
          }
        )
      },
      
      # ----------------------------------------------------------
      # NEWSVENDOR INPUTS
      # ----------------------------------------------------------
      
      if (k == "news") {
        
        tagList(
          
          num(
            "sell",
            "Selling price",
            25
          ),
          
          num(
            "salvage",
            "Salvage value",
            4
          ),
          
          num(
            "penalty",
            "Lost customer penalty per unit",
            0
          ),
          
          num(
            "u",
            "Starting inventory",
            0
          ),
          
          hr(),
          
          h4("Demand distribution"),
          
          radioButtons(
            ns("kind"),
            "Distribution type",
            choices = c(
              "Normal distribution" = "normal",
              "Discrete distribution" = "discrete"
            )
          ),
          
          conditionalPanel(
            "input.kind == 'normal'",
            ns = ns,
            
            num(
              "mu",
              "Mean demand",
              100
            ),
            
            num(
              "sd",
              "Standard deviation",
              20
            )
          ),
          
          conditionalPanel(
            "input.kind == 'discrete'",
            ns = ns,
            
            fileInput(
              ns("distfile"),
              "Upload demand distribution",
              accept = c(
                ".csv",
                ".xlsx",
                ".xls"
              )
            ),
            
            helpText(
              "The first column must contain demand",
              "and the second column probabilities."
            ),
            
            num(
              "dsheet",
              "Distribution sheet number",
              1,
              1,
              1
            ),
            
            actionButton(
              ns("load_dist"),
              "Load distribution into table"
            )
          )
        )
      },
      
      width = 4
    ),
    
    # ============================================================
    # MAIN RESULTS PANEL
    # ============================================================
    
    mainPanel(
      
      if (k %in% c(
        "abc",
        "discount",
        "news"
      )) {
        
        conditionalPanel(
          
          switch(
            k,
            abc = "input.source == 'manual'",
            discount = "true",
            news = "input.kind == 'discrete'"
          ),
          
          ns = ns,
          
          h4(
            switch(
              k,
              abc = "Editable item list",
              discount = "Editable price ranges",
              news = "Editable demand distribution"
            )
          ),
          
          helpText(
            switch(
              k,
              abc = paste(
                "Enter item codes, annual demand",
                "and unit costs."
              ),
              
              discount = paste(
                "Enter the minimum eligible quantity",
                "and the corresponding unit price.",
                "The final price range has no upper limit."
              ),
              
              news = paste(
                "Enter demand outcomes and probabilities.",
                "Probabilities must sum to 1."
              )
            )
          ),
          
          uiOutput(ns("editor")),
          
          actionButton(
            ns("add"),
            "Add row",
            icon = icon("plus")
          ),
          
          actionButton(
            ns("remove"),
            "Remove last row",
            icon = icon("minus")
          ),
          
          actionButton(
            ns("reset"),
            "Restore example",
            icon = icon("refresh")
          ),
          
          hr()
        )
      },
      
      h3("Recommended policy"),
      
      div(
        style = paste(
          "border-left: 5px solid #147570;",
          "background-color: #edf7f6;",
          "padding: 16px;",
          "font-size: 18px;",
          "font-weight: 600;",
          "border-radius: 5px;"
        ),
        
        textOutput(ns("summary"))
      ),
      
      br(),
      
      div(
        style = "color: #455b69; font-size: 14px;",
        textOutput(ns("note"))
      ),
      
      hr(),
      
      h4("Graphical analysis"),
      
      plotOutput(
        ns("plot"),
        height = "400px"
      ),
      
      hr(),
      
      h4(
        if (k == "abc") {
          "ABC classification results"
        } else {
          "Policy and cost comparison"
        }
      ),
      
      div(
        style = "overflow-x: auto;",
        tableOutput(ns("table"))
      ),
      
      br(),
      
      downloadButton(
        ns("download"),
        if (k == "abc") {
          "Download ABC results (CSV)"
        } else {
          "Download policy table (CSV)"
        }
      ),
      
      hr(),
      
      div(
        style = "overflow-x: auto;",
        tableOutput(ns("extra"))
      ),
      
      width = 8
    )
  )
}

# ================================================================
# 8. SERVER FUNCTIONS
# ================================================================

ip_server <- function(id, k) {
  
  force(k)
  
  moduleServer(
    
    id,
    
    function(input, output, session) {
      
      ns <- session$ns
      
      # ----------------------------------------------------------
      # DEFAULT EDITABLE TABLES
      # ----------------------------------------------------------
      
      defaults <- switch(
        
        k,
        
        abc = data.frame(
          Item = c(
            "A01",
            "B02",
            "C03",
            "D04",
            "E05",
            "F06"
          ),
          
          Annual_demand = c(
            700, 200, 100, 80, 50, 20
          ),
          
          Unit_cost = c(
            10, 8, 6, 5, 4, 2
          ),
          
          stringsAsFactors = FALSE
        ),
        
        discount = data.frame(
          Minimum_quantity = c(
            1, 500, 1000
          ),
          
          Unit_price = c(
            20, 19, 18.5
          )
        ),
        
        news = data.frame(
          Demand = c(
            60, 80, 100, 120, 140
          ),
          
          Probability = c(
            0.1, 0.2, 0.4, 0.2, 0.1
          )
        )
      )
      
      # ----------------------------------------------------------
      # DYNAMIC EDITABLE TABLE
      # ----------------------------------------------------------
      
      if (!is.null(defaults)) {
        
        rows <- reactiveVal(defaults)
        
        field <- function(i, j) {
          
          paste0(
            "cell_",
            i,
            "_",
            j
          )
        }
        
        output$editor <- renderUI({
          
          df <- rows()
          
          header <- tags$thead(
            
            tags$tr(
              
              lapply(
                names(df),
                
                function(name) {
                  
                  tags$th(
                    gsub("_", " ", name)
                  )
                }
              )
            )
          )
          
          body <- tags$tbody(
            
            lapply(
              
              seq_len(nrow(df)),
              
              function(i) {
                
                tags$tr(
                  
                  lapply(
                    
                    seq_len(ncol(df)),
                    
                    function(j) {
                      
                      key <- ns(field(i, j))
                      
                      if (k == "abc" && j == 1) {
                        
                        tags$td(
                          
                          textInput(
                            key,
                            label = NULL,
                            value = df[i, j],
                            width = "100%"
                          )
                        )
                        
                      } else {
                        
                        tags$td(
                          
                          numericInput(
                            key,
                            label = NULL,
                            value = df[i, j],
                            min = 0,
                            step = "any",
                            width = "100%"
                          )
                        )
                      }
                    }
                  )
                )
              }
            )
          )
          
          div(
            
            style = paste(
              "max-height: 350px;",
              "overflow: auto;"
            ),
            
            tags$table(
              class = "table table-bordered",
              header,
              body
            )
          )
        })
        
        current <- reactive({
          
          df <- rows()
          
          for (i in seq_len(nrow(df))) {
            
            for (j in seq_len(ncol(df))) {
              
              value <- input[[field(i, j)]]
              
              if (!is.null(value)) {
                
                df[i, j] <- value
              }
            }
          }
          
          df
        })
        
        observeEvent(input$add, {
          
          df <- current()
          
          new_row <- df[
            nrow(df),
            ,
            drop = FALSE
          ]
          
          if (k == "abc") {
            
            new_row[1, 1] <- paste0(
              "Item-",
              nrow(df) + 1
            )
            
          } else {
            
            new_row[1, 1] <-
              new_row[1, 1] + 1
          }
          
          if (k == "news") {
            
            new_row[1, 2] <- 0
          }
          
          rows(
            rbind(df, new_row)
          )
        })
        
        observeEvent(input$remove, {
          
          df <- current()
          
          if (nrow(df) > 1) {
            
            rows(
              df[
                -nrow(df),
                ,
                drop = FALSE
              ]
            )
          }
        })
        
        observeEvent(input$reset, {
          
          rows(current())
          
          rows(defaults)
        })
        
        if (k == "news") {
          
          observeEvent(input$load_dist, {
            
            tryCatch({
              
              df <- ip_read(
                input$distfile,
                input$dsheet
              )
              
              imported <- data.frame(
                
                Demand = ip_num(
                  df[[1]],
                  "Demand"
                ),
                
                Probability = ip_num(
                  df[[2]],
                  "Probabilities"
                )
              )
              
              rows(current())
              
              rows(imported)
              
              showNotification(
                "Distribution loaded successfully.",
                type = "message"
              )
              
            }, error = function(e) {
              
              showNotification(
                conditionMessage(e),
                type = "error"
              )
            })
          })
        }
      }
      
      # ----------------------------------------------------------
      # EXCEL AND CSV IMPORT
      # ----------------------------------------------------------
      
      uploaded <- reactive({
        
        req(input$file)
        
        tryCatch(
          
          ip_read(
            input$file,
            ip_num(
              input$sheet,
              "Sheet number",
              TRUE
            )
          ),
          
          error = function(e) {
            
            validate(
              need(
                FALSE,
                conditionMessage(e)
              )
            )
          }
        )
      })
      
      columns <- switch(
        
        k,
        
        abc = c(
          item = "Item code",
          d = "Annual demand",
          cost = "Unit cost"
        ),
        
        news = c(
          item = "Item code",
          cost = "Unit cost",
          sell = "Selling price",
          salvage = "Salvage value",
          penalty = "Penalty",
          u = "Starting inventory",
          mu = "Mean demand",
          sd = "Standard deviation"
        ),
        
        c(
          item = "Item code",
          d = "Demand",
          
          if (k != "discount") {
            c(cost = "Unit cost")
          },
          
          K = "Ordering cost",
          h = "Holding cost",
          rate = "Carrying rate",
          lead = "Lead time",
          ss = "Safety stock",
          
          if (k == "epq") {
            c(P = "Production rate")
          }
        )
      )
      
      output$columns <- renderUI({
        
        df <- uploaded()
        
        choices <- names(df)
        
        clean <- function(x) {
          
          gsub(
            "[^a-z0-9]",
            "",
            tolower(x)
          )
        }
        
        fields <- lapply(
          
          seq_along(columns),
          
          function(i) {
            
            key <- names(columns)[i]
            
            index <- which(
              
              clean(choices) %in%
                
                clean(
                  c(
                    key,
                    columns[i],
                    
                    if (key == "d") {
                      "Annual demand"
                    }
                  )
                )
            )
            
            selected <- if (length(index)) {
              
              choices[index[1]]
              
            } else if (
              i <= min(
                ncol(df),
                if (k == "discount") 2 else 3
              )
            ) {
              
              choices[i]
              
            } else {
              
              ""
            }
            
            selectInput(
              ns(paste0("map_", key)),
              columns[[i]],
              choices = c(
                "Skip" = "",
                choices
              ),
              selected = selected,
              selectize = FALSE
            )
          }
        )
        
        tagList(
          
          fields,
          
          if (k != "abc") {
            
            numericInput(
              ns("row"),
              paste(
                "Select item row (1 to",
                nrow(df),
                ")"
              ),
              value = 1,
              min = 1,
              max = nrow(df),
              step = 1
            )
          }
        )
      })
      
      mapped <- function(key) {
        
        column <- input[[
          paste0("map_", key)
        ]]
        
        ip_check(
          length(column) == 1 &&
            column %in% names(uploaded()),
          paste(
            "Select the column for",
            columns[[key]]
          )
        )
        
        uploaded()[[column]]
      }
      
      loaded <- reactiveVal("")
      
      output$loaded <- renderText({
        
        loaded()
      })
      
      observeEvent(input$file, {
        
        loaded("")
      })
      
      observeEvent(input$load, {
        
        tryCatch({
          
          df <- uploaded()
          
          index <- input$row
          
          ip_check(
            is.finite(index) &&
              index == floor(index) &&
              index >= 1 &&
              index <= nrow(df),
            "Select a valid item row."
          )
          
          values <- list()
          
          for (key in names(columns)) {
            
            column <- input[[
              paste0("map_", key)
            ]]
            
            if (
              is.null(column) ||
              !nzchar(column)
            ) next
            
            value <- mapped(key)[index]
            
            ip_check(
              !is.na(value) &&
                nzchar(trimws(value)),
              paste(
                "Missing value for",
                columns[[key]]
              )
            )
            
            values[[key]] <- if (
              key == "item"
            ) {
              
              as.character(value)
              
            } else {
              
              ip_num(
                value,
                columns[[key]]
              )
            }
          }
          
          ip_check(
            length(values) > 0,
            "Select at least one column."
          )
          
          for (key in names(values)) {
            
            if (key == "item") {
              
              updateTextInput(
                session,
                key,
                value = values[[key]]
              )
              
            } else {
              
              updateNumericInput(
                session,
                key,
                value = values[[key]]
              )
            }
          }
          
          loaded(
            paste(
              "Item row",
              index,
              "loaded. Verify time units and remaining fields."
            )
          )
          
        }, error = function(e) {
          
          showNotification(
            conditionMessage(e),
            type = "error"
          )
        })
      })
      
      # ----------------------------------------------------------
      # CSV TEMPLATE
      # ----------------------------------------------------------
      
      output$template <- downloadHandler(
        
        filename = function() {
          
          paste0(
            k,
            "_example.csv"
          )
        },
        
        content = function(file) {
          
          example <- list(
            item = "SKU-01",
            d = 10000,
            cost = 20,
            K = 50,
            h = 4,
            rate = 20,
            lead = 5,
            ss = 0,
            P = 25000,
            sell = 30,
            salvage = 5,
            penalty = 0,
            u = 0,
            mu = 100,
            sd = 20
          )
          
          df <- if (k == "abc") {
            
            defaults
            
          } else {
            
            as.data.frame(
              example[names(columns)]
            )
          }
          
          ip_csv(df, file)
        }
      )
      
      # ==========================================================
      # 9. MAIN CALCULATION ENGINE
      # ==========================================================
      
      calculate <- function() {
        
        num <- function(
    key,
    label,
    positive = FALSE
        ) {
          
          ip_num(
            input[[key]],
            label,
            positive
          )
        }
        
        # --------------------------------------------------------
        # ABC ANALYSIS
        # --------------------------------------------------------
        
        if (k == "abc") {
          
          if (identical(
            input$source,
            "upload"
          )) {
            
            ip_check(
              !is.null(input$file),
              "Please upload an item file."
            )
            
            ip_check(
              length(
                unique(
                  c(
                    input$map_item,
                    input$map_d,
                    input$map_cost
                  )
                )
              ) == 3,
              "Select three different columns."
            )
            
            df <- data.frame(
              Item = mapped("item"),
              Annual_demand = mapped("d"),
              Unit_cost = mapped("cost")
            )
            
          } else {
            
            df <- current()
          }
          
          tab <- ip_abc(
            df[[1]],
            df[[2]],
            df[[3]],
            num("a", "A cutoff"),
            num("b", "B cutoff")
          )
          
          counts <- table(
            factor(
              tab$Class,
              levels = c("A", "B", "C")
            )
          )
          
          class_summary <- data.frame(
            
            Class = c("A", "B", "C"),
            
            Number_of_items = as.numeric(counts),
            
            Annual_value = vapply(
              
              c("A", "B", "C"),
              
              function(x) {
                
                sum(
                  tab$Annual_value[
                    tab$Class == x
                  ]
                )
              },
              
              numeric(1)
            ),
            
            Percentage = vapply(
              
              c("A", "B", "C"),
              
              function(x) {
                
                sum(
                  tab$Share_pct[
                    tab$Class == x
                  ]
                )
              },
              
              numeric(1)
            )
          )
          
          return(
            
            list(
              
              table = tab,
              
              extra = class_summary,
              
              summary = sprintf(
                paste(
                  "Prioritize the %d class A items",
                  "accounting for %.2f%% of annual value,",
                  "then review %d B and %d C items."
                ),
                counts[1],
                sum(
                  tab$Share_pct[
                    tab$Class == "A"
                  ]
                ),
                counts[2],
                counts[3]
              ),
              
              note = paste(
                "Total annual dollar volume:",
                ip_fmt(
                  sum(tab$Annual_value)
                )
              )
            )
          )
        }
        
        # --------------------------------------------------------
        # SINGLE ITEM VALIDATION
        # --------------------------------------------------------
        
        item <- trimws(input$item)
        
        ip_check(
          nzchar(item),
          "Enter an item code."
        )
        
        if (k != "discount") {
          
          cost <- num(
            "cost",
            "Unit cost"
          )
        }
        
        # --------------------------------------------------------
        # NEWSVENDOR
        # --------------------------------------------------------
        
        if (k == "news") {
          
          normal <- identical(
            input$kind,
            "normal"
          )
          
          if (!normal) {
            
            df <- current()
          }
          
          news <- ip_news(
            
            cost = cost,
            
            sell = num(
              "sell",
              "Selling price"
            ),
            
            salvage = num(
              "salvage",
              "Salvage value"
            ),
            
            penalty = num(
              "penalty",
              "Penalty cost"
            ),
            
            starting = num(
              "u",
              "Starting inventory"
            ),
            
            mu = if (normal) {
              num("mu", "Mean demand")
            },
            
            sd = if (normal) {
              num(
                "sd",
                "Standard deviation",
                TRUE
              )
            },
            
            demand = if (!normal) {
              df[[1]]
            },
            
            probability = if (!normal) {
              df[[2]]
            }
          )
          
          tab <- news$table
          
          return(
            
            list(
              
              table = data.frame(
                Item = item,
                tab
              ),
              
              extra = news$distribution,
              
              news = news,
              
              summary = sprintf(
                paste(
                  "%s: stock up to %s units%s, so order %s units",
                  "before the selling period; expected",
                  "mismatch cost %s."
                ),

                item,
                ip_fmt(tab$Available_inventory[2], 0),
                if (tab$Starting_inventory[1] > 0) {
                  paste0(
                    " (you already have ",
                    ip_fmt(tab$Starting_inventory[1], 0),
                    ")"
                  )
                } else "",
                ip_fmt(tab$Order_quantity[2], 0),
                ip_fmt(
                  tab$Expected_mismatch_cost[2]
                )
              ),
              
              note = paste(
                "Optimal stock:",
                ip_fmt(tab$Optimal_stock[1]),
                
                "| Critical ratio:",
                ip_fmt(
                  100 * tab$Critical_ratio[1]
                ),
                "%",
                
                "| Expected profit:",
                ip_fmt(
                  tab$Expected_profit[2]
                ),
                
                "| Existing inventory is treated as paid for.",
                "The order quantity is rounded up to a whole unit;",
                "the table shows the cost of the rounded policy.",
                
                if (normal) {
                  "The untruncated normal demand model is used."
                } else {
                  ""
                }
              )
            )
          )
        }
        
        # --------------------------------------------------------
        # TIME CONVERSION
        # --------------------------------------------------------
        
        days <- num(
          "days",
          "Working days",
          TRUE
        )
        
        units <- ip_periods(days)
        
        D <- num(
          "d",
          "Demand",
          TRUE
        ) * units[[input$du]]
        
        lead <- num(
          "lead",
          "Lead time"
        ) / units[[input$lu]]
        
        display_scale <-
          units[[input$display]]
        
        K <- num(
          "K",
          "Ordering or setup cost",
          TRUE
        )
        
        safety <- num(
          "ss",
          "Safety stock"
        )
        
        direct <- identical(
          input$basis,
          "direct"
        )
        
        h <- if (direct) {
          
          num(
            "h",
            "Holding cost",
            TRUE
          )
        }
        
        rate <- if (!direct) {
          
          num(
            "rate",
            "Annual carrying rate",
            TRUE
          ) / 100
        }
        
        note <- sprintf(
          paste(
            "Annual demand: %s units.",
            "Lead-time demand: %s units.",
            "Annual total includes unit cost.",
            "Inventory position includes stock on hand",
            "and outstanding orders."
          ),
          ip_fmt(D),
          ip_fmt(D * lead)
        )
        
        # --------------------------------------------------------
        # QUANTITY DISCOUNT
        # --------------------------------------------------------
        
        if (k == "discount") {
          
          df <- current()
          
          tab <- ip_discount(
            
            D = D,
            K = K,
            lower = df[[1]],
            price = df[[2]],
            rate = rate,
            h = h,
            safety = safety,
            lead = lead
          )
          
          tab$Annual_demand <- D
          
          tab$Cycle <-
            display_scale /
            tab$Orders_per_year
          
          tab$Time_unit <- input$display
          
          tab$Outstanding_orders <- floor(
            lead *
              tab$Orders_per_year +
              1e-10
          )

          tab$On_hand_trigger <-
            tab$Reorder_point -
            tab$Outstanding_orders *
            tab$Candidate_quantity
          
          best <- tab[
            which.min(
              tab$Total_annual_cost
            ),
          ]
          
          return(
            
            list(
              
              table = data.frame(
                Item = item,
                tab
              ),
              
              D = D,
              K = K,
              
              buffer =
                best$Reorder_point -
                D * lead,
              
              summary = ip_policy_sentence(
                item = item,
                verb = "Order",
                Q = best$Candidate_quantity,
                R = best$Reorder_point,
                outstanding = best$Outstanding_orders,
                cycle = best$Cycle,
                time_unit = input$display,
                cost = best$Total_annual_cost,
                price = best$Unit_price
              ),
              
              note = paste(
                
                note,
                
                "The final range has no upper limit.",
                
                "Each price applies to the entire order.",
                
                "Candidate quantities are rounded upward",
                "within their eligible ranges."
              )
            )
          )
        }
        
        # --------------------------------------------------------
        # EOQ AND EPQ
        # --------------------------------------------------------
        
        if (!direct) {
          
          h <- rate * cost
        }
        
        P <- if (k == "epq") {
          
          num(
            "P",
            "Production rate",
            TRUE
          ) * units[[input$pu]]
          
        } else {
          
          Inf
        }
        
        custom_q <- if (
          isTRUE(input$tryq)
        ) {
          
          num(
            "q",
            "Manual order quantity",
            TRUE
          )
        }
        
        tab <- ip_lot(
          
          D = D,
          K = K,
          h = h,
          cost = cost,
          lead = lead,
          safety = safety,
          P = P,
          custom_q = custom_q
        )
        
        cycles <- num(
          "cycles",
          "Number of cycles",
          TRUE
        )
        
        ip_check(
          cycles == floor(cycles) &&
            cycles <= 100,
          "Enter between 1 and 100 complete cycles."
        )
        
        tab$Cycle <-
          tab$Cycle_years * display_scale
        
        tab$Time_unit <- input$display
        
        if (k == "epq") {
          
          tab$Uptime <-
            tab$Uptime_years *
            display_scale
          
          tab$Downtime <-
            tab$Downtime_years *
            display_scale
          
          tab$Annual_production_rate <- P
          
          tab$On_hand_trigger <- NULL
        }
        
        tab$Cycle_years <- NULL
        
        tab$Uptime_years <- NULL
        
        tab$Downtime_years <- NULL
        
        tab$Annual_demand <- D
        
        tab$Annual_holding_per_unit <- h
        
        tab$Base_reorder_point <-
          D * lead
        
        recommended <- tab[2, ]

        summary <- ip_policy_sentence(
          item = item,
          verb = if (k == "epq") {
            "Start a production run of"
          } else {
            "Order"
          },
          Q = recommended$Quantity,
          R = recommended$Reorder_point,
          outstanding = recommended$Outstanding_orders,
          cycle = recommended$Cycle,
          time_unit = input$display,
          cost = recommended$Total_annual_cost
        )
        
        detail <- data.frame(
          
          Parameter = c(
            "Annual demand",
            "Annual holding cost per unit",
            "Lead time in years",
            "Demand during lead time",
            "Safety stock",
            "Outstanding orders",
            "Annual ordering cost",
            "Annual holding cost",
            "Annual purchase or production cost",
            "Annual relevant cost",
            "Total annual cost"
          ),
          
          Value = c(
            D,
            h,
            lead,
            D * lead,
            recommended$Safety_stock,
            recommended$Outstanding_orders,
            recommended$Annual_ordering_cost,
            recommended$Annual_holding_cost,
            recommended$Annual_purchase_cost,
            recommended$Annual_relevant_cost,
            recommended$Total_annual_cost
          )
        )
        
        list(
          
          table = data.frame(
            Item = item,
            tab
          ),
          
          extra = detail,
          
          cycles = cycles,
          
          summary = summary,
          
          note = paste(
            
            note,
            
            sprintf(
              "Outstanding orders: %.0f.",
              recommended$Outstanding_orders
            ),
            
            if (k == "eoq") {
              
              paste(
                "Equivalent on-hand trigger:",
                ip_fmt(
                  recommended$On_hand_trigger
                )
              )
              
            } else {
              
              paste(
                "Production uptime:",
                ip_fmt(recommended$Uptime),
                input$display,
                
                "| Downtime:",
                ip_fmt(recommended$Downtime),
                input$display
              )
            },
            
            "Simultaneous receipts are counted before new orders."
          )
        )
      }
      
      # ==========================================================
      # 10. ERROR HANDLING
      # ==========================================================
      
      result <- reactive({
        
        tryCatch(
          
          calculate(),
          
          error = function(e) {
            
            message <- conditionMessage(e)
            
            if (!nzchar(message)) {
              
              message <-
                "Complete the required input fields."
            }
            
            validate(
              need(FALSE, message)
            )
          }
        )
      })
      
      # ==========================================================
      # 11. RESULT OUTPUTS
      # ==========================================================
      
      output$summary <- renderText({
        
        result()$summary
      })
      
      output$note <- renderText({
        
        result()$note
      })
      
      output$table <- renderTable({
        
        result()$table
        
      },
      
      digits = 4,
      striped = TRUE,
      bordered = TRUE,
      rownames = FALSE,
      na = ""
      
      )
      
      output$extra <- renderTable({
        
        result()$extra
        
      },
      
      digits = 4,
      striped = TRUE,
      bordered = TRUE,
      rownames = FALSE,
      na = ""
      
      )
      
      # ==========================================================
      # 12. DOWNLOAD RESULTS
      # ==========================================================
      
      output$download <- downloadHandler(
        
        filename = function() {
          
          paste0(
            "inventory_",
            k,
            "_results.csv"
          )
        },
        
        content = function(file) {
          
          ip_csv(
            result()$table,
            file
          )
        }
      )
      
      # ==========================================================
      # 13. GRAPHICAL OUTPUTS
      # ==========================================================
      
      output$plot <- renderPlot({
        
        r <- result()
        
        tab <- r$table
        
        teal <- "#08766E"
        
        blue <- "#275A89"
        
        orange <- "#BF501D"
        
        old_par <- par(
          mar = c(5, 5, 3, 5),
          las = 1
        )
        
        on.exit(
          par(old_par),
          add = TRUE
        )
        
        # --------------------------------------------------------
        # ABC PARETO CHART
        # --------------------------------------------------------
        
        if (k == "abc") {
          
          colors <- c(
            A = teal,
            B = blue,
            C = "#ADB9C9"
          )
          
          positions <- barplot(
            
            tab$Annual_value,
            
            names.arg = if (
              nrow(tab) <= 30
            ) {
              tab$Item
            } else {
              NULL
            },
            
            col = colors[tab$Class],
            
            border = NA,
            
            las = 2,
            
            cex.names = 0.8,
            
            main = "ABC Pareto Chart",
            
            ylab = "Annual dollar volume",
            
            ylim = c(
              0,
              max(tab$Annual_value) * 1.15
            )
          )
          
          limits <- par("usr")
          
          par(new = TRUE)
          
          plot(
            
            as.numeric(positions),
            
            tab$Cumulative_pct,
            
            type = "o",
            
            pch = 16,
            
            col = orange,
            
            lwd = 2,
            
            xlim = limits[1:2],
            
            xaxs = "i",
            
            ylim = c(0, 105),
            
            yaxs = "i",
            
            xlab = "",
            
            ylab = "",
            
            axes = FALSE
          )
          
          axis(
            4,
            at = seq(0, 100, 20),
            labels = paste0(
              seq(0, 100, 20),
              "%"
            )
          )
          
          abline(
            h = c(input$a, input$b),
            col = orange,
            lty = 3
          )
          
          legend(
            
            "right",
            
            legend = c(
              "Class A",
              "Class B",
              "Class C",
              "Cumulative percentage"
            ),
            
            col = c(
              colors,
              orange
            ),
            
            pch = c(
              15, 15, 15, 16
            ),
            
            bg = "white"
          )
          
          # --------------------------------------------------------
          # NEWSVENDOR EXPECTED COST CURVE
          # --------------------------------------------------------
          
        } else if (k == "news") {
          
          plot(
            
            r$news$grid,
            
            r$news$curve,
            
            type = "l",
            
            lwd = 3,
            
            col = blue,
            
            xlab = "Available inventory",
            
            ylab = "Expected mismatch cost",
            
            main = "Newsvendor Expected Cost"
          )
          
          grid()
          
          abline(
            
            v = tab$Optimal_stock[1],
            
            col = teal,
            
            lty = 2,
            
            lwd = 2
          )
          
          points(
            
            tab$Available_inventory[2],
            
            tab$Expected_mismatch_cost[2],
            
            pch = 19,
            
            cex = 1.5,
            
            col = orange
          )
          
          legend(
            
            "topleft",
            
            legend = c(
              "Expected cost",
              "Optimal stock",
              "Rounded policy"
            ),
            
            col = c(
              blue,
              teal,
              orange
            ),
            
            lty = c(
              1, 2, NA
            ),
            
            pch = c(
              NA, NA, 19
            ),
            
            bg = "white"
          )
          
          # --------------------------------------------------------
          # QUANTITY DISCOUNT COST CURVES
          # --------------------------------------------------------
          
        } else if (k == "discount") {
          
          xmax <- max(
            tab$Minimum_quantity,
            tab$Candidate_quantity,
            tab$EOQ
          ) * 1.35
          
          colors <- grDevices::hcl.colors(
            nrow(tab),
            "Dark 3"
          )
          
          curves <- lapply(
            
            seq_len(nrow(tab)),
            
            function(i) {
              
              x <- sort(
                
                unique(
                  
                  c(
                    
                    seq(
                      
                      tab$Minimum_quantity[i],
                      
                      min(
                        xmax,
                        tab$Maximum_quantity[i]
                      ),
                      
                      length.out = 250
                    ),
                    
                    tab$Candidate_quantity[i]
                  )
                )
              )
              
              y <-
                r$D *
                (
                  tab$Unit_price[i] +
                    r$K / x
                ) +
                
                tab$Annual_holding_cost_per_unit[i] *
                (
                  x / 2 + r$buffer
                )
              
              list(
                x = x,
                y = y
              )
            }
          )
          
          yr <- range(
            
            unlist(
              
              lapply(
                
                curves,
                
                function(x) x$y
              )
            )
          )
          
          plot(
            
            NA,
            
            xlim = c(0, xmax),
            
            ylim = yr,
            
            xaxs = "r",
            
            xlab = "Order quantity",
            
            ylab = "Total annual cost",
            
            main = "All-Units Quantity Discount"
          )
          
          grid()
          
          for (i in seq_along(curves)) {
            
            lines(
              
              curves[[i]]$x,
              
              curves[[i]]$y,
              
              col = colors[i],
              
              lwd = 3
            )
            
            points(
              
              tab$Candidate_quantity[i],
              
              tab$Total_annual_cost[i],
              
              col = colors[i],
              
              pch = 19,
              
              cex = 1.2
            )
          }
          
          best <- which.min(
            tab$Total_annual_cost
          )
          
          points(
            
            tab$Candidate_quantity[best],
            
            tab$Total_annual_cost[best],
            
            pch = 1,
            
            cex = 2.5,
            
            lwd = 3
          )
          
          abline(
            
            v = tab$Minimum_quantity,
            
            lty = 3,
            
            col = "grey65"
          )
          
          if (nrow(tab) <= 10) {
            
            legend(
              
              "topright",
              
              legend = paste(
                "Unit price",
                tab$Unit_price
              ),
              
              col = colors,
              
              lwd = 3,
              
              bg = "white"
            )
          }
          
          # --------------------------------------------------------
          # EOQ AND EPQ INVENTORY LEVELS
          # --------------------------------------------------------
          
        } else {
          
          policy <- tab[2, ]
          
          buffer <- policy$Effective_buffer
          
          horizon <-
            policy$Cycle * r$cycles
          
          plot(
            
            NA,
            
            xlim = c(0, horizon),
            
            ylim = c(
              0,
              policy$Maximum_inventory * 1.2
            ),
            
            xlab = paste(
              "Time in",
              input$display,
              "units"
            ),
            
            ylab = "Inventory level",
            
            main = if (k == "epq") {
              
              "EPQ Inventory Level Over Time"
              
            } else {
              
              "EOQ Inventory Level Over Time"
            }
          )
          
          grid()
          
          for (i in seq_len(r$cycles) - 1) {
            
            start <- i * policy$Cycle
            
            uptime <- if (k == "epq") {
              
              policy$Uptime
              
            } else {
              
              0
            }
            
            lines(
              
              start + c(
                0,
                uptime,
                policy$Cycle
              ),
              
              c(
                buffer,
                policy$Maximum_inventory,
                buffer
              ),
              
              lwd = 2.5,
              
              col = blue
            )
          }
          
          abline(
            
            h = buffer,
            
            col = teal,
            
            lty = 2,
            
            lwd = 2
          )
          
          abline(
            
            h = policy$Maximum_inventory,
            
            col = "grey50",
            
            lty = 3
          )
          
          if (k == "eoq") {
            
            abline(
              
              h = policy$On_hand_trigger,
              
              col = orange,
              
              lty = 2,
              
              lwd = 2
            )
            
            legend(
              
              "topright",
              
              legend = c(
                "Inventory level",
                "On-hand reorder trigger",
                "Effective safety stock",
                "Maximum inventory"
              ),
              
              col = c(
                blue,
                orange,
                teal,
                "grey50"
              ),
              
              lty = c(
                1, 2, 2, 3
              ),
              
              lwd = 2,
              
              bg = "white"
            )
            
          } else {
            
            legend(
              
              "topright",
              
              legend = c(
                "Inventory level",
                "Effective safety stock",
                "Maximum inventory"
              ),
              
              col = c(
                blue,
                teal,
                "grey50"
              ),
              
              lty = c(
                1, 2, 3
              ),
              
              lwd = 2,
              
              bg = "white"
            )
          }
        }
      })
    }
  )
}

# ================================================================
# END OF ASSIGNMENT 5
# ================================================================