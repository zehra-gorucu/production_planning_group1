# =============================================================================
# ASSIGNMENT 5 - INVENTORY PLANNING
# Production Planning Group 1
#
# Modules: ABC analysis, EOQ and reorder point, production lot size (EPQ),
# all-units quantity discount, single period (newsvendor).
#
# Notation follows the lecture slides and Nahmias & Olsen, Ch. 4 and 5:
#   lambda : demand rate (units per year)      K : ordering or setup cost
#   h = I x c : holding cost per unit per year c : unit cost
#   tau : lead time (years)                    P : production rate per year
#   T = Q / lambda : cycle time                R : reorder point
#
# All functions start with "ip_" so they do not clash with other modules.
# =============================================================================

library(shiny)

ip_col <- c(dark = "#3B3B3B", blue = "#2C7BB6", orange = "#D95F02",
            green = "#1B9E77", purple = "#7570B3", light = "#9DB4CF",
            grid = "#E5E5E5")

ip_methods <- c(
  abc = "ABC Analysis",
  eoq = "EOQ and Reorder Point",
  epq = "Production Lot Size (EPQ)",
  discount = "All-Units Quantity Discount",
  news = "Single Period (Newsvendor)"
)

# =============================================================================
# 1. COMMON FUNCTIONS
# =============================================================================

ip_check <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
}

# Check a number (or a column of numbers) that the user entered.
ip_num <- function(x, label, positive = FALSE) {
  value <- suppressWarnings(as.numeric(as.character(x)))
  ip_check(length(value) > 0 && !anyNA(value),
           paste(label, "is missing. Enter a number."))
  ip_check(all(is.finite(value)), paste(label, "must be a finite number."))
  ip_check(all(value >= 0), paste(label, "cannot be negative."))
  if (positive) {
    ip_check(all(value > 0), paste(label, "must be greater than zero."))
  }
  value
}

# Round up to whole units. The small tolerance stops a value such as
# 5000.000000001 (computer rounding) from becoming 5001.
ip_ceil <- function(x) ceiling(x - 1e-9 * pmax(1, abs(x))) + 0   # + 0: no "-0"

ip_fmt <- function(x, digits = 2) {
  formatC(x, format = "f", digits = digits, big.mark = ",")
}

# Readable number: 260, 5.2, 74.94, 0.0075
ip_show <- function(x) {
  vapply(x, function(v) {
    if (is.na(v)) return("")
    if (is.infinite(v)) return("no limit")
    if (abs(v - round(v)) < 1e-9 * max(1, abs(v))) return(ip_fmt(v, 0))
    digits <- if (abs(v) >= 1) 2 else max(4, 2 - floor(log10(abs(v))))
    sub("\\.?0+$", "", ip_fmt(v, digits))
  }, character(1), USE.NAMES = FALSE)
}

# "1 week", "5.2 weeks"
ip_time <- function(x, unit) {
  text <- ip_show(x)
  paste0(text, " ", unit, if (text == "1") "" else "s")
}

# Number of time units in one year. A week is 1/52 year and a month 1/12 year,
# as on the slides; the number of working days is entered by the user.
ip_periods <- function(days) {
  ip_check(is.finite(days) && days > 0 && days <= 366 && days == floor(days),
           "Working days per year must be a whole number from 1 to 366.")
  c(day = days, week = 52, month = 12, year = 1)
}

# =============================================================================
# 2. READING FILES
# =============================================================================

# Lower case, no Turkish letters, no signs: "Yillik Talep (adet)" and the same
# text with Turkish letters both become "yillik talep adet".
# (tolower() is not used for the letter I: it differs on a Turkish computer.)
ip_fold <- function(x) {
  x <- enc2utf8(as.character(x))
  x <- gsub("\u03bb", " lambda ", x)
  x <- gsub("\u03c4", " tau ", x)
  x <- gsub("[\u03bc\u00b5]", " mu ", x)
  x <- gsub("\u03c3", " sigma ", x)
  x <- gsub("%", " pct ", x, fixed = TRUE)
  x <- chartr("\u0130\u0131\u015e\u015f\u011e\u011f\u00dc\u00fc\u00d6\u00f6\u00c7\u00e7",
              "IiSsGgUuOoCc", x)
  x <- chartr(paste(LETTERS, collapse = ""), paste(letters, collapse = ""), x)
  trimws(gsub("[^a-z0-9]+", " ", x))
}

# Turn text into plain number text. "style" says how the file writes numbers.
ip_plain <- function(x, style = list(comma_decimal = FALSE, dot_thousand = FALSE)) {
  s <- gsub("[[:space:]\u00a0]", "", as.character(x))
  s <- gsub("^(\\$|\u20ac|\u00a3|\u20ba|TL|USD|EUR)|(\\$|\u20ac|\u00a3|\u20ba|TL|USD|EUR|%)$",
            "", s)
  # Only numbers with a comma, or with an unclear point, need more work.
  check <- grepl("^-?[0-9.,]+$", s) &
    (grepl(",", s) | grepl("\\..*\\.", s) | (style$dot_thousand & grepl(".", s, fixed = TRUE)))
  s[check] <- vapply(s[check], function(v) {
    dot <- grepl(".", v, fixed = TRUE)
    comma <- grepl(",", v, fixed = TRUE)
    if (dot && comma) {
      # The last sign is the decimal sign: 1.250,50 or 1,250.50
      if (regexpr(",[^,]*$", v) > regexpr("\\.[^.]*$", v)) {
        return(sub(",", ".", gsub(".", "", v, fixed = TRUE), fixed = TRUE))
      }
      return(gsub(",", "", v, fixed = TRUE))
    }
    if (comma) {
      thousand <- grepl("^-?[1-9][0-9]{0,2}(,[0-9]{3})+$", v)
      many <- grepl(",.*,", v)
      if (thousand && (many || !style$comma_decimal)) {
        return(gsub(",", "", v, fixed = TRUE))
      }
      return(sub(",", ".", v, fixed = TRUE))
    }
    if (dot && grepl("^-?[1-9][0-9]{0,2}(\\.[0-9]{3})+$", v) &&
        (style$dot_thousand || grepl("\\..*\\.", v))) {
      return(gsub(".", "", v, fixed = TRUE))
    }
    v
  }, character(1))
  s
}

ip_blank <- function(x) is.na(x) | !nzchar(trimws(x))

ip_is_number <- function(x, style = list(comma_decimal = FALSE, dot_thousand = FALSE)) {
  !ip_blank(x) & !is.na(suppressWarnings(as.numeric(ip_plain(x, style))))
}

# Read an Excel or CSV file as a text matrix (no headers yet).
ip_read_raw <- function(file, sheet = 1) {
  ip_check(!is.null(file), "Please upload an Excel or CSV file.")
  ext <- tolower(tools::file_ext(file$name))
  semicolon <- FALSE

  if (ext %in% c("xlsx", "xls")) {
    raw <- tryCatch(
      suppressMessages(as.matrix(readxl::read_excel(
        file$datapath, sheet = sheet, col_names = FALSE, col_types = "text"))),
      error = function(e) stop("The Excel file could not be read. Open it in ",
                               "Excel, save it again and upload it.", call. = FALSE)
    )
  } else if (ext %in% c("csv", "txt")) {
    lines <- suppressWarnings(readLines(file$datapath, warn = FALSE,
                                        encoding = "bytes"))
    # Excel on a Turkish Windows saves CSV files in code page 1254.
    lines <- if (all(validUTF8(lines))) {
      Encoding(lines) <- "UTF-8"
      sub("^\ufeff", "", lines)
    } else {
      iconv(lines, "CP1254", "UTF-8")
    }
    lines <- lines[!is.na(lines)]
    if (length(lines) && grepl("^sep=", lines[1])) lines <- lines[-1]
    lines <- lines[nzchar(gsub("[;,\t[:space:]\"]", "", lines))]
    ip_check(length(lines) > 0, "The uploaded file is empty.")

    share <- function(sign) mean(grepl(sign, lines, fixed = TRUE))
    sep <- if (share(";") >= 0.5) ";" else if (share("\t") >= 0.5) "\t" else ","
    semicolon <- sep != ","
    width <- max(utils::count.fields(textConnection(lines), sep = sep,
                                     quote = "\"", comment.char = ""), 1,
                 na.rm = TRUE)
    raw <- tryCatch(
      as.matrix(utils::read.table(
        text = lines, sep = sep, quote = "\"", comment.char = "", header = FALSE,
        fill = TRUE, col.names = paste0("V", seq_len(width)),
        colClasses = "character", na.strings = "", encoding = "UTF-8")),
      error = function(e) stop("The CSV file could not be read. Check its ",
                               "separators and quotes.", call. = FALSE)
    )
  } else {
    stop("This file type is not supported. Upload a .xlsx, .xls or .csv file.",
         call. = FALSE)
  }

  dimnames(raw) <- NULL
  raw[] <- trimws(gsub("\u00a0", " ", raw))
  raw[!is.na(raw) & !nzchar(raw)] <- NA
  # Drop empty rows and columns.
  raw <- raw[rowSums(!is.na(raw)) > 0, , drop = FALSE]
  raw <- raw[, colSums(!is.na(raw)) > 0, drop = FALSE]
  ip_check(length(raw) > 0, "The uploaded file is empty.")

  # How does this file write numbers? In a ';' file the comma is the decimal
  # sign, and 6.000 means 6000 unless other cells (2.5) use a decimal point.
  cells <- raw[!is.na(raw)]
  style <- list(
    comma_decimal = semicolon || any(grepl("^-?[0-9]+,([0-9]{1,2}|[0-9]{4,})$", cells)),
    dot_thousand = semicolon &&
      !any(grepl("^-?([0-9]+\\.([0-9]{1,2}|[0-9]{4,})|0\\.[0-9]+)$", cells))
  )
  list(raw = raw, style = style)
}

# Read a table with headers. Title rows above the header row are skipped.
ip_read <- function(file, sheet = 1) {
  x <- ip_read_raw(file, sheet)
  raw <- x$raw
  numeric_cell <- matrix(ip_is_number(raw, x$style), nrow(raw))
  filled <- rowSums(!is.na(raw))
  header <- which(filled >= min(2, ncol(raw)) & rowSums(numeric_cell) == 0)[1]
  first_number <- which(rowSums(numeric_cell) > 0)[1]

  if (is.na(header) || (!is.na(first_number) && header > first_number)) {
    names_row <- rep(NA_character_, ncol(raw))   # a file without headers
    body <- raw
  } else {
    names_row <- raw[header, ]
    body <- raw[-seq_len(header), , drop = FALSE]
  }
  ip_check(nrow(body) > 0, "The uploaded file has headers but no data rows.")
  no_name <- is.na(names_row)
  names_row[no_name] <- paste("Column", which(no_name))
  df <- as.data.frame(body, stringsAsFactors = FALSE)
  names(df) <- make.unique(names_row, sep = " ")
  attr(df, "style") <- x$style
  attr(df, "no_header") <- all(no_name)
  # Tell the user when 6.000 was read as 6000.
  attr(df, "note") <- if (x$style$dot_thousand &&
                          any(grepl("^-?[1-9][0-9]{0,2}(\\.[0-9]{3})+$", body))) {
    "Numbers like 1.250 in this file were read as 1250 (thousands separator)."
  }
  df
}

# One column as numbers; "rows" are the names used in the error messages.
ip_column <- function(df, column, label, rows = NULL, allow_blank = FALSE) {
  text <- df[[column]]
  if (is.null(rows)) rows <- paste("data row", seq_along(text))
  blank <- ip_blank(text)
  if (!allow_blank) {
    ip_check(!any(blank), sprintf("%s is missing for %s.", label,
                                  paste(utils::head(rows[blank], 3), collapse = ", ")))
  }
  value <- suppressWarnings(as.numeric(ip_plain(text, attr(df, "style"))))
  bad <- !blank & is.na(value)
  ip_check(!any(bad), sprintf("%s for %s is not a number: \"%s\".", label,
                              rows[bad][1], text[bad][1]))
  negative <- !blank & value < 0
  ip_check(!any(negative), sprintf("%s for %s is negative (%s).", label,
                                   rows[negative][1], text[negative][1]))
  value
}

# Time unit named in a text, e.g. "Annual demand" -> year, "Lead time (days)" -> day
ip_unit_in <- function(text) {
  text <- ip_fold(text)
  patterns <- c(year = "year|annual|yil|\\byr\\b", month = "month|\\bay\\b|\\baylik\\b",
                week = "week|hafta", day = "\\bday|daily|\\bgun")
  hit <- names(patterns)[vapply(patterns, grepl, logical(1), x = text)]
  if (length(hit)) hit[1] else NA_character_
}

# Column names we look for. Patterns are tried in this order on folded names,
# and each column is used only once.
ip_patterns <- list(
  days = c("work(ing)? day", "days per year", "calisma gun", "is gun"),
  du = c("demand.*unit$", "talep.*birim"),
  lu = c("lead.*unit$", "temin.*birim"),
  pu = c("production.*unit$", "uretim.*birim"),
  item = c("item code", "\\bcode\\b", "\\bkod", "\\bsku\\b", "^item", "\\burun",
           "^product( |$)", "^part( |$)", "malzeme", "^problem"),
  sd = c("^sd( |$)", "std", "standard dev", "sigma", "sapma"),
  mu = c("^mu( |$)", "mean", "average", "ortalama"),
  penalty = c("penalty", "goodwill", "ceza", "lost"),
  salvage = c("salvage", "scrap", "hurda"),
  u = c("^u( |$)", "start", "initial", "on hand", "baslangic", "mevcut stok"),
  sell = c("sell", "sale", "satis", "revenue", "price", "fiyat"),
  P = c("^p( |$)", "production rate", "production capacity", "uretim hiz", "uretim"),
  q = c("^q( |$)", "current", "order quantity", "lot size", "siparis miktar"),
  ss = c("^ss( |$)", "safety", "emniyet", "guvenlik"),
  lead = c("lead", "\\btau\\b", "temin", "teslim", "tedarik"),
  K = c("^k( |$)", "setup", "order.*cost", "cost.*order", "fixed", "hazirlik",
        "kurulum", "siparis.*maliyet"),
  rate = c("^i( |$)", "interest", "pct", "holding.*rate", "carrying.*rate", "faiz",
           "\\boran"),
  h = c("^h( |$)", "hold", "carrying", "tutma"),
  d = c("^d( |$)", "lambda", "demand", "usage", "talep", "kullanim", "tuketim"),
  cost = c("unit cost", "birim maliyet", "^c( |$)", "unit price", "birim fiyat",
           "cost per unit", "purchase", "cost", "price", "maliyet", "fiyat")
)

# Guess which column holds which value.
ip_guess <- function(df, keys) {
  names_folded <- ip_fold(names(df))
  used <- rep(FALSE, ncol(df))
  found <- stats::setNames(rep("", length(keys)), keys)
  for (key in intersect(names(ip_patterns), keys)) {
    ok <- !used
    if (key %in% c("du", "lu", "pu")) {   # these columns must hold time units
      ok <- ok & vapply(df, function(x) any(!is.na(vapply(x, ip_unit_in, ""))), logical(1))
    }
    for (pattern in ip_patterns[[key]]) {
      hit <- which(ok & grepl(pattern, names_folded))
      if (length(hit)) {
        found[[key]] <- names(df)[hit[1]]
        used[hit[1]] <- TRUE
        break
      }
    }
  }
  found
}

# Values of one item (row) of an uploaded list, ready for the input boxes.
ip_item_values <- function(df, map, labels, row) {
  who <- if (nzchar(map[["item"]])) df[[map[["item"]]]][row] else paste("data row", row)
  one <- df[row, , drop = FALSE]
  attr(one, "style") <- attr(df, "style")
  values <- list()
  for (key in names(map)[nzchar(map)]) {
    text <- one[[map[[key]]]]
    if (key == "item") {
      values$item <- if (ip_blank(text)) paste("Row", row) else text
    } else if (key %in% c("du", "lu", "pu")) {
      if (!ip_blank(text)) {
        unit <- ip_unit_in(text)
        ip_check(!is.na(unit), sprintf(
          "%s for %s must be day, week, month or year (found \"%s\").",
          labels[[key]], who, text))
        values[[key]] <- unit
      }
    } else {
      value <- ip_column(one, map[[key]], labels[[key]], rows = who, allow_blank = TRUE)
      # A rate can be written as 25, 25% or 0.25 (Excel stores 25% as 0.25).
      if (key == "rate" && !is.na(value) && value <= 1 && !grepl("%", text)) {
        value <- 100 * value
      }
      values[[key]] <- value
    }
  }
  # The unit can also be in the header, e.g. "Annual demand".
  for (pair in list(c("du", "d"), c("lu", "lead"), c("pu", "P"))) {
    if (is.null(values[[pair[1]]]) && pair[2] %in% names(map) && nzchar(map[[pair[2]]])) {
      unit <- ip_unit_in(map[[pair[2]]])
      if (!is.na(unit)) values[[pair[1]]] <- unit
    }
  }
  values
}

# Smallest quantity of a price range written as a number or as text:
# "Q < 800" -> 0, "800 <= Q < 2,000" -> 800, "300 - 600" -> 300, "Q >= 5,000" -> 5000
ip_range_start <- function(text, style) {
  vapply(text, function(v) {
    if (ip_blank(v)) return(NA_real_)
    if (ip_is_number(v, style)) return(as.numeric(ip_plain(v, style)))
    number <- regmatches(v, regexpr("[0-9]{1,3}([.,][0-9]{3})+|[0-9]+", v))
    if (!length(number)) return(NA_real_)
    number <- as.numeric(gsub("[.,]", "", number))
    before <- sub("[0-9].*$", "", v)
    if (grepl("<|\u2264|less|under|below|up to", before, ignore.case = TRUE)) return(0)
    if (grepl(">", before) && !grepl("=", before)) return(number + 1)
    number
  }, numeric(1), USE.NAMES = FALSE)
}

# Uploaded price breaks: minimum quantity and unit price.
ip_read_breaks <- function(file, sheet = 1) {
  df <- ip_read(file, sheet)
  ip_check(ncol(df) >= 2, "The price file needs two columns: minimum quantity and unit price.")
  folded <- ip_fold(names(df))
  pick <- function(patterns, skip = 0) {
    for (p in patterns) {
      hit <- setdiff(which(grepl(p, folded)), skip)
      if (length(hit)) return(hit[1])
    }
    setdiff(seq_len(ncol(df)), skip)[1]
  }
  price <- pick(c("price", "fiyat", "cost", "maliyet", "^c( |$)"), skip = 1)
  lower <- pick(c("^min", "from", "lower", "alt", "quantity", "miktar", "order", "range"),
                skip = price)
  start <- ip_range_start(df[[lower]], attr(df, "style"))
  ip_check(!anyNA(start), sprintf(
    "The quantity range in data row %s is missing or has no number.", which(is.na(start))[1]))
  data.frame(Minimum_quantity = start,
             Unit_price = ip_column(df, price, "Unit price"))
}

# Uploaded demand distribution: demand and probability (or frequency).
ip_read_distribution <- function(file, sheet = 1) {
  x <- ip_read_raw(file, sheet)
  raw <- x$raw
  # A table written in two long rows is turned into two columns.
  if (nrow(raw) == 2 && ncol(raw) > 2) raw <- t(raw)
  is_num <- matrix(ip_is_number(raw, x$style), nrow(raw))
  start <- which(rowSums(is_num) >= min(2, ncol(raw)))[1]
  ip_check(!is.na(start), "The file has no numbers in a demand and a probability column.")
  heads <- if (start > 1) ip_fold(raw[start - 1, ]) else rep("", ncol(raw))
  body <- as.data.frame(raw[start:nrow(raw), , drop = FALSE], stringsAsFactors = FALSE)
  attr(body, "style") <- x$style
  numeric_cols <- which(colSums(is_num) > 0 & !grepl("cumul|kumul", heads))

  if (length(numeric_cols) == 1) {
    # Only a list of past demands: count how often each value occurred.
    past <- ip_column(body, numeric_cols, "Demand")
    counts <- table(past)
    return(data.frame(Demand = as.numeric(names(counts)),
                      Probability = as.numeric(counts)))
  }
  hit <- function(pattern) numeric_cols[grepl(pattern, heads[numeric_cols])]
  prob <- c(hit("prob|olas|freq|frekans|number of|count|siklik"), numeric_cols[-1])[1]
  demand <- c(setdiff(hit("demand|talep"), prob), setdiff(numeric_cols, prob))[1]
  data.frame(Demand = ip_column(body, demand, "Demand"),
             Probability = ip_column(body, prob, "Probability or frequency"))
}

# Write a table as CSV. Turkish Excel needs ';' and a decimal comma.
ip_csv <- function(df, file, semicolon = FALSE) {
  # Text that starts with = + - @ would run as a formula in Excel.
  for (i in which(vapply(df, is.character, logical(1)))) {
    unsafe <- !is.na(df[[i]]) & grepl("^[[:space:]]*[=+@-]", df[[i]])
    df[[i]][unsafe] <- paste0("'", df[[i]][unsafe])
  }
  old <- options(scipen = 999)   # 4000000 instead of 4e+06
  on.exit(options(old))
  df[] <- lapply(df, function(x) if (is.numeric(x)) round(x, 6) else x)
  out <- utils::capture.output(
    if (semicolon) utils::write.csv2(df, row.names = FALSE, na = "")
    else utils::write.csv(df, row.names = FALSE, na = "")
  )
  con <- file(file, "wb")
  on.exit(close(con), add = TRUE)
  # The first three bytes tell Excel that the file is UTF-8.
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)),
             charToRaw(enc2utf8(paste0(paste(out, collapse = "\r\n"), "\r\n")))), con)
}

# =============================================================================
# 3. CALCULATIONS
# =============================================================================

# ---- ABC analysis -----------------------------------------------------------
# Items are sorted by annual $ volume. The item that crosses a limit stays in
# the class in which it started, as in the slide example and in the worksheet.
ip_abc <- function(code, demand, cost, a, b) {
  code <- trimws(as.character(code))
  ip_check(length(code) > 0 && !anyNA(code) && all(nzchar(code)),
           "Every item must have an item code.")
  ip_check(!anyDuplicated(code), sprintf(
    "Item codes must be unique (%s is repeated).", code[duplicated(code)][1]))
  ip_check(0 < a && a < b && b < 100,
           "The class limits must satisfy 0 < A limit < B limit < 100.")
  demand <- ip_num(demand, "Annual demand")
  cost <- ip_num(cost, "Unit cost")

  value <- demand * cost
  ip_check(sum(value) > 0, "The total annual $ volume must be greater than zero.")
  index <- order(-value)
  value <- value[index]
  cumulative <- 100 * cumsum(value) / sum(value)
  before <- c(0, utils::head(cumulative, -1))
  data.frame(
    Rank = seq_along(value),
    Item = code[index],
    Annual_demand = demand[index],
    Unit_cost = cost[index],
    Annual_volume = value,
    Percent_of_total = 100 * value / sum(value),
    Cumulative_percent = cumulative,
    Class = ifelse(before < a - 1e-9, "A", ifelse(before < b - 1e-9, "B", "C")),
    stringsAsFactors = FALSE
  )
}

ip_abc_classes <- function(tab) {
  classes <- c("A", "B", "C")
  count <- vapply(classes, function(x) sum(tab$Class == x), numeric(1))
  value <- vapply(classes, function(x) sum(tab$Annual_volume[tab$Class == x]), numeric(1))
  data.frame(Class = classes, Number_of_items = count,
             Percent_of_items = 100 * count / nrow(tab),
             Annual_volume = value,
             Percent_of_volume = 100 * value / sum(value), row.names = NULL)
}

# ---- EOQ and EPQ ------------------------------------------------------------
# D, P per year; h per unit per year; lead in years. P = Inf gives the EOQ model.
# The EPQ uses h' = h (1 - lambda / P) instead of h.
ip_lot <- function(D, K, h, cost = NA, lead = 0, safety = 0, P = Inf, custom_q = NULL) {
  ip_check(D > 0 && K > 0 && h > 0,
           "Demand, ordering (setup) cost and holding cost must be greater than zero.")
  ip_check(P > D, sprintf(paste(
    "The production rate P (%s per year) must be greater than the demand rate",
    "(%s per year). Otherwise the plant cannot meet the demand."), ip_show(P), ip_show(D)))
  factor <- 1 - D / P
  optimal_q <- sqrt(2 * K * D / (h * factor))

  policy <- function(name, Q, S, round_up) {
    cycle <- Q / D
    # Full cycles in the lead time = orders already on the way (slides, tau > T).
    on_way <- floor(lead / cycle + 1e-9)
    position <- D * lead + S
    if (round_up) position <- ip_ceil(position)
    reorder <- position - on_way * Q
    if (is.finite(P)) {
      # A run is started during the downtime, when nothing is on the way.
      on_way <- 0
      reorder <- if (lead <= cycle - Q / P + 1e-9) position else NA
    }
    ordering <- K * D / Q
    holding <- h * (Q * factor / 2 + S)
    data.frame(
      Policy = name, Quantity = Q, Orders_per_year = D / Q, Cycle_years = cycle,
      Uptime_years = Q / P, Downtime_years = cycle - Q / P,
      Maximum_inventory = Q * factor + S,
      Ordering_cost = ordering, Holding_cost = holding, Cost = ordering + holding,
      Purchase_cost = D * cost, Total_cost = ordering + holding + D * cost,
      Cost_ratio = (optimal_q / Q + Q / optimal_q) / 2,
      Safety_stock = S, Lead_time_demand = D * lead,
      Reorder_point = reorder, Orders_on_way = on_way, Position = position,
      stringsAsFactors = FALSE
    )
  }

  result <- rbind(policy("Exact", optimal_q, safety, FALSE),
                  policy("Rounded", max(1, ip_ceil(optimal_q)), ip_ceil(safety), TRUE))
  if (!is.null(custom_q)) {
    custom_q <- ip_num(custom_q, "Current quantity", TRUE)
    result <- rbind(result,
                    policy("Current", max(1, ip_ceil(custom_q)), ip_ceil(safety), TRUE))
  }
  result$Extra_cost <- result$Cost - result$Cost[1]
  result
}

# ---- All-units quantity discount --------------------------------------------
# One row per price. The price of a range is valid for lower <= Q < next lower.
ip_discount <- function(D, K, lower, price, rate = NULL, h = NULL, safety = 0, lead = 0) {
  lower <- ip_num(lower, "A minimum order quantity")
  price <- ip_num(price, "A unit price", TRUE)
  ip_check(length(lower) == length(price), "Each price range must have a unit price.")
  ip_check(all(lower == floor(lower)), "Minimum order quantities must be whole numbers.")
  ip_check(all(diff(lower) > 0),
           "The price breaks are not in increasing order. Check the minimum quantities.")
  ip_check(lower[1] %in% c(0, 1), "The first price range must start at 0 (or 1) units.")
  lower[1] <- 0
  ip_check(length(lower) == 1 || lower[2] > 1,
           "The second price range must start above 1 unit.")
  ip_check(all(diff(price) <= 0),
           "The unit price must not increase when the order quantity increases.")

  upper <- c(lower[-1], Inf)
  holding <- if (is.null(rate)) rep(h, length(price)) else rate * price
  eoq <- sqrt(2 * K * D / holding)
  place <- ifelse(eoq < lower, "below", ifelse(eoq >= upper, "above", "inside"))
  # Inside: the EOQ (rounded up). Below: the breakpoint. Above: ignore the range.
  # Rounding up must not leave the range, so the last whole unit is the limit.
  candidate <- ifelse(place == "inside", pmax(1, pmin(ip_ceil(eoq), upper - 1)),
                      ifelse(place == "below", lower, NA))
  S <- ip_ceil(safety)
  ordering <- K * D / candidate
  holding_cost <- holding * (candidate / 2 + S)
  total <- ordering + holding_cost + D * price
  on_way <- floor(D * lead / candidate + 1e-9)
  position <- ip_ceil(D * lead + S)
  data.frame(
    Unit_price = price, Minimum = lower, Next_break = upper,
    Holding_per_unit = holding, EOQ = eoq, Place = place, Candidate = candidate,
    Ordering_cost = ordering, Holding_cost = holding_cost,
    Purchase_cost = ifelse(is.na(candidate), NA, D * price), Total_cost = total,
    Extra_cost = total - min(total, na.rm = TRUE),
    Best = seq_along(price) == which.min(total),
    Cycle_years = candidate / D, Safety_stock = S,
    Reorder_point = position - on_way * candidate, Orders_on_way = on_way,
    Position = position, stringsAsFactors = FALSE
  )
}

ip_range_text <- function(lower, upper) {
  low <- ip_show(lower)
  high <- ip_show(upper)
  ifelse(is.infinite(upper), paste("Q \u2265", low),
         ifelse(lower <= 1, paste("Q <", high), paste(low, "\u2264 Q <", high)))
}

# ---- Newsvendor -------------------------------------------------------------
# Probabilities, percentages or frequencies (number of past periods) -> f(x)
ip_probability <- function(p) {
  p <- ip_num(p, "A probability")
  total <- sum(p)
  ip_check(total > 0, "At least one probability must be greater than zero.")
  kind <- if (abs(total - 1) <= 0.005) {
    "probability"
  } else if (all(p == floor(p)) && total > 1) {
    "frequency"
  } else if (abs(total - 100) <= 0.5) {
    "percentage"
  } else {
    stop(sprintf(paste("The probabilities add up to %s. They must add up to 1,",
                       "or enter whole-number frequencies."), ip_show(total)), call. = FALSE)
  }
  list(p = p / total, kind = kind, total = total)
}

ip_news <- function(cost, sell, salvage, penalty = 0, starting = 0,
                    mu = NULL, sd = NULL, demand = NULL, probability = NULL) {
  co <- cost - salvage
  cu <- sell - cost + penalty
  ip_check(co > 0, paste("The salvage value must be less than the unit cost.",
                         "Otherwise a leftover unit costs nothing."))
  ip_check(cu > 0, paste("The selling price plus the penalty must be greater than",
                         "the unit cost. Otherwise it is best not to order."))
  ratio <- cu / (cu + co)
  kind <- "normal"
  distribution <- NULL
  z <- NA

  if (is.null(demand)) {
    mu <- ip_num(mu, "Mean demand", TRUE)
    sd <- ip_num(sd, "Standard deviation", TRUE)
    z <- stats::qnorm(ratio)
    optimal <- max(0, mu + z * sd)
    # Expected shortage = sigma L(z), with L(z) the standard loss function.
    short <- function(Q) {
      z <- (Q - mu) / sd
      sd * (stats::dnorm(z) - z * stats::pnorm(z, lower.tail = FALSE))
    }
    cdf <- function(Q) stats::pnorm(Q, mu, sd)
  } else {
    demand <- ip_num(demand, "A demand value")
    ip_check(length(demand) == length(probability),
             "Each demand value must have a probability.")
    prob <- ip_probability(probability)
    kind <- prob$kind
    f <- tapply(prob$p, demand, sum)   # equal demand values are added together
    demand <- as.numeric(names(f))
    f <- as.numeric(f)
    distribution <- data.frame(Demand = demand, f = f, F = cumsum(f))
    # Smallest Q with F(Q) >= critical ratio
    optimal <- demand[which(distribution$F >= ratio - 1e-9 & f > 0)[1]]
    mu <- sum(demand * f)
    sd <- sqrt(sum(f * (demand - mu)^2))
    short <- function(Q) vapply(Q, function(q) sum(f * pmax(demand - q, 0)), numeric(1))
    cdf <- function(Q) vapply(Q, function(q) sum(f[demand <= q + 1e-9]), numeric(1))
  }

  # G(Q) = co x expected leftover + cu x expected shortage
  left <- function(Q) Q - mu + short(Q)
  G <- function(Q) co * left(Q) + cu * short(Q)

  target <- ip_ceil(optimal)
  order <- c(max(0, optimal - starting), max(0, ip_ceil(target - starting)))
  stock <- starting + order
  list(
    co = co, cu = cu, ratio = ratio, z = z, optimal = optimal, target = target,
    order = order, stock = stock, starting = starting, mu = mu, sd = sd, kind = kind,
    leftover = left(stock), shortage = short(stock), cost = G(stock),
    met = cdf(stock), distribution = distribution,
    G = G, left = left, short = short, cdf = cdf
  )
}

# =============================================================================
# 4. GRAPHS (base R)
# =============================================================================

ip_par <- function(right = 1.5, bottom = 4.4, left = 6.4) {
  par(mar = c(bottom, left, 4.4, right), mgp = c(3, 0.7, 0), las = 1, bty = "l",
      col.axis = ip_col[["dark"]], col.lab = ip_col[["dark"]],
      fg = ip_col[["dark"]], cex.main = 1.15)
}

# Empty plot with a grid, plain numbers on the axes and the title above the legend.
ip_frame <- function(xlim, ylim, main, xlab, ylab, xaxt = "s", yaxs = "i", ylab_line = 4.6) {
  plot(NA, xlim = xlim, ylim = ylim, xlab = "", ylab = "", axes = FALSE, yaxs = yaxs)
  if (xaxt != "n") {
    at <- pretty(xlim, 6)
    at <- at[at >= xlim[1] - 1e-9 & at <= xlim[2] + 1e-9]
    abline(v = at, col = ip_col[["grid"]])
    axis(1, at = at, labels = ip_axis_labels(at))
  }
  at_y <- pretty(ylim, 6)
  at_y <- at_y[at_y >= max(0, ylim[1]) & at_y <= ylim[2]]
  abline(h = at_y, col = ip_col[["grid"]])
  axis(2, at = at_y, labels = ip_axis_labels(at_y))
  title(main = main, line = 2.8)
  title(xlab = xlab, line = 2.6)
  title(ylab = ylab, line = ylab_line)
}

ip_axis_labels <- function(at) {
  step <- if (length(at) > 1) min(diff(at)) else 1
  digits <- max(0, ceiling(-log10(step) - 1e-9))
  if (abs(step * 10^digits - round(step * 10^digits)) > 1e-6) digits <- digits + 1
  formatC(at, format = "f", digits = digits, big.mark = ",")
}

# Legend between the title and the plot, so it never covers the data.
ip_legend <- function(legend, ...) {
  usr <- par("usr")
  legend(x = mean(usr[1:2]), y = usr[4], xjust = 0.5, yjust = 0, xpd = TRUE,
         legend = legend, horiz = TRUE, bty = "n", cex = 0.85,
         text.width = strwidth(legend, cex = 0.85) + 0.012 * diff(usr[1:2]), ...)
}

# Text on a white background, so that lines behind it do not hide it.
ip_label <- function(x, y, text, up = 1, cex = 0.9, font = 1) {
  w <- strwidth(text, cex = cex, font = font) / 2
  h <- strheight("Q", cex = cex)
  y <- y + up * 1.5 * h
  rect(x - w, y - 0.7 * h, x + w, y + 0.7 * h, col = "#FFFFFFD9", border = NA, xpd = TRUE)
  text(x, y, text, cex = cex, font = font, xpd = TRUE)
}

# ---- ABC --------------------------------------------------------------------
ip_plot_pareto <- function(tab, a, b) {
  col <- c(A = ip_col[["blue"]], B = ip_col[["green"]], C = ip_col[["light"]])
  n <- nrow(tab)
  few <- n <= 30
  ip_par(right = 5, bottom = if (few) 6.4 else 4.4)
  total <- sum(tab$Annual_volume)
  plot(NA, xlim = c(0.4, n + 0.6), ylim = c(0, total * 1.03), axes = FALSE, xaxs = "i",
       yaxs = "i", xlab = "", ylab = "")
  at <- pretty(c(0, total), 5)
  at <- at[at <= total * 1.03]
  axis(2, at = at, labels = ip_axis_labels(at))
  abline(h = total * seq(0.2, 1, 0.2), col = ip_col[["grid"]])
  rect(seq_len(n) - 0.42, 0, seq_len(n) + 0.42, tab$Annual_volume,
       col = col[tab$Class], border = NA)
  abline(h = total * c(a, b) / 100, col = ip_col[["dark"]], lty = 3)
  lines(seq_len(n), total * tab$Cumulative_percent / 100, col = ip_col[["orange"]], lwd = 2)
  if (few) {
    points(seq_len(n), total * tab$Cumulative_percent / 100, pch = 19, col = ip_col[["orange"]])
    axis(1, at = seq_len(n), labels = substr(tab$Item, 1, 12), las = 2, cex.axis = 0.85)
    title(xlab = "Item (highest annual volume first)",
          line = min(5.2, 2 + 0.4 * max(nchar(tab$Item))))
  } else {
    axis(1)
    title(xlab = "Rank of the item (highest annual volume first)", line = 2.6)
  }
  axis(4, at = total * seq(0, 1, 0.2), labels = paste0(seq(0, 100, 20), "%"))
  mtext("Cumulative % of volume", side = 4, line = 3.4, las = 0)
  title(main = "Pareto chart of the annual $ volume", line = 2.8)
  title(ylab = "Annual $ volume", line = 5)
  ip_legend(c("Class A", "Class B", "Class C", "Cumulative %",
              sprintf("Limits %s%% and %s%%", ip_show(a), ip_show(b))),
            pch = c(15, 15, 15, 19, NA), lty = c(NA, NA, NA, 1, 3), pt.cex = c(1.6, 1.6, 1.6, 1, 1),
            col = c(col, ip_col[["orange"]], ip_col[["dark"]]))
}

ip_plot_class_share <- function(classes) {
  ip_par()
  values <- rbind(classes$Percent_of_items, classes$Percent_of_volume)
  ip_frame(c(0.5, 9), c(0, 110), "Few items carry most of the money: share of each class",
           "", "Percent of the total", xaxt = "n", ylab_line = 3.2)
  at <- barplot(values, beside = TRUE, add = TRUE, axes = FALSE, border = NA,
                col = ip_col[c("light", "blue")])
  axis(1, at = colMeans(at), labels = paste("Class", classes$Class), tick = FALSE)
  text(at, values, sprintf("%.1f%%", values), pos = 3, cex = 0.9)
  ip_legend(c("% of the items", "% of the annual $ volume"), pch = 15, pt.cex = 1.6,
            col = ip_col[c("light", "blue")])
}

ip_plot_abc_curve <- function(tab) {
  col <- c(A = ip_col[["blue"]], B = ip_col[["green"]], C = ip_col[["light"]])
  ip_par()
  x <- c(0, 100 * tab$Rank / nrow(tab))
  y <- c(0, tab$Cumulative_percent)
  ip_frame(c(0, 100), c(0, 104), "ABC curve: % of items against % of annual $ volume",
           "Cumulative % of the items", "Cumulative % of the annual $ volume", ylab_line = 3.2)
  segments(0, 0, 100, 100, lty = 3, col = ip_col[["dark"]])
  i <- seq_len(nrow(tab))
  segments(x[i], y[i], x[i + 1], y[i + 1], col = col[tab$Class], lwd = 4)
  if (nrow(tab) <= 40) points(x[-1], y[-1], pch = 19, col = col[tab$Class])
  ip_legend(c("Class A", "Class B", "Class C", "All items equally important"),
            lwd = c(4, 4, 4, 1), lty = c(1, 1, 1, 3), col = c(col, ip_col[["dark"]]))
}

# ---- EOQ --------------------------------------------------------------------
# Times are in the display unit; rate = demand per display unit.
ip_plot_inventory <- function(Q, safety, reorder, rate, lead, unit, cycles, what = "Q") {
  cycle <- Q / rate
  on_way <- floor(lead / cycle + 1e-9)
  # Time from placing an order to the end of the current cycle
  rest <- max(0, lead - on_way * cycle)
  shown <- max(cycles, min(12, ceiling(lead / cycle) + 1))
  end <- shown * cycle
  top <- Q + safety
  position_top <- rate * lead + safety + Q
  long <- on_way > 0
  k <- seq_len(shown) - 1
  ip_par()
  ylim <- c(-0.13, 1.06) * if (long) position_top else top
  ip_frame(c(0, end), ylim,
           sprintf("Inventory level over time (%s = %s units)", what, ip_show(Q)),
           sprintf("Time (%ss)", unit), "Units")
  abline(h = 0, col = ip_col[["dark"]])
  if (long) {   # position = on hand + on the way; it jumps by Q at every order
    t <- (k + 1) * cycle - rest
    if (rest < 1e-9 * cycle) t <- k * cycle
    t <- c(t[1] - cycle, t)
    for (s in t) {
      x <- pmin(pmax(c(s, s + cycle), 0), end)
      lines(x, position_top - rate * (x - s), col = ip_col[["purple"]], lwd = 2)
      if (s > 0) segments(s, position_top - Q, s, position_top, col = ip_col[["purple"]], lwd = 2)
    }
  }
  x <- as.vector(rbind(k * cycle, (k + 1) * cycle))
  lines(x, rep(c(top, safety), shown), col = ip_col[["blue"]], lwd = 3)
  if (safety > 0) abline(h = safety, col = ip_col[["green"]], lty = 2, lwd = 2)
  abline(h = reorder, col = ip_col[["orange"]], lty = 2, lwd = 2)
  placed <- (k + 1) * cycle - rest
  points(placed, rep(rate * rest + safety, shown), pch = 19, cex = 1.3, col = ip_col[["orange"]])
  # One lead time: from placing an order until it arrives
  if (lead > 0 && placed[1] + lead <= end * (1 + 1e-9)) {
    y <- 0.55 * ylim[1]
    from <- placed[1]
    arrows(from, y, from + lead, y, length = 0.05, angle = 90, code = 3, lwd = 2,
           col = ip_col[["dark"]])
    label <- sprintf("lead time %s", ip_time(lead, unit))
    if (from + lead < 0.7 * end) {
      text(from + lead, y, label, pos = 4, cex = 0.85)
    } else if (from > 0.3 * end) {
      text(from, y, label, pos = 2, cex = 0.85)
    } else {
      ip_label(from + lead / 2, y, label, up = 0, cex = 0.85)
    }
  }
  show <- c(TRUE, long, TRUE, TRUE, safety > 0)
  ip_legend(c("Stock on hand", "Stock on hand + on the way",
              sprintf("Reorder point R = %s", ip_show(reorder)), "Order is placed",
              "Safety stock")[show],
            col = ip_col[c("blue", "purple", "orange", "orange", "green")][show],
            lty = c(1, 1, 2, NA, 2)[show], lwd = c(3, 2, 2, NA, 2)[show],
            pch = c(NA, NA, NA, 19, NA)[show])
}

# G(Q) = K lambda / Q + h Q / 2 (for the EPQ: h' instead of h)
ip_plot_cost <- function(D, K, h, Q, safety = 0, h_safety = h, current = NULL, epq = FALSE) {
  best <- sqrt(2 * K * D / h)
  G <- function(q) K * D / q + h * q / 2 + h_safety * safety
  xmax <- max(3 * best, 1.15 * current)
  q <- seq(best / 8, xmax, length.out = 400)
  star <- if (epq) "EPQ" else "EOQ"
  ip_par()
  ip_frame(c(0, xmax), c(0, 2.4 * G(best)),
           sprintf("Annual cost curves: %s and holding cost are equal at the %s",
                   if (epq) "setup" else "ordering", star),
           if (epq) "Production lot size Q (units)" else "Order quantity Q (units)",
           "Cost per year")
  segments(best, 0, best, G(best), lty = 2, col = ip_col[["dark"]])
  lines(q, K * D / q, col = ip_col[["green"]], lwd = 2)
  lines(q, h * q / 2 + h_safety * safety, col = ip_col[["purple"]], lwd = 2)
  lines(q, G(q), col = ip_col[["blue"]], lwd = 3)
  points(best, G(best), pch = 19, cex = 1.5, col = ip_col[["orange"]])
  ip_label(best, G(best), sprintf("Q* = %s, cost %s", ip_show(best), ip_show(G(best))), 1.1)
  if (!is.null(current)) {
    points(current, G(current), pch = 17, cex = 1.5, col = ip_col[["dark"]])
    label <- sprintf("Q = %s, cost %s", ip_show(current), ip_show(G(current)))
    if (current < 0.7 * best) {
      text(current, min(G(current), 2.2 * G(best)), label, pos = 4, offset = 0.9, cex = 0.9)
    } else {   # below the curve when the two points are close to each other
      ip_label(current, G(current), label, if (current - best < 0.25 * xmax) -1.1 else 1.1)
    }
  }
  show <- c(TRUE, TRUE, TRUE, TRUE, !is.null(current))
  ip_legend(c("Total cost G(Q)", if (epq) "Setup cost" else "Ordering cost",
              if (safety > 0) "Holding cost (with safety stock)" else "Holding cost",
              "Optimum Q*", "Current quantity")[show],
            col = ip_col[c("blue", "green", "purple", "orange", "dark")][show],
            lty = c(1, 1, 1, NA, NA)[show], lwd = c(3, 2, 2, NA, NA)[show],
            pch = c(NA, NA, NA, 19, 17)[show])
}

ip_plot_sensitivity <- function(best, current = NULL, epq = FALSE) {
  ratio <- function(x) (1 / x + x) / 2
  mine <- if (!is.null(current)) current / best
  xmax <- max(3, 1.15 * mine)
  xmin <- min(0.25, 0.85 * mine)
  x <- seq(xmin, xmax, length.out = 400)
  top <- max(2.2, 1.12 * ratio(mine))
  ip_par()
  ip_frame(c(0, xmax), c(0.9, top), "Sensitivity: how costly is a wrong lot size?",
           "Q / Q*  (1 = optimal lot size)", "G(Q) / G(Q*)", ylab_line = 3.4)
  lines(x, ratio(x), col = ip_col[["blue"]], lwd = 3)
  segments(c(0.5, 2), 0.9, c(0.5, 2), 1.25, lty = 3, col = ip_col[["dark"]])
  points(c(0.5, 2), c(1.25, 1.25), pch = 19, col = ip_col[["purple"]], cex = 1.3)
  points(1, 1, pch = 19, col = ip_col[["orange"]], cex = 1.5)
  text(0.5, 1.25, "1.25", pos = 4, cex = 0.9)
  if (is.null(mine) || abs(mine - 2) > 0.02) text(2, 1.25, "1.25", pos = 3, cex = 0.9)
  if (!is.null(mine)) {
    points(mine, ratio(mine), pch = 17, cex = 1.5, col = ip_col[["dark"]])
    text(mine, ratio(mine), sprintf("current: %s", ip_show(ratio(mine))),
         pos = if (mine > 1) 2 else 4, offset = 0.8, cex = 0.9)
  }
  show <- c(TRUE, TRUE, TRUE, !is.null(mine))
  ip_legend(c("Cost ratio", "Optimum", "Half or double of Q*: +25%",
              "Current quantity")[show],
            col = ip_col[c("blue", "orange", "purple", "dark")][show],
            lty = c(1, NA, NA, NA)[show], lwd = c(3, NA, NA, NA)[show],
            pch = c(NA, 19, 19, 17)[show])
}

# Stacked bars: ordering (setup) + holding cost of some lot sizes
ip_plot_cost_bars <- function(D, K, h, Q, labels, epq = FALSE) {
  parts <- rbind(K * D / Q, h * Q / 2)
  total <- colSums(parts)
  ip_par()
  n <- length(Q)
  ip_frame(c(0.4, n + 0.6), c(0, 1.18 * max(total)),
           "Annual cost of different lot sizes", "", "Cost per year", xaxt = "n")
  i <- seq_len(n)
  rect(i - 0.3, 0, i + 0.3, parts[1, ], col = ip_col[["green"]], border = NA)
  rect(i - 0.3, parts[1, ], i + 0.3, total, col = ip_col[["purple"]], border = NA)
  text(i, total, ip_show(total), pos = 3, cex = 0.95, font = 2)
  axis(1, at = i, labels = paste0(labels, "\nQ = ", ip_show(Q)), tick = FALSE, line = 0.9)
  ip_legend(c(if (epq) "Setup cost" else "Ordering cost", "Holding cost"), pch = 15,
            pt.cex = 1.6, col = ip_col[c("green", "purple")])
}

# ---- EPQ --------------------------------------------------------------------
ip_plot_epq <- function(Q, safety, reorder, rate, P, unit, cycles) {
  cycle <- Q / rate
  up <- Q / P
  H <- Q * (1 - rate / P)
  start <- (seq_len(cycles) - 1) * cycle
  end <- cycles * cycle
  top <- (H + safety) * 1.14
  ip_par()
  ip_frame(c(0, end), c(0, top),
           sprintf("Inventory level over time (Q = %s units per run)", ip_show(Q)),
           sprintf("Time (%ss)", unit), "Stock on hand (units)")
  rect(start, 0, start + up, top, col = "#1B9E7726", border = NA)
  abline(h = H + safety, lty = 3, lwd = 2, col = ip_col[["dark"]])
  if (safety > 0) abline(h = safety, lty = 2, lwd = 2, col = ip_col[["green"]])
  lead_line <- !is.na(reorder) && reorder > safety
  if (lead_line) abline(h = reorder, lty = 2, lwd = 2, col = ip_col[["orange"]])
  for (s in start) {
    lines(s + c(0, up, cycle), safety + c(0, H, 0), lwd = 3, col = ip_col[["blue"]])
  }
  text(end / 2, H + safety, sprintf("Maximum inventory = %s", ip_show(H + safety)),
       pos = 3, cex = 0.9)
  show <- c(TRUE, TRUE, lead_line, safety > 0)
  ip_legend(c(sprintf("Stock on hand (+%s, then -%s per %s)", ip_show(P - rate), ip_show(rate), unit),
              "Uptime (producing)", sprintf("R = %s", ip_show(reorder)), "Safety stock")[show],
            col = c(ip_col[["blue"]], "#1B9E7759", ip_col[["orange"]], ip_col[["green"]])[show],
            lty = c(1, NA, 2, 2)[show], lwd = c(3, NA, 2, 2)[show],
            pch = c(NA, 15, NA, NA)[show], pt.cex = 1.8)
}

# Produced units against sold units: the gap is the stock on hand.
ip_plot_epq_flow <- function(Q, rate, P, unit) {
  cycle <- Q / rate
  up <- Q / P
  H <- Q * (1 - rate / P)
  ip_par()
  ip_frame(c(0, 2 * cycle), c(0, 2.12 * Q), "Units produced and units used in two cycles",
           sprintf("Time (%ss)", unit), "Cumulative units")
  x <- c(0, up, cycle, cycle + up, 2 * cycle)
  made <- c(0, Q, Q, 2 * Q, 2 * Q)
  polygon(c(x, 0), c(made, 0), col = "#2C7BB626", border = NA)
  lines(x, made, lwd = 3, col = ip_col[["blue"]])
  lines(c(0, 2 * cycle), c(0, 2 * Q), lwd = 3, col = ip_col[["orange"]])
  for (s in c(0, cycle)) {
    base <- if (s == 0) 0 else Q
    segments(s + up, base + rate * up, s + up, base + Q, lwd = 2, lty = 2,
             col = ip_col[["dark"]])
  }
  ip_legend(c("Produced", "Used (demand)", "Stock on hand",
              sprintf("Maximum inventory = %s", ip_show(H))),
            col = c(ip_col[["blue"]], ip_col[["orange"]], "#2C7BB64D", ip_col[["dark"]]),
            lty = c(1, 1, NA, 2), lwd = c(3, 3, NA, 2), pch = c(NA, NA, 15, NA), pt.cex = 1.8)
}

# ---- Quantity discount ------------------------------------------------------
ip_price_colors <- function(n) {
  base <- ip_col[c("blue", "green", "purple", "orange", "dark")]
  if (n <= 5) unname(base[seq_len(n)]) else grDevices::colorRampPalette(base)(n)
}

ip_plot_discount <- function(tab, D, K) {
  n <- nrow(tab)
  col <- ip_price_colors(n)
  G <- function(i, q) {
    K * D / q + tab$Holding_per_unit[i] * (q / 2 + tab$Safety_stock[i]) + D * tab$Unit_price[i]
  }
  xmax <- 1.25 * max(tab$Minimum, tab$EOQ, tab$Candidate, na.rm = TRUE)
  from <- 0.4 * min(tab$EOQ)
  q <- seq(min(0.15 * min(tab$EOQ), xmax / 200), xmax, length.out = 1200)
  all_costs <- unlist(lapply(seq_len(n), function(i) G(i, q[q >= from])))
  span <- diff(range(all_costs))
  ip_par(right = 9)
  ip_frame(c(0, xmax), c(min(all_costs) - 0.06 * span, max(all_costs)),
           "Total annual cost G(Q) of every price", "Order quantity Q (units)",
           "Cost per year, with purchase", yaxs = "r", ylab_line = 5.3)
  if (n > 1) abline(v = tab$Minimum[-1], lty = 3, col = ip_col[["dark"]])
  for (i in seq_len(n)) {
    lines(q, G(i, q), col = col[i], lty = 2, lwd = 1.3)
    inside <- unique(c(max(tab$Minimum[i], q[1]), q[q > tab$Minimum[i] & q < tab$Next_break[i]],
                       min(tab$Next_break[i], xmax)))
    lines(inside, G(i, inside), col = col[i], lwd = 4)
  }
  points(tab$Candidate, tab$Total_cost, pch = 19, cex = 1.3, col = col)
  best <- which(tab$Best)
  points(tab$Candidate[best], tab$Total_cost[best], pch = 1, cex = 2.8, lwd = 3,
         col = ip_col[["dark"]])
  ip_label(tab$Candidate[best], tab$Total_cost[best],
           sprintf("best: Q = %s", ip_show(tab$Candidate[best])), -1.7, font = 2)
  ip_legend(c("valid part", "price not valid here", "candidate", "best order quantity"),
            lty = c(1, 2, NA, NA), lwd = c(4, 1.3, NA, 3), pch = c(NA, NA, 19, 1),
            col = ip_col[["dark"]])
  if (n <= 14) {
    usr <- par("usr")
    legend(usr[2], usr[4], xpd = TRUE, bty = "n", cex = 0.85, title = "Unit price",
           legend = ip_show(tab$Unit_price), col = col, lwd = 4)
  }
}

ip_plot_discount_bars <- function(tab) {
  tab <- tab[!is.na(tab$Candidate), ]
  n <- nrow(tab)
  i <- seq_len(n)
  labels <- ip_show(tab$Candidate)
  many <- n > 5
  old <- par(mfrow = c(1, 3), oma = c(0, 0, 0, 0))
  on.exit(par(old))
  panel <- function(main, lower, upper, colors, total) {
    par(mar = c(if (many) 6 else 4.4, 6.6, 4.4, 0.8), mgp = c(3, 0.7, 0), las = 1, bty = "l")
    ip_frame(c(0.4, n + 0.6), c(0, max(1.18 * max(total), 1e-9)), main, "", "Cost per year",
             xaxt = "n", ylab_line = 5.3)
    for (s in seq_len(ncol(upper))) {
      rect(i - 0.34, lower[, s], i + 0.34, upper[, s], col = colors[s], border = NA)
    }
    if (!many) text(i, total, ip_show(round(total)), pos = 3, cex = 0.95, xpd = TRUE)
    axis(1, at = i, labels = labels, tick = FALSE, las = if (many) 2 else 1, gap.axis = 0)
    title(xlab = "Candidate Q (units)", line = if (many) 4.6 else 2.6)
  }
  small <- cbind(tab$Ordering_cost, tab$Ordering_cost + tab$Holding_cost)
  panel("Ordering + holding cost", cbind(0, small[, 1]), small,
        ip_col[c("green", "purple")], small[, 2])
  ip_legend(c("Ordering", "Holding"), pch = 15, pt.cex = 1.6, col = ip_col[c("green", "purple")])
  panel("Purchase cost", cbind(rep(0, n)), cbind(tab$Purchase_cost), ip_col[["light"]],
        tab$Purchase_cost)
  panel("Extra total cost against the best", cbind(rep(0, n)), cbind(tab$Extra_cost),
        ip_col[["orange"]], tab$Extra_cost)
}

# Purchase cost of one order, C(Q) = price x Q: it drops at every breakpoint.
ip_plot_order_cost <- function(tab) {
  n <- nrow(tab)
  col <- ip_price_colors(n)
  xmax <- max(1.3 * max(tab$Minimum), 1.2 * tab$Candidate[tab$Best])
  end <- pmin(tab$Next_break, xmax)
  ip_par(right = 9)
  ip_frame(c(0, xmax), c(0, 1.06 * max(end * tab$Unit_price)),
           "Purchase cost of one order, C(Q) = unit price x Q",
           "Order quantity Q (units)", "Cost of one order", ylab_line = 5.3)
  if (n > 1) abline(v = tab$Minimum[-1], lty = 3, col = ip_col[["dark"]])
  segments(tab$Minimum, tab$Minimum * tab$Unit_price, end, end * tab$Unit_price,
           col = col, lwd = 4)
  best <- tab[tab$Best, ]
  points(best$Candidate, best$Candidate * best$Unit_price, pch = 1, cex = 2.6, lwd = 3)
  ip_legend(c("price breaks", "best order quantity"), lty = c(3, NA), pch = c(NA, 1),
            lwd = c(1, 3), col = ip_col[["dark"]])
  if (n <= 14) {
    usr <- par("usr")
    legend(usr[2], usr[4], xpd = TRUE, bty = "n", cex = 0.85, title = "Unit price",
           legend = ip_show(tab$Unit_price), col = col, lwd = 4)
  }
}

# ---- Newsvendor -------------------------------------------------------------
ip_news_range <- function(r) {
  if (is.null(r$distribution)) {
    c(max(0, min(r$mu - 4 * r$sd, if (r$starting > 0) r$starting)), max(r$mu + 4 * r$sd, r$starting, r$target))
  } else {
    x <- c(r$distribution$Demand, if (r$starting > 0) r$starting)
    pad <- max(0.06 * diff(range(x)), 0.5)
    c(max(0, min(x) - pad), max(x) + pad)
  }
}

ip_plot_demand <- function(r) {
  xlim <- ip_news_range(r)
  ip_par()
  if (is.null(r$distribution)) {
    x <- seq(xlim[1], xlim[2], length.out = 500)
    f <- stats::dnorm(x, r$mu, r$sd)
    ip_frame(xlim, c(0, 1.15 * max(f)), "Demand density f(x): the shaded area is the critical ratio",
             "Demand (units)", "f(x)")
    area <- x <= r$optimal
    if (any(area)) {
      polygon(c(xlim[1], x[area], r$optimal, r$optimal),
              c(0, f[area], stats::dnorm(r$optimal, r$mu, r$sd), 0),
              col = "#2C7BB640", border = NA)
    }
    lines(x, f, lwd = 3, col = ip_col[["blue"]])
  } else {
    d <- r$distribution
    ip_frame(xlim, c(0, 1.18 * max(d$f)), "Demand probabilities f(x): blue bars are covered by Q*",
             "Demand (units)", "Probability f(x)")
    gap <- if (nrow(d) > 1) min(diff(d$Demand)) else 1
    rect(d$Demand - 0.35 * gap, 0, d$Demand + 0.35 * gap, d$f, border = NA,
         col = ifelse(d$Demand <= r$optimal, ip_col[["blue"]], ip_col[["light"]]))
  }
  abline(v = r$mu, lty = 3, lwd = 2, col = ip_col[["dark"]])
  abline(v = r$optimal, lty = 2, lwd = 2, col = ip_col[["orange"]])
  if (r$starting > 0) abline(v = r$starting, lwd = 2, col = ip_col[["green"]])
  if (is.null(r$distribution)) {
    if (r$optimal > 0) {
      ip_label((r$optimal + min(r$mu, r$optimal) - r$sd) / 2, 0.25 * max(f),
               sprintf("F(Q*) = %.4f", r$ratio), 0)
    }
  } else if (nrow(d) <= 20) {
    ip_label(d$Demand, d$f, ip_show(round(d$f, 4)), cex = 0.85)
  }
  show <- c(TRUE, TRUE, r$starting > 0)
  ip_legend(c(sprintf("Q* = %s", ip_show(r$optimal)), sprintf("Mean demand = %s", ip_show(r$mu)),
              sprintf("Starting inventory u = %s", ip_show(r$starting)))[show],
            lty = c(2, 3, 1)[show], lwd = 2, col = ip_col[c("orange", "dark", "green")][show])
}

ip_plot_cdf <- function(r) {
  xlim <- ip_news_range(r)
  ip_par()
  ip_frame(xlim, c(0, 1.04), "Finding Q*: where F(Q) reaches the critical ratio",
           "Order-up-to quantity Q (units)", "F(Q) = P(demand <= Q)", ylab_line = 3.4)
  if (is.null(r$distribution)) {
    x <- seq(xlim[1], xlim[2], length.out = 400)
    lines(x, r$cdf(x), lwd = 3, col = ip_col[["blue"]])
  } else {
    d <- r$distribution
    lines(c(xlim[1], d$Demand, xlim[2]), c(0, d$F, 1), type = "s", lwd = 3, col = ip_col[["blue"]])
    points(d$Demand, d$F, pch = 19, col = ip_col[["blue"]])
  }
  segments(xlim[1], r$ratio, r$optimal, r$ratio, lty = 2, lwd = 2, col = ip_col[["purple"]])
  segments(r$optimal, 0, r$optimal, max(r$ratio, r$cdf(r$optimal)), lty = 2, lwd = 2,
           col = ip_col[["orange"]])
  ip_legend(c("F(Q)", sprintf("Critical ratio = %.4f", r$ratio),
              sprintf("Q* = %s", ip_show(r$optimal))),
            lty = c(1, 2, 2), lwd = c(3, 2, 2), col = ip_col[c("blue", "purple", "orange")])
}

ip_plot_news_cost <- function(r) {
  xlim <- ip_news_range(r)
  x <- sort(unique(c(seq(xlim[1], xlim[2], length.out = 400), r$distribution$Demand)))
  ip_par()
  ip_frame(xlim, c(0, 1.05 * max(r$G(x))), "Expected cost G(Q): too many against too few units",
           "Units available at the start of the period, Q", "Expected cost")
  lines(x, r$co * r$left(x), lwd = 2, col = ip_col[["green"]])
  lines(x, r$cu * r$short(x), lwd = 2, col = ip_col[["purple"]])
  lines(x, r$G(x), lwd = 3, col = ip_col[["blue"]])
  segments(r$stock[2], 0, r$stock[2], r$cost[2], lty = 2, col = ip_col[["dark"]])
  points(r$stock[2], r$cost[2], pch = 19, cex = 1.5, col = ip_col[["orange"]])
  ip_label(r$stock[2], r$cost[2],
           sprintf("Q = %s, cost %s", ip_show(r$stock[2]), ip_show(r$cost[2])), 1.2)
  ip_legend(c("Expected cost G(Q)", "Leftover units x co", "Units short x cu", "This policy"),
            lty = c(1, 1, 1, NA), lwd = c(3, 2, 2, NA), pch = c(NA, NA, NA, 19),
            col = ip_col[c("blue", "green", "purple", "orange")])
}

# =============================================================================
# 5. RESULT TABLES AND SENTENCES
# =============================================================================

# "Order 200 units when the stock falls to 75 units; this happens about every
# 4 weeks." When the lead time is longer than the cycle, the orders that are
# already on the way are named as well.
ip_policy_sentence <- function(item, Q, R, on_way, cycle, unit, cost, cost_name,
                               price = NULL, epq = FALSE) {
  start <- if (epq) "start a production run of" else "order"
  when <- if (is.na(R)) "" else sprintf(" when the stock falls to %s units", ip_show(R))
  way <- if (on_way > 0) {
    sprintf(" (%s %s already on the way at that moment)", ip_show(on_way),
            if (on_way == 1) "order is" else "orders are")
  } else ""
  at <- if (is.null(price)) "" else sprintf(" at %s per unit", ip_show(price))
  sprintf("%s: %s %s units%s%s%s; this happens about every %s and costs %s per year (%s).",
          item, start, ip_show(Q), at, when, way, ip_time(cycle, unit),
          ip_fmt(cost, if (cost >= 1000) 0 else 2), cost_name)
}

# Results of ip_lot() as a table with one row per measure.
ip_policy_table <- function(tab, unit, scale, epq, has_cost) {
  row <- function(measure, in_units, column, times = 1) {
    data.frame(Measure = measure, Unit = in_units, t(tab[[column]] * times),
               stringsAsFactors = FALSE)
  }
  order <- if (epq) "run" else "order"
  time <- paste0(unit, "s")
  out <- rbind(
    row(if (epq) "Lot size Q" else "Order quantity Q", "units", "Quantity"),
    row(if (epq) "Reorder point R (stock on hand)" else
      "Reorder point R (stock on hand)", "units", "Reorder_point"),
    if (!epq) row("Orders already on the way", "orders", "Orders_on_way"),
    if (!epq) row("Stock on hand + on the way when ordering", "units", "Position"),
    row("Safety stock", "units", "Safety_stock"),
    row(paste0("Number of ", order, "s per year"), paste0(order, "s"), "Orders_per_year"),
    row(paste0("Time between ", order, "s T"), time, "Cycle_years", scale),
    if (epq) row("Uptime T1 (producing)", time, "Uptime_years", scale),
    if (epq) row("Downtime T2 (not producing)", time, "Downtime_years", scale),
    row("Maximum inventory", "units", "Maximum_inventory"),
    row(if (epq) "Annual setup cost" else "Annual ordering cost", "per year", "Ordering_cost"),
    row("Annual holding cost", "per year", "Holding_cost"),
    row(if (epq) "Annual setup + holding cost" else "Annual ordering + holding cost",
        "per year", "Cost"),
    row("Extra cost compared with the exact optimum", "per year", "Extra_cost"),
    row("Cost ratio G(Q) / G(Q*)", "", "Cost_ratio"),
    if (has_cost) row(if (epq) "Annual production cost" else "Annual purchase cost",
                      "per year", "Purchase_cost"),
    if (has_cost) row("Total annual cost with unit cost", "per year", "Total_cost")
  )
  names(out)[-(1:2)] <- c(Exact = "Exact optimum", Rounded = "Rounded policy (use this)",
                          Current = "Current quantity")[tab$Policy]
  out
}

# Numbers of a table as readable text (the download keeps the numbers).
ip_text_table <- function(df) {
  numeric_cols <- vapply(df, is.numeric, logical(1))
  df[numeric_cols] <- lapply(df[numeric_cols], ip_show)
  names(df) <- gsub("_", " ", names(df))
  df
}

# Join the sentences of a note and leave out the empty ones.
ip_note <- function(...) {
  text <- unlist(list(...))
  paste(text[nzchar(text)], collapse = " ")
}

ip_steps <- function(...) {
  steps <- list(...)
  steps <- steps[!vapply(steps, is.null, logical(1))]
  as.data.frame(stats::setNames(as.data.frame(do.call(rbind, steps), stringsAsFactors = FALSE),
                                c("Step", "Calculation", "Result")))
}

# =============================================================================
# 6. MENU
# =============================================================================

inventory_menu <- function() {
  panels <- lapply(names(ip_methods), function(k) {
    tabPanel(ip_methods[[k]], ip_ui(paste0("inventory_", k), k))
  })
  do.call(navbarMenu, c(list("Inventory Planning"), panels))
}

inventory_server <- function() {
  for (k in names(ip_methods)) ip_server(paste0("inventory_", k), k)
}

# =============================================================================
# 7. USER INTERFACE
# =============================================================================

# Example values: Worksheet problems 14, 15, 17, 18 and slide Example 3 (EOQ).
ip_defaults <- list(
  eoq = list(item = "Pump housing", d = 1000, du = "year", lead = 3, display = "week",
             K = 10, basis = "direct", h = 0.5, rate = 10, cost = 5, q = 360),
  epq = list(item = "Door handle", d = 200, du = "day", lead = 0, display = "day",
             K = 2000, basis = "rate", h = 12, rate = 20, cost = 60, q = 6000),
  discount = list(item = "Wheel rim", d = 10000, du = "year", lead = 0, display = "week",
                  K = 5000, basis = "rate", h = 100, rate = 25),
  news = list(item = "Gift box", cost = 120)
)

ip_tables <- list(
  abc = data.frame(
    Item = paste0("S", 1:10),
    Annual_demand = c(6000, 2000, 3, 1750, 1000, 3000, 50, 20, 4000, 1000),
    Unit_cost = c(2, 100, 5000, 20, 5, 50, 200, 2000, 2, 25),
    stringsAsFactors = FALSE
  ),
  discount = data.frame(Minimum_quantity = c(0, 800, 2000, 5000),
                        Unit_price = c(420, 400, 380, 370)),
  news = data.frame(Demand = 1000 * (8:14), Probability = c(1, 2, 4, 5, 4, 3, 1))
)

ip_accept <- c(".csv", ".xlsx", ".xls")

ip_ui <- function(id, k) {
  ns <- NS(id)
  def <- ip_defaults[[k]]
  num <- function(key, label, value, min = 0, step = "any") {
    numericInput(ns(key), label, value = value, min = min, step = step)
  }
  unit <- function(key, label, selected) {
    selectInput(ns(key), label, choices = c("day", "week", "month", "year"),
                selected = selected)
  }
  lot <- k %in% c("eoq", "epq", "discount")
  plots <- switch(
    k,
    abc = c(plot = "The bars are the annual $ volume of the items; the line adds them up.",
            plot2 = "Class A has few items but most of the money, so it needs the tightest control.",
            plot3 = "The steeper the curve at the start, the more important the first items are."),
    eoq = c(plot = "An order is placed at every orange point and arrives one lead time later.",
            plot2 = paste("A small Q means many orders; a large Q means much stock.",
                          "Q* is where both costs are equal."),
            plot3 = "The curve is flat near Q*, so a small error in Q costs little.",
            plot4 = "Half and double of Q* cost the same: 25% more than the optimum."),
    epq = c(plot = paste("Stock rises at the rate P - \u03bb while the machine produces",
                         "and falls at the rate \u03bb afterwards."),
            plot2 = "Same idea as the EOQ, with h' = h(1 - \u03bb/P) instead of h.",
            plot3 = paste("Units are used while the lot is being made,",
                          "so the maximum inventory is smaller than Q."),
            plot4 = "The simple EOQ ignores the production rate, so its lot is too small."),
    discount = c(plot = "Each price has its own curve, but only the thick part can be used.",
                 plot2 = "A larger lot raises the holding cost but can lower the purchase cost.",
                 plot3 = "The lower price applies to all units of the order.",
                 plot4 = "Stock level when the best order quantity is used."),
    news = c(plot = "Q* covers a share of the demand cases equal to the critical ratio.",
             plot2 = "Read from the critical ratio across to F(Q), then down to Q*.",
             plot3 = paste("Too much stock costs co per unit, too little costs cu per unit;",
                           "the policy is at the bottom."))
  )

  sidebarLayout(
    sidebarPanel(
      width = 4,
      h3(ip_methods[[k]]),
      hr(),

      # ---- Data source and upload ----
      if (k == "abc") tagList(
        num("a", "Class A limit (% of the annual $ volume)", 80),
        num("b", "Class B limit (cumulative %)", 95),
        helpText("The item that crosses a limit stays in the class in which it started."),
        radioButtons(ns("source"), "Data source",
                     choices = c("Editable table" = "manual", "Upload Excel or CSV" = "upload"))
      ) else checkboxInput(ns("import"), "Load item data from Excel or CSV", FALSE),
      conditionalPanel(
        if (k == "abc") "input.source == 'upload'" else "input.import", ns = ns,
        fileInput(ns("file"), "Item file (.xlsx, .xls or .csv)", accept = ip_accept),
        uiOutput(ns("sheet_ui")),
        uiOutput(ns("columns")),
        if (k != "abc") tagList(
          textOutput(ns("loaded")),
          actionButton(ns("load"), "Load this item again"),
          helpText("The values go into the boxes below, where you can still change them.")
        ),
        downloadButton(ns("template"), "Download example CSV"),
        hr()
      ),

      # ---- Item ----
      if (k != "abc") textInput(ns("item"), "Item code", def$item),
      if (k %in% c("eoq", "epq")) {
        num("cost", "Unit cost c (needed for I x c; otherwise optional)", def$cost)
      },
      if (k == "news") num("cost", "Unit cost c", def$cost),

      # ---- Demand, time and costs ----
      if (lot) tagList(
        h4("Demand and time"),
        num("d", "Demand rate \u03bb (units per time unit below)", def$d),
        unit("du", "Demand time unit", def$du),
        if (k == "epq") tagList(
          num("P", "Production rate P (units per time unit below)", 600),
          unit("pu", "Production time unit", "day")
        ),
        num("lead", if (k == "epq") "Lead time to start a run (0 if none)" else "Lead time \u03c4",
            def$lead),
        unit("lu", "Lead time unit", "day"),
        num("days", "Working days per year", 250, 1, 1),
        unit("display", "Show times in", def$display),
        helpText("Everything is converted to years first:",
                 "1 year = your working days = 52 weeks = 12 months."),
        num("ss", "Safety stock (units, optional)", 0),
        h4("Costs"),
        num("K", if (k == "epq") "Setup cost K per production run" else "Ordering cost K per order",
            def$K),
        radioButtons(ns("basis"), "Holding cost",
                     choices = c("Enter h directly" = "direct", "h = I x c" = "rate"),
                     selected = def$basis),
        conditionalPanel("input.basis == 'direct'", ns = ns,
                         num("h", "Holding cost h (per unit per YEAR)", def$h)),
        conditionalPanel("input.basis == 'rate'", ns = ns,
                         num("rate", "Annual interest rate I (%)", def$rate)),
        if (k != "discount") tagList(
          checkboxInput(ns("tryq"), if (k == "epq") "Compare with a current lot size" else
            "Compare with a current order quantity", FALSE),
          conditionalPanel("input.tryq", ns = ns, num("q", "Current quantity (units)", def$q))
        ),
        num("cycles", "Number of cycles in the inventory graph", 4, 1, 1)
      ),

      # ---- Newsvendor ----
      if (k == "news") tagList(
        num("sell", "Selling price", 300),
        num("salvage", "Salvage value of a leftover unit", 70),
        num("penalty", "Penalty cost for a lost customer (optional)", 0),
        num("u", "Starting inventory u (units)", 0),
        h4("Demand"),
        radioButtons(ns("kind"), "Demand distribution",
                     choices = c("Normal" = "normal", "Discrete table" = "discrete")),
        conditionalPanel("input.kind == 'normal'", ns = ns,
                         num("mu", "Mean demand", 11100),
                         num("sd", "Standard deviation", 1500))
      ),
      if (k %in% c("discount", "news")) conditionalPanel(
        if (k == "news") "input.kind == 'discrete'" else "true", ns = ns,
        fileInput(ns("distfile"),
                  if (k == "news") "Upload the demand table (optional)" else
                    "Upload the price breaks (optional)", accept = ip_accept),
        uiOutput(ns("dsheet_ui")),
        helpText(if (k == "news") paste(
          "Two columns: demand and probability. Frequencies (number of past",
          "periods with this demand) are also accepted.") else
            "Two columns: minimum quantity of the range and unit price.")
      )
    ),

    mainPanel(
      width = 8,
      if (k %in% names(ip_tables)) conditionalPanel(
        switch(k, abc = "input.source == 'manual'", discount = "true",
               news = "input.kind == 'discrete'"), ns = ns,
        h4(switch(k, abc = "Item list", discount = "Price ranges", news = "Demand table")),
        helpText(switch(
          k, abc = "Enter the item codes, the annual demand and the unit costs.",
          discount = paste("Enter the smallest quantity of each range and its unit price.",
                           "A range ends where the next one starts; the last one has no limit."),
          news = "Enter the demand values with their probabilities or frequencies.")),
        uiOutput(ns("editor")),
        actionButton(ns("add"), "Add row", icon = icon("plus")),
        actionButton(ns("remove"), "Remove last row", icon = icon("minus")),
        actionButton(ns("reset"), "Restore example", icon = icon("rotate-left")),
        hr()
      ),
      h3(if (k == "abc") "Result" else "Recommended policy"),
      div(style = paste("border-left: 5px solid #2C7BB6; background-color: #EEF4F9;",
                        "padding: 14px; font-size: 18px; font-weight: 600;"),
          textOutput(ns("summary"))),
      br(),
      textOutput(ns("note")),
      h4(switch(k, abc = "ABC table", discount = "Comparison of the prices", "Policy and cost table")),
      div(style = if (k == "abc") "overflow: auto; max-height: 560px;" else "overflow-x: auto;",
          style = if (k == "discount") "font-size: 12.5px;",
          tableOutput(ns("table"))),
      fluidRow(
        column(6, downloadButton(ns("download"), if (k == "abc") "Download ABC results (CSV)" else
          "Download policy table (CSV)")),
        column(6, radioButtons(ns("csvtype"), NULL, inline = TRUE,
                               choices = c("Comma CSV" = "comma",
                                           "Semicolon CSV (Turkish Excel)" = "semicolon")))
      ),
      h4(switch(k, abc = "Summary of the classes", discount = "Best order quantity",
                "Calculation steps")),
      div(style = "overflow-x: auto;", tableOutput(ns("extra"))),
      hr(),
      h4("Graphs"),
      lapply(names(plots), function(p) tagList(
        plotOutput(ns(p), height = "400px"), helpText(plots[[p]]), br()
      ))
    )
  )
}

# =============================================================================
# 8. SERVER
# =============================================================================

ip_server <- function(id, k) {
  force(k)
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    is_excel <- function(name) tolower(tools::file_ext(name)) %in% c("xlsx", "xls")

    # Sheet list of an Excel file (only shown when there is more than one).
    sheets <- function(file) {
      if (is.null(file) || !is_excel(file$name)) return(character(0))
      tryCatch(readxl::excel_sheets(file$datapath), error = function(e) character(0))
    }
    sheet_box <- function(key, file) {
      s <- sheets(file)
      if (length(s) > 1) selectInput(ns(key), "Sheet", choices = s)
    }
    chosen_sheet <- function(key, file) {
      if (isTRUE(input[[key]] %in% sheets(file))) input[[key]] else 1
    }

    # ---- Editable table ----
    if (k %in% names(ip_tables)) {
      # Every new table gets a new version number, so old cells cannot
      # overwrite the new values.
      state <- reactiveVal(list(version = 1, data = ip_tables[[k]]))
      set_rows <- function(df) {
        state(list(version = isolate(state()$version) + 1, data = df))
      }
      cell <- function(v, i, j) paste("cell", v, i, j, sep = "_")

      output$editor <- renderUI({
        s <- state()
        df <- s$data
        heads <- gsub("_", " ", names(df))
        if (k == "news") heads[2] <- "Probability or frequency"
        body <- lapply(seq_len(nrow(df)), function(i) {
          tags$tr(lapply(seq_len(ncol(df)), function(j) {
            key <- ns(cell(s$version, i, j))
            tags$td(if (is.character(df[[j]])) {
              textInput(key, NULL, value = df[i, j], width = "100%")
            } else {
              numericInput(key, NULL, value = df[i, j], min = 0, step = "any", width = "100%")
            })
          }))
        })
        div(style = "max-height: 350px; overflow: auto; margin-bottom: 8px;",
            tags$table(class = "table table-condensed",
                       tags$thead(tags$tr(lapply(heads, tags$th))), tags$tbody(body)))
      })

      current <- reactive({
        s <- state()
        df <- s$data
        for (i in seq_len(nrow(df))) for (j in seq_len(ncol(df))) {
          value <- input[[cell(s$version, i, j)]]
          if (!is.null(value)) df[i, j] <- value
        }
        df
      })

      observeEvent(input$add, {
        df <- current()
        new <- df[nrow(df), , drop = FALSE]
        if (k == "abc") {
          new[1, 1] <- paste0("Item-", nrow(df) + 1)
          new[1, 2:3] <- NA
        } else {
          step <- if (nrow(df) > 1) df[nrow(df), 1] - df[nrow(df) - 1, 1] else 1
          new[1, 1] <- new[1, 1] + step
          if (k == "news") new[1, 2] <- 0
        }
        set_rows(rbind(df, new))
      })
      observeEvent(input$remove, {
        df <- current()
        if (nrow(df) > 1) set_rows(df[-nrow(df), , drop = FALSE])
      })
      observeEvent(input$reset, set_rows(ip_tables[[k]]))

      if (k != "abc") {
        output$dsheet_ui <- renderUI(sheet_box("dsheet", input$distfile))
        observe({
          req(input$distfile)
          sheet <- chosen_sheet("dsheet", input$distfile)
          tryCatch({
            set_rows(if (k == "news") ip_read_distribution(input$distfile, sheet)
                     else ip_read_breaks(input$distfile, sheet))
            showNotification("The table was loaded from the file.", type = "message")
          }, error = function(e) {
            showNotification(conditionMessage(e), type = "error", duration = 10)
          })
        })
      }
    }

    # ---- Item file ----
    labels <- switch(
      k,
      abc = c(item = "Item code", d = "Annual demand", cost = "Unit cost"),
      news = c(item = "Item code", cost = "Unit cost", sell = "Selling price",
               salvage = "Salvage value", penalty = "Penalty cost",
               u = "Starting inventory", mu = "Mean demand", sd = "Standard deviation"),
      c(item = "Item code", d = "Demand", du = "Demand time unit",
        if (k == "epq") c(P = "Production rate", pu = "Production time unit"),
        lead = "Lead time", lu = "Lead time unit", days = "Working days per year",
        ss = "Safety stock", K = if (k == "epq") "Setup cost" else "Ordering cost",
        h = "Holding cost h per year", rate = "Interest rate I (%)",
        if (k != "discount") c(cost = "Unit cost", q = "Current quantity"))
    )

    output$sheet_ui <- renderUI(sheet_box("sheet", input$file))

    uploaded <- reactive({
      req(input$file)
      tryCatch(ip_read(input$file, chosen_sheet("sheet", input$file)),
               error = function(e) validate(need(FALSE, conditionMessage(e))))
    })

    # Column chosen for every value; "" means that the file does not have it.
    column_map <- reactive({
      df <- uploaded()
      map <- ip_guess(df, names(labels))
      for (key in names(map)) {
        value <- input[[paste0("map_", key)]]
        if (!is.null(value) && (!nzchar(value) || value %in% names(df))) map[[key]] <- value
      }
      map
    })

    output$columns <- renderUI({
      df <- uploaded()
      guess <- ip_guess(df, names(labels))
      boxes <- lapply(names(labels), function(key) {
        selectInput(ns(paste0("map_", key)), labels[[key]],
                    choices = c("(not in the file)" = "", names(df)),
                    selected = guess[[key]], selectize = FALSE)
      })
      if (k == "abc") return(tagList(h5("Check the columns:"), boxes,
                                     helpText(attr(df, "note"))))
      items <- if (nzchar(guess[["item"]])) df[[guess[["item"]]]] else rep(NA, nrow(df))
      items[is.na(items)] <- paste("Row", which(is.na(items)))
      tagList(
        selectInput(ns("row"), sprintf("Item to plan (%d in the file)", nrow(df)),
                    choices = stats::setNames(seq_len(nrow(df)), items), selectize = FALSE),
        tags$details(tags$summary("Check the columns", style = "display: list-item; cursor: pointer;"),
                     boxes),
        helpText(attr(df, "note"))
      )
    })

    loaded <- reactiveVal("")
    output$loaded <- renderText(loaded())

    # Put the values of the chosen item into the input boxes.
    if (k != "abc") observe({
      req(isTRUE(input$import))
      input$load
      df <- uploaded()
      map <- column_map()
      row <- suppressWarnings(as.integer(input$row))
      if (length(row) != 1 || is.na(row) || row > nrow(df)) row <- 1
      tryCatch({
        values <- ip_item_values(df, map, labels, row)
        ip_check(length(setdiff(names(values), "item")) > 0, paste(
          "No known column was found in this file. Open \"Check the columns\"",
          "and choose the columns."))
        for (key in names(values)) {
          v <- values[[key]]
          if (key == "item") {
            updateTextInput(session, "item", value = v)
          } else if (key %in% c("du", "lu", "pu")) {
            updateSelectInput(session, key, selected = v)
          } else if (key == "q") {
            updateCheckboxInput(session, "tryq", value = !is.na(v))
            if (!is.na(v)) updateNumericInput(session, "q", value = v)
          } else if (is.na(v) && key %in% c("ss", "penalty", "u")) {
            updateNumericInput(session, key, value = 0)
          } else {
            updateNumericInput(session, key, value = v)
          }
        }
        # Use h when the file has it, otherwise I x c.
        if (any(c("h", "rate") %in% names(values))) {
          direct <- !is.null(values$h) && !is.na(values$h)
          updateRadioButtons(session, "basis", selected = if (direct) "direct" else "rate")
        }
        no_unit <- c(d = "du", P = "pu", lead = "lu")
        no_unit <- names(no_unit)[names(no_unit) %in% names(values) &
                                    !no_unit %in% names(values)]
        loaded(paste0(
          "Loaded: ", values$item, ". ",
          if (length(no_unit)) paste0(
            "The file gives no time unit for: ",
            paste(tolower(labels[no_unit]), collapse = ", "), ". Check it below.") else ""
        ))
      }, error = function(e) {
        loaded(paste("Not loaded.", conditionMessage(e)))
        showNotification(conditionMessage(e), type = "error", duration = 10)
      })
    })

    output$template <- downloadHandler(
      filename = function() paste0(k, "_example.csv"),
      content = function(file) {
        example <- switch(
          k, abc = ip_tables$abc,
          eoq = data.frame(Item = c("Pump housing", "Chip"), Demand = c(1000, 3600),
                           Demand_unit = "year", Ordering_cost = c(10, 2000),
                           Holding_cost = c(0.5, 40), Unit_cost = c(5, 200),
                           Lead_time = c(3, 4.5), Lead_time_unit = c("day", "month"),
                           Working_days = 250),
          epq = data.frame(Item = "Door handle", Demand = 200, Demand_unit = "day",
                           Production_rate = 600, Production_unit = "day", Setup_cost = 2000,
                           Interest_rate_pct = 20, Unit_cost = 60, Working_days = 250),
          discount = data.frame(Item = "Wheel rim", Demand = 10000, Demand_unit = "year",
                                Ordering_cost = 5000, Interest_rate_pct = 25, Lead_time = 0,
                                Lead_time_unit = "day", Working_days = 250),
          news = data.frame(Item = "Gift box", Unit_cost = 120, Selling_price = 300,
                            Salvage_value = 70, Penalty_cost = 0, Starting_inventory = 0,
                            Mean_demand = 11100, Std_dev = 1500)
        )
        ip_csv(example, file)
      }
    )

    # =========================================================================
    # 9. CALCULATION
    # =========================================================================
    num <- function(key, label, positive = FALSE) ip_num(input[[key]], label, positive)

    calculate_abc <- function() {
      if (identical(input$source, "upload")) {
        ip_check(!is.null(input$file), "Please upload an item file.")
        df <- uploaded()
        map <- column_map()
        for (key in names(labels)) {
          ip_check(nzchar(map[[key]]), sprintf("Select the column for %s.", labels[[key]]))
        }
        ip_check(!anyDuplicated(unlist(map)), "Select three different columns.")
        code <- df[[map[["item"]]]]
        demand <- ip_column(df, map[["d"]], "Annual demand", code)
        cost <- ip_column(df, map[["cost"]], "Unit cost", code)
        unit <- ip_unit_in(map[["d"]])
      } else {
        df <- current()
        code <- df[[1]]
        demand <- df[[2]]
        cost <- df[[3]]
        unit <- "year"
      }
      a <- num("a", "The class A limit")
      b <- num("b", "The class B limit")
      tab <- ip_abc(code, demand, cost, a, b)
      classes <- ip_abc_classes(tab)
      count <- function(i) sprintf("%d %s", classes$Number_of_items[i],
                                   if (classes$Number_of_items[i] == 1) "item is" else "items are")
      show <- tab
      show$Percent_of_total <- sprintf("%.2f%%", tab$Percent_of_total)
      show$Cumulative_percent <- sprintf("%.2f%%", tab$Cumulative_percent)
      extra <- classes
      extra$Percent_of_items <- sprintf("%.1f%%", classes$Percent_of_items)
      extra$Percent_of_volume <- sprintf("%.1f%%", classes$Percent_of_volume)
      list(
        table = show, csv = tab, extra = extra, tab = tab, classes = classes, a = a, b = b,
        align = "rlrrrrrc", extra_align = "crrrr",
        summary = sprintf(paste(
          "Control the class A items most tightly: %s class A (%.1f%% of the items, %.1f%%",
          "of the annual $ volume), %s class B and %s class C."),
          count(1), classes$Percent_of_items[1], classes$Percent_of_volume[1],
          count(2), count(3)),
        note = paste0(
          "Annual $ volume = annual demand x unit cost. Total: ", ip_show(sum(tab$Annual_volume)), ".",
          if (!is.na(unit) && unit != "year") paste0(
            " Warning: the demand column looks like demand per ", unit,
            ". ABC analysis needs the annual demand.") else "")
      )
    }

    calculate_news <- function(item) {
      normal <- !identical(input$kind, "discrete")
      df <- if (!normal) current()
      penalty <- if (is.na(input$penalty)) 0 else num("penalty", "Penalty cost")
      cost <- num("cost", "Unit cost")
      sell <- num("sell", "Selling price")
      salvage <- num("salvage", "Salvage value")
      r <- ip_news(
        cost = cost, sell = sell, salvage = salvage, penalty = penalty,
        starting = num("u", "Starting inventory"),
        mu = if (normal) num("mu", "Mean demand", TRUE),
        sd = if (normal) num("sd", "Standard deviation", TRUE),
        demand = if (!normal) df[[1]], probability = if (!normal) df[[2]]
      )
      row <- function(measure, unit, value) {
        data.frame(Measure = measure, Unit = unit, `Exact optimum` = value[1],
                   `Rounded policy (use this)` = value[length(value)],
                   check.names = FALSE, stringsAsFactors = FALSE)
      }
      tab <- rbind(
        row("Overage cost co", "per unit", r$co),
        row("Underage cost cu", "per unit", r$cu),
        row("Critical ratio cu / (cu + co)", "", round(r$ratio, 4)),
        row("Best stock level Q*", "units", c(r$optimal, r$target)),
        row("Starting inventory u", "units", r$starting),
        row("Units to order", "units", r$order),
        row("Stock after ordering", "units", r$stock),
        row("Probability that all demand is met F(Q)", "", round(r$met, 4)),
        row("Expected leftover units", "units", r$leftover),
        row("Expected units short", "units", r$shortage),
        row("Expected cost G(Q)", "per period", r$cost)
      )
      rounding <- if (r$target == r$optimal) NULL else
        c("Rounded up", sprintf("%s to the next whole unit", ip_show(r$optimal)), ip_show(r$target))
      steps <- ip_steps(
        c("Overage cost", sprintf("co = c - salvage = %s - %s", ip_show(cost), ip_show(salvage)),
          ip_show(r$co)),
        c("Underage cost", sprintf("cu = price - c + penalty = %s - %s + %s", ip_show(sell),
                                   ip_show(cost), ip_show(penalty)), ip_show(r$cu)),
        c("Critical ratio", sprintf("cu / (cu + co) = %s / (%s + %s)", ip_show(r$cu),
                                    ip_show(r$cu), ip_show(r$co)), sprintf("%.4f", r$ratio)),
        if (normal) c("z value", sprintf("F(z) = %.4f", r$ratio), sprintf("%.4f", r$z)),
        if (normal) c("Best stock level", sprintf("Q* = \u03bc + z\u03c3 = %s + (%.4f)(%s)",
                                                  ip_show(r$mu), r$z, ip_show(r$sd)),
                      ip_show(r$optimal))
        else c("Best stock level", sprintf("Smallest Q with F(Q) \u2265 %.4f; F(%s) = %.4f", r$ratio,
                                           ip_show(r$optimal), r$cdf(r$optimal)), ip_show(r$optimal)),
        rounding,
        c("Units to order", sprintf("Q* - u = %s - %s%s", ip_show(r$target), ip_show(r$starting),
                                    if (r$starting > r$target) " (not negative)" else ""),
          ip_show(r$order[2]))
      )
      nearest <- floor(r$optimal + 0.5)
      list(
        table = ip_text_table(tab), csv = cbind(Item = item, tab), extra = steps, news = r,
        align = "llrr", extra_align = "llr",
        summary = if (r$order[2] > 0) sprintf(
          paste("%s: order %s units before the period starts%s;",
                "the expected cost of leftover and missing units is %s."),
          item, ip_show(r$order[2]),
          if (r$starting > 0) sprintf(", because Q* = %s and %s units are already in stock",
                                      ip_show(r$target), ip_show(r$starting)) else "",
          ip_show(r$cost[2]))
        else sprintf(
          paste("%s: do not order, because the %s units in stock already reach Q* = %s;",
                "the expected cost of leftover and missing units is %s."),
          item, ip_show(r$starting), ip_show(r$target), ip_show(r$cost[2])),
        note = ip_note(
          "Expected cost G(Q) = co x expected leftover units + cu x expected units short.",
          switch(r$kind, frequency = sprintf(
            "The table was read as frequencies: each value was divided by the total, %s.",
            ip_show(sum(df[[2]]))),
            percentage = "The table was read as percentages.", ""),
          if (!normal) sprintf("Mean demand is %s and its standard deviation %s.",
                               ip_show(r$mu), ip_show(r$sd)) else "",
          if (normal && nearest != r$target) sprintf(paste(
            "The app always rounds up; rounding to the nearest unit, as the book does,",
            "gives %s with expected cost %s."), ip_show(nearest), ip_show(r$G(nearest))) else "")
      )
    }

    calculate_lot <- function(item) {
      epq <- k == "epq"
      units <- ip_periods(num("days", "Working days per year", TRUE))
      d <- num("d", "Demand", TRUE)
      D <- d * units[[input$du]]
      tau <- num("lead", "Lead time")
      lead <- tau / units[[input$lu]]
      show <- input$display
      scale <- units[[show]]
      K <- num("K", if (epq) "Setup cost" else "Ordering cost", TRUE)
      safety <- if (is.na(input$ss)) 0 else num("ss", "Safety stock")
      cycles <- num("cycles", "Number of cycles", TRUE)
      ip_check(cycles == floor(cycles) && cycles <= 20,
               "The number of cycles must be a whole number from 1 to 20.")
      direct <- identical(input$basis, "direct")
      h <- if (direct) num("h", "Holding cost h", TRUE)
      rate <- if (!direct) num("rate", "Interest rate I", TRUE) / 100
      small_rate <- if (!direct && rate < 0.01) sprintf(
        "Check the interest rate: %s%% per year is very low (for 25%% enter 25, not 0.25).",
        ip_show(100 * rate))
      demand_step <- c("Demand per year", sprintf("\u03bb = %s per %s x %s", ip_show(d), input$du,
                                                 ip_show(units[[input$du]])), ip_show(D))
      lead_step <- c("Lead time in years", sprintf("\u03c4 = %s / %s", ip_time(tau, input$lu),
                                                   ip_show(units[[input$lu]])), ip_show(lead))

      if (k == "discount") {
        df <- current()
        tab <- ip_discount(D, K, df[[1]], df[[2]], rate = rate, h = h, safety = safety, lead = lead)
        best <- tab[tab$Best, ]
        range <- ip_range_text(tab$Minimum, tab$Next_break)
        place <- c(inside = "Yes", below = "No (below)", above = "No (above)")[tab$Place]
        display <- data.frame(
          Best = ifelse(tab$Best, "BEST", ""), Range = range, Unit_price = tab$Unit_price, h = tab$Holding_per_unit, EOQ = tab$EOQ,
          `Realizable?` = place, Candidate_Q = tab$Candidate,
          Ordering_cost = tab$Ordering_cost, Holding_cost = tab$Holding_cost,
          Purchase_cost = tab$Purchase_cost, Total_cost = tab$Total_cost,
          check.names = FALSE, stringsAsFactors = FALSE)
        csv <- cbind(Item = item, display, Extra_cost = tab$Extra_cost,
                     Orders_per_year = D / tab$Candidate, Time_between_orders = tab$Cycle_years * scale,
                     Time_unit = show, Safety_stock = tab$Safety_stock,
                     Reorder_point = tab$Reorder_point, Orders_on_the_way = tab$Orders_on_way)
        extra <- ip_steps(
          demand_step,
          c("EOQ at the best price", "\u221a(2K\u03bb / h)", ip_show(best$EOQ)),
          c("Best order quantity", sprintf("Lowest total cost, at price %s", ip_show(best$Unit_price)),
            ip_show(best$Candidate)),
          c("Total annual cost", sprintf("K\u03bb/Q + hQ/2 + c\u03bb = %s + %s + %s",
                                         ip_show(best$Ordering_cost), ip_show(best$Holding_cost),
                                         ip_show(best$Purchase_cost)), ip_show(best$Total_cost)),
          c("Orders per year", "\u03bb / Q", ip_show(D / best$Candidate)),
          c("Time between orders", "T = Q / \u03bb", ip_time(best$Cycle_years * scale, show)),
          c("Orders already on the way", "Full cycles in the lead time", ip_show(best$Orders_on_way)),
          c("Reorder point", if (best$Orders_on_way > 0) "R = \u03bb\u03c4 - orders on the way x Q" else
            "R = \u03bb\u03c4", ip_show(best$Reorder_point))
        )
        if (safety > 0) extra$Calculation[8] <- paste(extra$Calculation[8], "+ safety stock")
        return(list(
          table = ip_text_table(display), csv = csv, extra = extra, tab = tab, D = D, K = K,
          best = best, scale = scale, unit = show, lead = lead * scale, cycles = cycles,
          align = "clrrrlrrrrr", extra_align = "llr",
          summary = ip_policy_sentence(item, best$Candidate, best$Reorder_point,
                                       best$Orders_on_way, best$Cycle_years * scale, show,
                                       best$Total_cost, "ordering + holding + purchase",
                                       price = best$Unit_price),
          note = ip_note("The price of a range applies to all units of the order.",
                       "If the EOQ is below its range, the candidate is the breakpoint;",
                       "if it is above, the range is ignored because the next price is lower.",
                       if (direct) "The same h is used for every price." else "h = I x c is different for every price.",
                       small_rate)
        ))
      }

      # ---- EOQ and EPQ ----
      cost <- if (is.na(input$cost) && direct) NA else num("cost", "Unit cost", !direct)
      if (!direct) h <- rate * cost
      P <- if (epq) num("P", "Production rate P", TRUE) * units[[input$pu]] else Inf
      current_q <- if (isTRUE(input$tryq)) num("q", "Current quantity", TRUE)
      tab <- ip_lot(D, K, h, cost, lead, safety, P, current_q)
      use <- tab[2, ]
      n <- use$Orders_on_way
      T_show <- ip_time(use$Cycle_years * scale, show)
      policy <- ip_policy_table(tab, show, scale, epq, !is.na(cost))
      h2 <- h * (1 - D / P)
      star <- if (epq) "EPQ" else "EOQ"
      hs <- if (epq) "h'" else "h"
      steps <- ip_steps(
        demand_step,
        if (epq) c("Production rate per year", sprintf("P = %s per %s x %s", ip_show(input$P), input$pu,
                                                       ip_show(units[[input$pu]])), ip_show(P)),
        c("Holding cost per unit per year", if (direct) "h, entered directly" else
          sprintf("h = I x c = %s x %s", ip_show(rate), ip_show(cost)), ip_show(h)),
        if (epq) c("Modified holding cost", sprintf("h' = h(1 - \u03bb/P) = %s x (1 - %s / %s)",
                                                    ip_show(h), ip_show(D), ip_show(P)), ip_show(h2)),
        c(paste("Optimal lot size,", star), sprintf("Q* = \u221a(2K\u03bb / %s) = \u221a(2 x %s x %s / %s)", hs,
                                                    ip_show(K), ip_show(D), ip_show(h2)),
          ip_show(tab$Quantity[1])),
        c("Rounded up", "Whole units", ip_show(use$Quantity)),
        c(if (epq) "Time between runs" else "Time between orders",
          sprintf("T = Q / \u03bb = %s / %s = %s year", ip_show(use$Quantity), ip_show(D),
                  ip_show(use$Cycle_years)), T_show),
        if (epq) c("Uptime", sprintf("T1 = Q / P = %s / %s", ip_show(use$Quantity), ip_show(P)),
                   ip_time(use$Uptime_years * scale, show)),
        if (epq) c("Downtime", "T2 = T - T1", ip_time(use$Downtime_years * scale, show)),
        if (epq) c("Maximum inventory", sprintf("H = Q(1 - \u03bb/P)%s", if (safety > 0) " + safety stock" else ""),
                   ip_show(use$Maximum_inventory)),
        c("Annual cost", sprintf("G(Q) = K\u03bb/Q + %sQ/2%s = %s + %s", hs,
                                 if (safety > 0) " + h x safety stock" else "",
                                 ip_show(use$Ordering_cost), ip_show(use$Holding_cost)),
          ip_show(use$Cost)),
        lead_step,
        if (!epq) c("Orders already on the way", sprintf("\u03c4 / T = %s, keep the full cycles",
                                                         ip_show(lead / use$Cycle_years)), ip_show(n)),
        c("Reorder point", paste0("R = \u03bb\u03c4", if (safety > 0) " + safety stock",
                                  if (n > 0) sprintf(" - %s x %s", ip_show(n), ip_show(use$Quantity)),
                                  " = ", ip_show(D * lead), if (safety > 0) paste(" +", ip_show(use$Safety_stock)),
                                  if (n > 0) paste(" -", ip_show(n * use$Quantity)), ", rounded up"),
          if (is.na(use$Reorder_point)) "-" else ip_show(use$Reorder_point))
      )
      exact_multiple <- n > 0 && abs(lead / use$Cycle_years - n) < 1e-6
      list(
        table = ip_text_table(policy), csv = cbind(Item = item, policy), extra = steps, tab = tab,
        use = use, D = D, K = K, h = h, h2 = h2, P = P, scale = scale, unit = show,
        lead = lead * scale, cycles = cycles, current_q = if (!is.null(current_q)) tab$Quantity[3],
        align = paste0("ll", strrep("r", nrow(tab))), extra_align = "llr",
        summary = ip_policy_sentence(item, use$Quantity, use$Reorder_point, n,
                                     use$Cycle_years * scale, show, use$Cost,
                                     if (epq) "setup + holding" else "ordering + holding", epq = epq),
        note = ip_note(
          if (tab$Quantity[2] - tab$Quantity[1] > 1e-6) sprintf(
            "Rounding %s up to %s units costs %s more per year.", ip_show(tab$Quantity[1]),
            ip_show(tab$Quantity[2]),
            if (tab$Extra_cost[2] < 0.01) "less than 0.01" else ip_show(tab$Extra_cost[2])),
          if (n > 0) paste(
            "The lead time is longer than the cycle, so part of the lead-time demand is covered",
            "by the orders that are already on the way."),
          if (exact_multiple) "One of these orders arrives at the moment the new order is placed.",
          if (is.na(use$Reorder_point)) paste(
            "The lead time is longer than the downtime, so the next run must be requested while",
            "the machine is still producing. No reorder point is shown; use the time between runs."),
          if (!is.null(current_q)) sprintf(
            "The current quantity %s costs %s per year, %s (%.1f%%) more than the exact optimum.",
            ip_show(tab$Quantity[3]), ip_show(tab$Cost[3]), ip_show(tab$Extra_cost[3]),
            100 * tab$Extra_cost[3] / tab$Cost[1]),
          small_rate)
      )
    }

    result <- reactive({
      tryCatch({
        if (k == "abc") return(calculate_abc())
        item <- trimws(input$item)
        ip_check(nzchar(item), "Enter an item code.")
        if (k == "news") calculate_news(item) else calculate_lot(item)
      }, error = function(e) {
        message <- conditionMessage(e)
        validate(need(FALSE, if (nzchar(message)) message else "Fill in all the boxes."))
      })
    })

    # =========================================================================
    # 10. OUTPUTS
    # =========================================================================
    output$summary <- renderText(result()$summary)
    output$note <- renderText(result()$note)
    output$table <- renderTable(ip_text_table(result()$table), striped = TRUE, bordered = TRUE,
                                na = "", spacing = "xs", align = function() result()$align)
    output$extra <- renderTable(ip_text_table(result()$extra), striped = TRUE, bordered = TRUE,
                                na = "", spacing = "xs",
                                align = function() result()$extra_align)

    output$download <- downloadHandler(
      filename = function() paste0("inventory_", k, "_results.csv"),
      content = function(file) {
        df <- tryCatch(result()$csv, error = function(e) {
          data.frame(Message = conditionMessage(e))
        })
        names(df) <- gsub("_", " ", names(df))
        ip_csv(df, file, identical(input$csvtype, "semicolon"))
      }
    )

    draw <- function(name, graph) {
      output[[name]] <- renderPlot(execOnResize = TRUE, {
        r <- result()
        old <- par(no.readonly = TRUE)
        on.exit(par(old))
        graph(r)
      }, res = 90)
    }

    if (k == "abc") {
      draw("plot", function(r) ip_plot_pareto(r$tab, r$a, r$b))
      draw("plot2", function(r) ip_plot_class_share(r$classes))
      draw("plot3", function(r) ip_plot_abc_curve(r$tab))
    } else if (k == "eoq") {
      draw("plot", function(r) ip_plot_inventory(
        r$use$Quantity, r$use$Safety_stock, r$use$Reorder_point, r$D / r$scale, r$lead,
        r$unit, r$cycles))
      draw("plot2", function(r) ip_plot_cost(r$D, r$K, r$h, r$use$Quantity, r$use$Safety_stock,
                                             current = r$current_q))
      draw("plot3", function(r) ip_plot_sensitivity(r$tab$Quantity[1], r$current_q))
      draw("plot4", function(r) {
        best <- r$tab$Quantity[1]
        ip_plot_cost_bars(r$D, r$K, r$h, c(best / 2, best, 2 * best, r$current_q),
                          c("Half of Q*", "Optimal Q*", "Double of Q*",
                            if (!is.null(r$current_q)) "Current"))
      })
    } else if (k == "epq") {
      draw("plot", function(r) ip_plot_epq(
        r$use$Quantity, r$use$Safety_stock, r$use$Reorder_point, r$D / r$scale, r$P / r$scale,
        r$unit, r$cycles))
      draw("plot2", function(r) ip_plot_cost(r$D, r$K, r$h2, r$use$Quantity, r$use$Safety_stock,
                                             r$h, r$current_q, epq = TRUE))
      draw("plot3", function(r) ip_plot_epq_flow(r$use$Quantity, r$D / r$scale, r$P / r$scale, r$unit))
      draw("plot4", function(r) ip_plot_cost_bars(
        r$D, r$K, r$h2, c(sqrt(2 * r$K * r$D / r$h), r$tab$Quantity[1], r$current_q),
        c("Simple EOQ", "Optimal EPQ", if (!is.null(r$current_q)) "Current"), epq = TRUE))
    } else if (k == "discount") {
      draw("plot", function(r) ip_plot_discount(r$tab, r$D, r$K))
      draw("plot2", function(r) ip_plot_discount_bars(r$tab))
      draw("plot3", function(r) ip_plot_order_cost(r$tab))
      draw("plot4", function(r) ip_plot_inventory(
        r$best$Candidate, r$best$Safety_stock, r$best$Reorder_point, r$D / r$scale, r$lead,
        r$unit, r$cycles))
    } else {
      draw("plot", function(r) ip_plot_demand(r$news))
      draw("plot2", function(r) ip_plot_cdf(r$news))
      draw("plot3", function(r) ip_plot_news_cost(r$news))
    }
  })
}
