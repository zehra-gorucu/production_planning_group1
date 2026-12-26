# =============================================================================
# forecast_utils.R
# Shared helpers for the Forecasting modules (data input, error measures,
# regression-based initial values, plots and result tables).
#
# Notation follows Nahmias & Olsen, "Production and Operations Analysis", Ch. 2:
#   D_t : observed value (demand) in period t
#   F_t : one-step-ahead forecast for period t (made in period t - 1)
#   e_t : forecast error, e_t = F_t - D_t
#   MAD = mean(|e_t|), MSE = mean(e_t^2), MAPE = mean(|e_t / D_t|) * 100
#
# All functions start with "fc_" so they do not clash with other modules.
# =============================================================================

# ---- Example data sets (from the textbook, the slides and the worksheet) -----
fc_examples <- list(
  "Engine failures (Book Example 2.2)" = data.frame(
    Quarter  = 1:8,
    Failures = c(200, 250, 175, 186, 225, 285, 305, 190)
  ),
  "Wallace Garden shed sales (Slides)" = data.frame(
    Month = month.abb,
    Sales = c(10, 12, 13, 16, 19, 23, 26, 30, 28, 18, 16, 14)
  ),
  "Demand with a trend: 2, 4, ..., 24 (Slide 37)" = data.frame(
    Period = 1:12,
    Demand = seq(2, 24, by = 2)
  ),
  "Wacker Distributors annual sales (Slides)" = data.frame(
    Year        = 1:10,
    Televisions = rep(250, 10),
    Radios      = seq(300, 390, by = 10),
    CD_Players  = c(110, 100, 120, 140, 170, 150, 160, 190, 200, 190)
  ),
  "Midwestern Manufacturing demand (Slide 52)" = data.frame(
    Time   = 1:7,
    Demand = c(74, 79, 80, 90, 105, 142, 122)
  ),
  "Bridge traffic, 4 weeks x 5 days (Book Example 2.6)" = data.frame(
    Week = rep(1:4, each = 5),
    Day  = rep(c("Mon", "Tue", "Wed", "Thu", "Fri"), times = 4),
    Cars = c(16.2, 12.2, 14.2, 17.3, 22.5,
             17.3, 11.5, 15.0, 17.6, 23.5,
             14.6, 13.1, 13.0, 16.9, 21.9,
             16.1, 11.8, 12.9, 16.6, 24.3)
  ),
  "Turner Industries quarterly sales (Slides)" = data.frame(
    Year    = rep(1:3, each = 4),
    Quarter = rep(1:4, times = 3),
    Sales   = c(108, 125, 150, 141, 116, 134, 159, 152, 123, 142, 168, 165)
  ),
  "Two seasons of quarterly demand (Book Example 2.7)" = data.frame(
    Period = 1:8,
    Demand = c(10, 20, 26, 17, 12, 23, 30, 22)
  ),
  "Beverage sales, 2 years x 4 quarters (Worksheet 8)" = data.frame(
    Year    = rep(1:2, each = 4),
    Quarter = rep(1:4, times = 2),
    Sales   = c(80, 120, 160, 100, 90, 130, 170, 110)
  ),
  "Mutual Savings Bank balance, 60 months (Slide 88)" = data.frame(
    Month = 1:60,
    EOM = c(360.07, 361.22, 358.77, 360.27, 360.14, 362.16, 362.90, 361.88, 360.92, 361.31,
            362.29, 367.38, 371.03, 373.73, 373.46, 375.52, 374.80, 375.46, 375.42, 374.37,
            372.31, 373.77, 372.78, 374.13, 374.88, 376.74, 374.84, 375.62, 375.46, 377.69,
            380.12, 382.29, 383.27, 387.98, 394.04, 403.42, 412.73, 423.42, 429.95, 437.82,
            441.70, 446.66, 447.96, 449.12, 449.23, 454.16, 456.69, 465.12, 470.41, 475.60,
            475.86, 480.26, 483.43, 488.54, 493.18, 494.24, 493.48, 498.19, 500.06, 506.68)
  ),
  "Airline passengers, 1949-1960 (Book Table 2.3)" = data.frame(
    Year       = rep(1949:1960, each = 12),
    Month      = rep(month.abb, times = 12),
    Passengers = as.numeric(datasets::AirPassengers)
  )
)

# ---- Reading numbers -------------------------------------------------------

# Remove spaces, currency and percent signs around a number written as text.
fc_clean_number <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- trimws(gsub("[\u00a0\u2007\u2009\u202f]", " ", x))
  x <- gsub("\u2212", "-", x)
  x <- sub("^\\((.+)\\)$", "-\\1", x)                       # (125) means -125
  sign <- "(\\$|%|\u20ac|\u00a3|\u20ba|USD|EUR|TRY|TL)"
  x <- sub(paste0("^([-+]?) *", sign, " *"), "\\1", x, ignore.case = TRUE)
  x <- sub(paste0(" *", sign, "$"), "", x, ignore.case = TRUE)
  x <- sub("^\\+", "", x)
  grouped <- grepl("^-?[0-9]{1,3}([ '][0-9]{3})+([.,][0-9]+)?$", x)   # 1 250 or 1'250
  x[grouped] <- gsub("[ ']", "", x[grouped])
  x
}

# Convert text to numbers. "1,250" can mean 1250 or 1.25, so the decimal mark is
# decided from the WHOLE column:
#   1. dec: chosen by the user ("." or ",")
#   2. cells that can be read in one way only (12,5  1.250,50  1,250.50  0.125)
#   3. the size of the whole numbers in the same column (ref: extra numbers)
#   4. hint: the usual decimal mark of the file type; otherwise 3 digits after
#      the mark are taken as thousands
# Returns the values and, when the choice was not certain, a note for the user.
fc_parse_numbers <- function(x, dec = NULL, hint = NULL, ref = NULL, use_size = TRUE) {
  if (is.numeric(x)) return(list(value = as.numeric(x), note = NULL))
  x <- fc_clean_number(x)
  is <- function(pattern) grepl(pattern, x)
  whole   <- is("^-?[0-9]+$")
  sci     <- is("^-?[0-9]+([.][0-9]+)?[eE][-+]?[0-9]+$")
  amb_dot <- is("^-?[1-9][0-9]{0,2}[.][0-9]{3}$")
  amb_com <- is("^-?[1-9][0-9]{0,2},[0-9]{3}$")
  point <- !amb_dot & is("^-?([0-9]*[.][0-9]+|[0-9]+[.]|[0-9]{1,3}(,[0-9]{3})+[.][0-9]*|[0-9]{1,3}(,[0-9]{3}){2,})$")
  comma <- !amb_com & is("^-?([0-9]*,[0-9]+|[0-9]+,|[0-9]{1,3}([.][0-9]{3})+,[0-9]*|[0-9]{1,3}([.][0-9]{3}){2,})$")
  as_point <- function(s) suppressWarnings(as.numeric(gsub(",", "", s)))
  as_comma <- function(s) suppressWarnings(as.numeric(sub(",", ".", gsub(".", "", s, fixed = TRUE), fixed = TRUE)))

  value <- rep(NA_real_, length(x))
  value[whole | sci] <- as.numeric(x[whole | sci])
  amb <- amb_dot | amb_com
  note <- NULL
  mark <- dec
  if (is.null(mark)) {
    if (any(point) != any(comma)) {
      mark <- if (any(point)) "." else ","
    } else if (any(point) || (any(amb_dot) && any(amb_com))) {
      # Both marks are used as decimals: read the clear cells one by one only.
      value[point] <- as_point(x[point])
      value[comma] <- as_comma(x[comma])
      note <- "The column mixes decimal commas and decimal points."
      if (any(amb)) note <- paste(note, sprintf(
        "\"%s\" could not be read safely; please choose the number format.", x[amb][1]))
      return(list(value = value, note = note))
    } else if (any(amb)) {
      used <- if (any(amb_dot)) "." else ","
      other <- if (used == ".") "," else "."
      sizes <- abs(c(value[whole], ref))
      sizes <- sizes[is.finite(sizes) & sizes > 0]
      big <- stats::median(abs(as.numeric(sub("[.,]", "", x[amb]))))
      mark <- if (use_size && length(sizes) > 0) {
        size <- stats::median(sizes)
        if (abs(log(big / size)) <= abs(log(big / 1000 / size))) other else used
      } else if (!is.null(hint)) hint else other
      first <- x[amb][1]
      read_as <- if (mark == ".") as_point(first) else as_comma(first)
      note <- sprintf(paste("Numbers such as \"%s\" can be read in two ways. \"%s\" was read as %s.",
                            "If this is wrong, choose the number format below the file box."),
                      first, first, format(read_as, big.mark = "", digits = 15))
    } else mark <- "."
  }
  # With a chosen decimal mark, a cell that does not fit it stays unread (NA).
  fits <- if (mark == ".") is("^-?([0-9]*|[0-9]{1,3}(,[0-9]{3})+)([.][0-9]*)?$") else
    is("^-?([0-9]*|[0-9]{1,3}([.][0-9]{3})+)(,[0-9]*)?$")
  todo <- fits & is("[0-9]") & !whole & !sci
  value[todo] <- if (mark == ".") as_point(x[todo]) else as_comma(x[todo])
  list(value = value, note = note)
}

# Numbers from a column or from typed text; NA for cells that are not numbers.
fc_to_numeric <- function(x) {
  fc_parse_numbers(x, hint = ".", use_size = FALSE)$value
}

# Read a typed list such as "3, 2, 1" or "0,5; 0,3; 0,2" (NA = not a number).
fc_parse_list <- function(text) {
  text <- trimws(paste(as.character(text), collapse = " "))
  if (!nzchar(text)) return(numeric(0))
  words <- strsplit(text, "[[:space:]]+")[[1]]
  pieces <- if (grepl(";", text)) strsplit(text, ";")[[1]] else
    if (length(words) > 1 && all(grepl("^[0-9]+,[0-9]+$", words))) words else
      strsplit(text, "[,[:space:]]+")[[1]]
  pieces <- trimws(pieces)
  pieces <- pieces[nzchar(pieces)]
  suppressWarnings(as.numeric(sub(",", ".", pieces, fixed = TRUE)))
}

# ---- Reading files ------------------------------------------------------------

# All cells of a file as text, plus the cells that are real numbers in Excel.
fc_read_cells <- function(path, filename, sheet = NULL) {
  ext <- tolower(tools::file_ext(filename))
  if (!ext %in% c("xlsx", "xls", "csv", "txt")) {
    stop("Unsupported file type '.", ext, "'. Please upload .xlsx, .xls or .csv.")
  }
  size <- file.size(path)
  if (is.na(size) || size == 0) stop("The file is empty.")
  bytes <- readBin(path, "raw", n = size)
  starts <- function(...) length(bytes) >= ...length() && all(bytes[seq_len(...length())] == as.raw(c(...)))
  is_xlsx <- starts(0x50, 0x4b)
  is_xls  <- starts(0xd0, 0xcf, 0x11, 0xe0)

  if (is_xlsx || is_xls) {
    if (is.null(sheet) || !nzchar(sheet)) sheet <- 1
    reader <- if (is_xlsx) readxl::read_xlsx else readxl::read_xls
    cells <- suppressMessages(reader(path, sheet = sheet, col_names = FALSE, col_types = "list"))
    if (nrow(cells) == 0 || ncol(cells) == 0) stop("The sheet is empty.")
    as_text <- function(v) {
      if (length(v) == 0 || is.na(v[1])) return(NA_character_)
      if (inherits(v, "POSIXt") || inherits(v, "Date")) return(format(v[1], "%Y-%m-%d"))
      if (is.numeric(v)) return(format(v[1], digits = 15, scientific = FALSE, trim = TRUE))
      trimws(as.character(v[1]))
    }
    as_number <- function(v) if (is.numeric(v) && length(v) > 0 && !inherits(v, "POSIXt")) as.numeric(v[1]) else NA_real_
    text   <- vapply(cells, function(col) vapply(col, as_text, ""), character(nrow(cells)))
    native <- vapply(cells, function(col) vapply(col, as_number, 0), numeric(nrow(cells)))
    dim(text) <- dim(native) <- dim(cells)
    hint <- NULL
  } else {
    if (ext %in% c("xlsx", "xls")) stop("This is not a valid Excel file. Please save it again as .xlsx or .csv.")
    if (starts(0xff, 0xfe)) {
      content <- iconv(list(bytes[-(1:2)]), "UTF-16LE", "UTF-8")
    } else {
      if (starts(0xef, 0xbb, 0xbf)) bytes <- bytes[-(1:3)]
      content <- rawToChar(bytes[bytes != as.raw(0)])
      # Excel on a Turkish Windows saves CSV files in code page 1254, not UTF-8.
      content <- if (validUTF8(content)) `Encoding<-`(content, "UTF-8") else iconv(content, "CP1254", "UTF-8")
    }
    lines <- strsplit(content, "\r\n|\n|\r")[[1]]
    sep <- NULL
    if (length(lines) && grepl("^\"?sep=.\"?$", lines[1])) {
      sep <- sub("^\"?sep=(.)\"?$", "\\1", lines[1])
      lines <- lines[-1]
    }
    filled <- lines[grepl("[^[:space:],;]", lines)]
    if (length(filled) == 0) stop("The file is empty.")
    bare <- gsub("\"[^\"]*\"", "", filled)
    share <- function(s) mean(grepl(s, bare, fixed = TRUE))
    decimal_column <- FALSE
    if (is.null(sep)) {
      sep <- if (share(";") >= 0.5) ";" else if (share("\t") >= 0.5) "\t" else ","
      # One column with decimal commas: 12,5 is one number, not two cells.
      decimal_column <- sep == "," && !grepl(",", bare[1], fixed = TRUE) && share(",") > 0 &&
        all(grepl("^ *-?[0-9]+(,[0-9]+)? *$", bare[-1]))
      if (decimal_column) sep <- ";"
    }
    fields <- lengths(regmatches(bare, gregexpr(sep, sub(paste0("[", sep, "[:space:]]+$"), "", bare), fixed = TRUE))) + 1L
    if (sep == "," && length(fields) > 1 && fields[1] > 1 && all(fields[-1] > fields[1])) {
      stop("The rows have more columns than the header. If the numbers use decimal commas, ",
           "save the file with semicolons (;) between the columns, or as .xlsx.")
    }
    width <- max(lengths(regmatches(bare, gregexpr(sep, bare, fixed = TRUE)))) + 1L
    text <- as.matrix(utils::read.table(
      text = lines, sep = sep, quote = "\"", header = FALSE, fill = TRUE, colClasses = "character",
      col.names = paste0("V", seq_len(width)), na.strings = character(0), comment.char = "",
      strip.white = TRUE, blank.lines.skip = FALSE, encoding = "UTF-8"))
    dimnames(text) <- NULL
    native <- matrix(NA_real_, nrow(text), ncol(text))
    hint <- if (sep == "," && !decimal_column) "." else ","
  }
  text[!is.na(text) & !nzchar(trimws(text))] <- NA_character_
  list(text = text, native = native, hint = hint)
}

# Read an Excel (.xlsx / .xls) or CSV file into a data frame. Empty rows and
# columns, title lines and total rows are skipped. dec: decimal mark in text
# cells ("." or ","), NULL = decide from the data. Remarks for the user are kept
# in attr(, "fc_notes"): one list entry per column and "file" for the whole file.
fc_read_file <- function(path, filename, sheet = NULL, dec = NULL) {
  cells <- fc_read_cells(path, filename, sheet)
  text <- cells$text
  native <- cells$native
  notes <- list()
  file_notes <- character(0)
  keep <- function(rows, cols = TRUE) {
    text <<- text[rows, cols, drop = FALSE]
    native <<- native[rows, cols, drop = FALSE]
  }

  if (all(is.na(text))) stop("The file has no data.")
  keep(TRUE, colSums(!is.na(text)) > 0)
  row_filled <- rowSums(!is.na(text))
  if (ncol(text) > 1) {
    keep(row_filled > 0)
  } else {                      # one column: an empty cell in the middle is a missing value
    keep(seq(min(which(row_filled > 0)), max(which(row_filled > 0))))
  }
  # Title lines above the table have one filled cell only.
  while (ncol(text) > 1 && nrow(text) > 2 && sum(!is.na(text[1, ])) == 1 &&
         max(rowSums(!is.na(text))) > 1) keep(-1)

  # The first row is the header unless it already contains data.
  number <- function(i) {
    v <- fc_parse_numbers(text[i, ], dec, cells$hint)$value
    ifelse(is.na(native[i, ]), v, native[i, ])
  }
  first <- number(1)
  has_header <- TRUE
  if (any(!is.na(first))) {
    # Numbers in the header are labels: 2022, 2023, 2024 or "Day, 1, 2, 3".
    v <- first[!is.na(first)]
    years <- all(v >= 1900 & v <= 2100)
    has_header <- if (length(v) >= 2) {
      all(diff(v) == 1) && (years || (v[1] == 1 && any(is.na(first))))
    } else if (years && any(is.na(first)) && nrow(text) > 1) {
      below <- vapply(seq_len(nrow(text))[-1], function(i) number(i)[!is.na(first)], 0)
      any(!is.na(below)) && !all(below >= 1900 & below <= 2100, na.rm = TRUE)
    } else FALSE
  }
  if (has_header) {
    header <- text[1, ]
    keep(-1)
  } else {
    header <- rep(NA_character_, ncol(text))
    file_notes <- c(file_notes, "The file has no header row, so the first row was used as data.")
  }
  if (nrow(text) == 0) stop("The file has a header but no data rows.")
  header[is.na(header)] <- paste("Column", seq_along(header))[is.na(header)]
  header <- make.unique(header, sep = " ")

  # A "Total" or "Average" row is not a period.
  if (ncol(text) > 1) {
    total <- grepl("^(grand total|total|toplam|genel toplam|sum|average|ortalama)[ :]*$", tolower(text[, 1]))
    if (any(total) && !all(total)) {
      file_notes <- c(file_notes, sprintf("The row \"%s\" was not used as a period.", text[which(total)[1], 1]))
      keep(!total)
    }
  }

  columns <- lapply(seq_len(ncol(text)), function(j) {
    is_text <- !is.na(text[, j]) & is.na(native[, j])
    value <- native[, j]
    if (any(is_text)) {
      parsed <- fc_parse_numbers(text[is_text, j], dec, cells$hint, ref = native[, j])
      value[is_text] <- parsed$value
      remark <- parsed$note
      if (any(grepl("%", text[is_text, j]) & !is.na(parsed$value))) {
        remark <- c(remark, "Percent signs were removed (12% is read as 12).")
      }
      if (length(remark)) notes[[header[j]]] <<- remark
    }
    if (all(is.na(value) == is.na(text[, j]))) return(value)
    # Some cells are not numbers: keep the text, write the numbers with a point.
    out <- text[, j]
    ok <- !is.na(value)
    out[ok] <- format(value[ok], digits = 15, scientific = FALSE, trim = TRUE)
    unclear <- ok & grepl("[.][0-9]{3}$", out)
    out[unclear] <- paste0(out[unclear], "0")
    out
  })
  df <- as.data.frame(columns, col.names = seq_along(columns), stringsAsFactors = FALSE)
  names(df) <- header
  notes$file <- file_notes
  attr(df, "fc_notes") <- notes
  df
}

# Names of the columns that contain at least min_n numbers (default two).
fc_numeric_columns <- function(df, min_n = 2) {
  ok <- vapply(df, function(col) sum(!is.na(fc_to_numeric(col))) >= min_n, logical(1))
  names(df)[ok]
}

# ---- Data input: UI + server (used by every forecasting module) ------------

fc_data_ui <- function(ns, default_example = names(fc_examples)[1]) {
  tagList(
    radioButtons(ns("src"), "Data source",
                 choices = c("Example data" = "example", "Upload a file" = "upload"),
                 selected = "example", inline = TRUE),
    conditionalPanel(
      "input.src == 'upload'", ns = ns,
      fileInput(ns("file"), "Excel (.xlsx, .xls) or CSV file",
                accept = c(".xlsx", ".xls", ".csv", ".txt")),
      selectInput(ns("numfmt"), "Numbers written as text",
                  choices = c("Detect automatically" = "auto",
                              "Decimal point: 1,250.5" = ".",
                              "Decimal comma: 1.250,5" = ",")),
      helpText("One row per period, oldest period first, column names in the first row."),
      uiOutput(ns("sheet_ui"))
    ),
    conditionalPanel(
      "input.src == 'example'", ns = ns,
      selectInput(ns("example"), "Example data set",
                  choices = names(fc_examples), selected = default_example)
    ),
    uiOutput(ns("column_ui"))
  )
}

# The column that is most likely the demand series (the last one that is not
# just a period number).
fc_default_column <- function(df, cols) {
  hit <- grep("demand|sales|talep|sat\u0131\u015f|satis", cols, ignore.case = TRUE, value = TRUE)
  if (length(hit)) return(hit[length(hit)])
  is_index <- vapply(cols, function(nm) {
    v <- fc_to_numeric(df[[nm]])
    grepl("^(period|month|week|day|year|quarter|time|t|no|ay|hafta|y\u0131l|d\u00f6nem)$", nm, ignore.case = TRUE) ||
      (!anyNA(v) && length(v) > 1 && all(diff(v) == 1))
  }, logical(1))
  if (any(!is_index)) cols[max(which(!is_index))] else cols[length(cols)]
}

# Returns a reactive list: values (numeric vector), name (column name), dropped
# (number of missing cells left out), notes and warnings (text for the user).
# gaps: what to do with a missing value in the middle of the series:
#   "stop"  - ask the user to complete the data (trend, seasonal, Box-Jenkins)
#   "close" - leave the period out and warn the user (stationary methods)
fc_data_server <- function(input, output, session, gaps = c("stop", "close"), min_n = 3) {
  gaps <- match.arg(gaps)
  ns <- session$ns

  is_excel <- function(name) tolower(tools::file_ext(name)) %in% c("xlsx", "xls")
  sheet_names <- function(file) tryCatch(readxl::excel_sheets(file$datapath), error = function(e) character(0))

  output$sheet_ui <- renderUI({
    req(input$src == "upload", input$file)
    if (!is_excel(input$file$name)) return(NULL)
    sheets <- sheet_names(input$file)
    if (length(sheets) <= 1) return(NULL)
    selectInput(ns("sheet"), "Sheet", choices = sheets)
  })

  raw <- reactive({
    if (identical(input$src, "example")) {
      req(input$example)
      return(fc_examples[[input$example]])
    }
    validate(need(!is.null(input$file),
                  "Please upload an Excel or CSV file (or choose 'Example data')."))
    # A sheet chosen for an earlier file may not exist in the new one.
    sheet <- NULL
    if (is_excel(input$file$name)) {
      sheet <- if (!is.null(input$sheet) && input$sheet %in% sheet_names(input$file)) input$sheet else 1
    }
    dec <- if (is.null(input$numfmt) || input$numfmt == "auto") NULL else input$numfmt
    tryCatch(
      fc_read_file(input$file$datapath, input$file$name, sheet, dec),
      error = function(e) validate(need(FALSE, paste("Could not read the file:",
                                                     conditionMessage(e))))
    )
  })

  # A file with a single number is accepted here and explained below
  numeric_columns <- function(df) {
    cols <- fc_numeric_columns(df, min(min_n, 2))
    if (length(cols)) cols else fc_numeric_columns(df, 1)
  }

  output$column_ui <- renderUI({
    df <- raw()
    cols <- numeric_columns(df)
    validate(need(length(cols) > 0, "No numeric column was found in the data."))
    selectInput(ns("column"), "Series (column) to forecast",
                choices = cols, selected = fc_default_column(df, cols))
  })

  reactive({
    df <- raw()
    validate(need(length(numeric_columns(df)) > 0, "No numeric column was found in the data."))
    req(input$column, input$column %in% names(df))
    v <- fc_to_numeric(df[[input$column]])
    cell <- as.character(df[[input$column]])
    remarks <- attr(df, "fc_notes")
    notes <- c(remarks$file)
    warnings <- c(remarks[[input$column]])

    # Name of a period for the messages, e.g. "period 5 (May)"
    text_cols <- names(df)[vapply(df, function(x) !is.numeric(x) && !anyNA(x), logical(1))]
    period_name <- function(i) {
      extra <- if (length(text_cols)) paste0(" (", df[[text_cols[1]]][i], ")") else ""
      paste0("period ", i, extra)
    }

    # Empty cells before the first and after the last number are not periods.
    known <- which(!is.na(v))
    validate(need(length(known) > 0, "The selected column has no numbers."))
    ends <- setdiff(seq_along(v), min(known):max(known))
    if (length(ends)) notes <- c(notes, sprintf(
      "%d row(s) without a number at the beginning or end of the column were left out.", length(ends)))
    gap <- setdiff(min(known):max(known), known)
    if (length(gap)) {
      shown <- gap[seq_len(min(5, length(gap)))]
      what <- ifelse(is.na(cell[shown]), "empty", paste0("\"", cell[shown], "\""))
      where <- paste0(vapply(shown, period_name, ""), ": ", what, collapse = "; ")
      if (length(gap) > 5) where <- paste0(where, "; ...")
      validate(need(gaps == "close", sprintf(
        paste("%d value(s) are missing in the middle of the series (%s).",
              "This method needs a number for every period, because leaving a period out",
              "would shift all later periods. Please complete the data and upload the file again."),
        length(gap), where)))
      warnings <- c(warnings, sprintf(
        paste("%d missing value(s) in the middle of the series were left out (%s).",
              "Later observations moved up, so the period numbers below count only the",
              "available observations."), length(gap), where))
    }
    v <- v[known]
    validate(need(length(v) >= min_n, sprintf(
      "The selected series needs at least %d numeric value(s); it has %d.", min_n, length(v))))

    # Data sorted from the newest to the oldest period give wrong forecasts.
    time_cols <- grep("^(period|month|week|day|year|quarter|time|date|t|tarih|ay|hafta|y\u0131l|d\u00f6nem)$",
                      names(df), ignore.case = TRUE, value = TRUE)
    for (nm in time_cols) {
      x <- df[[nm]]
      if (!is.numeric(x)) x <- suppressWarnings(as.numeric(as.Date(as.character(x), format = "%Y-%m-%d")))
      if (length(x) > 2 && !anyNA(x) && all(diff(x) <= 0) && any(diff(x) < 0)) {
        warnings <- c(warnings, sprintf(
          "Column \"%s\" is decreasing. The data must start with the oldest period; please check the order of the rows.", nm))
      }
    }
    list(values = v, name = input$column, dropped = length(gap), notes = notes, warnings = warnings)
  })
}

# ---- Common inputs ------------------------------------------------------------

fc_criterion_ui <- function(ns) {
  radioButtons(ns("crit"), "Best value minimizes",
               choices = c("MAD", "MSE", "MAPE"), selected = "MAD", inline = TRUE)
}

fc_common_ui <- function(ns, horizon_default = 1, horizon_label = "Number of future periods to forecast") {
  tagList(
    numericInput(ns("h"), horizon_label, value = horizon_default, min = 1, step = 1),
    numericInput(ns("from"), "Measure errors from period", value = 1, min = 1, step = 1),
    helpText("Periods before this one are not used in MAD, MSE and MAPE.",
             "Use it to compare methods over the same periods."),
    numericInput(ns("ts_limit"), "Tracking signal limits (\u00b1 MADs)", value = 4, min = 0.5, step = 0.5)
  )
}

# Safe reading of an integer input with a default value and lower bound.
fc_int <- function(x, default, lower = 1) {
  if (is.null(x) || length(x) == 0 || is.na(x)) return(default)
  max(lower, as.integer(round(x)))
}

# A whole number that the user must enter; clear message otherwise.
fc_whole <- function(x, label, lower = 1, upper = Inf) {
  ok <- !is.null(x) && length(x) == 1 && is.numeric(x) && is.finite(x) && x == round(x) && x >= lower && x <= upper
  validate(need(ok, if (is.finite(upper)) sprintf("%s must be a whole number from %d to %d.", label, lower, upper)
                    else sprintf("%s must be a whole number, at least %d.", label, lower)))
  as.integer(x)
}

# Number of future periods (empty = default).
fc_horizon <- function(x, default) {
  if (is.null(x) || length(x) == 0 || is.na(x)) return(as.integer(default))
  fc_whole(x, "The number of future periods", 1, 120)
}

# First period used in the error measures; must lie inside the series.
fc_from <- function(x, n) {
  from <- fc_int(x, 1)
  validate(need(from <= n, sprintf("'Measure errors from period' must be at most %d.", n)))
  from
}

# ---- Autocorrelation ----------------------------------------------------------

# Autocorrelation coefficients r_1, ..., r_max_lag (slide 76):
#   r_k = sum_{t=k+1..n} (D_t - Dbar)(D_{t-k} - Dbar) / sum_t (D_t - Dbar)^2
fc_acf <- function(D, max_lag) {
  as.numeric(stats::acf(D, lag.max = max_lag, plot = FALSE)$acf)[-1]
}

# Season length suggestion: the lag k >= 2 with the largest autocorrelation.
# First differences are used because a trend makes all short lags look large.
fc_suggest_season_length <- function(D) {
  max_lag <- floor(length(D) / 2)
  if (max_lag < 2) stop("The series is too short to suggest a season length.")
  U <- diff(D)
  if (stats::var(U) < 1e-12) stop("A season length cannot be suggested because the changes in the series are constant.")
  r <- fc_acf(U, min(max_lag, length(U) - 1))
  candidates <- 2:length(r)
  N <- candidates[which.max(r[candidates])]
  list(N = N, acf = r, clear = r[N] > 2 / sqrt(length(U)))
}

# Text and plot for the suggested season length (shared by the seasonal modules).
fc_season_search <- function(suggestion) {
  N <- suggestion$N
  r <- suggestion$acf
  list(
    note = sprintf("Suggested season length N = %d: the first differences have their largest autocorrelation at lag %d (r = %.3f).", N, N, r[N]),
    warning = if (!suggestion$clear) "The autocorrelation at the suggested lag is small, so there may be no clear season. Please check N yourself.",
    search = list(
      title = "Autocorrelation function (used to suggest N)",
      caption = "Autocorrelation r_k of the first differences D(t) - D(t-1). Differencing removes the trend. The orange lag (largest r_k for k of 2 or more) is used as N.",
      plot = function() fc_bars(r, seq_along(r), xlab = "Lag k", ylab = "Autocorrelation r_k",
                                main = sprintf("Suggested season length N = %d", N),
                                col = ifelse(seq_along(r) == N, "#D95F02", "#9DB4CF")),
      table = NULL
    )
  )
}

# ---- Error measures -------------------------------------------------------------

# MAD, MSE and MAPE of one-step-ahead forecasts F for the series D,
# using the periods t >= from that have a forecast.
fc_errors <- function(D, F, from = 1) {
  idx <- which(!is.na(F) & !is.na(D) & seq_along(D) >= from)
  if (length(idx) == 0) {
    return(list(MAD = NA_real_, MSE = NA_real_, MAPE = NA_real_,
                n = 0L, first = NA_integer_, last = NA_integer_, zeros = 0L))
  }
  e <- F[idx] - D[idx]
  nz <- D[idx] != 0
  list(
    MAD  = mean(abs(e)),
    MSE  = mean(e^2),
    MAPE = if (any(nz)) mean(abs(e[nz] / D[idx][nz])) * 100 else NA_real_,
    n = length(idx), first = min(idx), last = max(idx), zeros = sum(!nz)
  )
}

fc_error_table <- function(err) {
  periods <- if (err$n > 0) sprintf("%d to %d (n = %d)", err$first, err$last, err$n) else "none"
  data.frame(
    Measure = c("MAD", "MSE", "MAPE (%)"),
    Value = c(err$MAD, err$MSE, err$MAPE),
    "Periods evaluated" = rep(periods, 3),
    check.names = FALSE
  )
}

# Tracking signal (slides 73-75): running sum of forecast errors / MAD.
# On these slides a positive signal means demand > forecast, so the running sum
# uses D - F (the opposite sign of e = F - D).
fc_tracking <- function(D, F, from = 1) {
  idx <- which(!is.na(F) & !is.na(D) & seq_along(D) >= from)
  rsfe <- cumsum(D[idx] - F[idx])
  mad <- cumsum(abs(D[idx] - F[idx])) / seq_along(idx)
  data.frame(Period = idx, RSFE = rsfe, MAD = mad,
             signal = ifelse(mad < 1e-9, 0, rsfe / mad))
}

# ---- Least squares trend line (slides 51-52, Nahmias Appendix 2-B) -------------
# Fits D_t = a + b t on t = 1..k. "a" is the level at time 0, "b" is the slope.
fc_regression <- function(D, k = length(D)) {
  k <- min(max(2, k), length(D))
  t <- seq_len(k)
  y <- D[t]
  Sxy <- k * sum(t * y) - (k * (k + 1) / 2) * sum(y)
  Sxx <- k^2 * (k + 1) * (2 * k + 1) / 6 - (k * (k + 1) / 2)^2
  b <- Sxy / Sxx
  a <- mean(y) - b * (k + 1) / 2
  list(a = a, b = b, k = k)
}

# Initial values S0 and G0 from a regression on the first k periods
# (empty k = first half of the data).
fc_initial_regression <- function(D, k_input) {
  n <- length(D)
  validate(need(n >= 2, "Regression needs at least 2 observations. Please enter the initial values manually."))
  k <- if (is.null(k_input) || is.na(k_input)) max(2, floor(n / 2)) else
    fc_whole(k_input, "The number of regression periods k", 2, n)
  fc_regression(D, k)
}

# ---- Formatting ---------------------------------------------------------------

fc_fmt <- function(x, digits = 2) {
  ifelse(is.na(x), "-", formatC(x, format = "f", digits = digits, big.mark = ","))
}

# Trend line as text, e.g. "16.91 + 0.69 t"
fc_line_text <- function(line, digits = 2) {
  sprintf("%s %s %s t", fc_fmt(line$a, digits), if (line$b < 0) "-" else "+", fc_fmt(abs(line$b), digits))
}

# Decimals for the tables: more for series with small values.
fc_digits <- function(D) {
  size <- max(abs(D), na.rm = TRUE)
  if (size < 1) 4 else if (size < 10) 3 else 2
}

# ---- Plots ----------------------------------------------------------------------

fc_col <- c(dark = "#3B3B3B", blue = "#2C7BB6", orange = "#D95F02",
            green = "#1B9E77", purple = "#7570B3", light = "#9DB4CF", grid = "#E5E5E5")

fc_axis_labels <- function(at) trimws(format(at, big.mark = ",", scientific = FALSE, digits = 10))

# Legend above the plot, so that it never covers the data; two rows if it is long.
fc_legend_rows <- function(legend) {
  if (is.null(legend)) 0 else if (sum(nchar(legend$legend) + 6) > 95) 2 else 1
}

fc_legend <- function(legend) {
  if (is.null(legend)) return(invisible())
  usr <- par("usr")
  columns <- ceiling(length(legend$legend) / fc_legend_rows(legend))
  draw <- function(cex, plot) {
    do.call(graphics::legend, c(list(x = mean(usr[1:2]), y = usr[4], xjust = 0.5, yjust = 0, ncol = columns,
                                     bty = "n", xpd = NA, cex = cex, seg.len = 1.6, plot = plot), legend))
  }
  wide <- draw(1, FALSE)$rect$w / ((usr[2] - usr[1]) * 1.03)
  draw(min(1, 1 / wide), TRUE)
}

# Empty plot with grid, axes, titles and legend. Whole-number ticks on the x axis.
fc_canvas <- function(xlim, y, xlab, ylab, main, legend = NULL, x_axis = TRUE) {
  y <- y[is.finite(y)]
  ylim <- range(y)
  pad <- diff(ylim) * 0.05
  if (pad < 1e-9) pad <- max(abs(ylim[1]) * 0.05, 0.5)
  ylim <- ylim + c(-pad, pad)
  at_y <- pretty(ylim, n = 6)
  at_y <- at_y[at_y >= ylim[1] & at_y <= ylim[2]]
  labels <- fc_axis_labels(at_y)
  left <- max(4.2, max(nchar(labels)) * 0.62 + 2.4)
  rows <- fc_legend_rows(legend)
  par(mar = c(4.2, left, 2.6 + 1.6 * rows, 1.2))
  plot.new()
  plot.window(xlim, ylim)
  at_x <- unique(round(pretty(xlim, n = 10)))
  at_x <- at_x[at_x >= xlim[1] & at_x <= xlim[2]]
  abline(h = at_y, v = if (x_axis) at_x, col = fc_col[["grid"]])
  if (x_axis) axis(1, at_x, fc_axis_labels(at_x), col = "grey60")
  axis(2, at_y, labels, las = 1, col = "grey60")
  title(main = main, line = 1 + 1.6 * rows)
  title(xlab = xlab, line = 2.5)
  title(ylab = ylab, line = left - 1.2)
  fc_legend(legend)
}

# Bar chart with the same look. names: labels under the bars.
fc_bars <- function(values, names, main, xlab, ylab, col = "#9DB4CF", hline = NULL,
                    legend = NULL, digits = NULL, zero = TRUE) {
  M <- as.matrix(values)
  if (ncol(M) > 1) M <- t(M)
  ylim <- range(c(if (zero) 0, M, hline), na.rm = TRUE)
  if (!zero) ylim[1] <- ylim[1] - diff(ylim) * 0.15
  if (diff(ylim) < 1e-9) ylim <- ylim + c(0, 1)
  room <- if (is.null(digits)) 0.04 else 0.1
  if (ylim[2] > 0) ylim[2] <- ylim[2] + diff(ylim) * room
  if (ylim[1] < 0) ylim[1] <- ylim[1] - diff(ylim) * room
  at_y <- pretty(ylim, n = 6)
  at_y <- at_y[at_y >= ylim[1] & at_y <= ylim[2]]
  labels <- fc_axis_labels(at_y)
  left <- max(4.2, max(nchar(labels)) * 0.62 + 2.4)
  rows <- fc_legend_rows(legend)
  par(mar = c(4.2, left, 2.6 + 1.6 * rows, 1.2))
  grouped <- nrow(M) > 1
  shape <- if (grouped) M else as.vector(M)
  gap <- if (grouped) c(0.05, 0.8) else 0.35
  barplot(shape, beside = grouped, space = gap, ylim = ylim, axes = FALSE, col = NA, border = NA, xpd = FALSE)
  abline(h = at_y, col = fc_col[["grid"]])
  x <- barplot(shape, beside = grouped, space = gap, ylim = ylim, axes = FALSE, col = col, border = NA,
               names.arg = names, add = TRUE, xpd = FALSE)
  axis(2, at_y, labels, las = 1, col = "grey60")
  if (zero) abline(h = 0, col = "grey50")
  if (!is.null(hline)) abline(h = hline, lty = 2, lwd = 2, col = fc_col[["dark"]])
  if (!is.null(digits)) {
    # White box behind the number, so that the dashed line does not cross it
    label <- fc_fmt(as.vector(M), digits)
    w <- strwidth(label, cex = 0.85) * 0.55
    half <- strheight("0", cex = 0.85) * 0.75
    y <- as.vector(M) + ifelse(as.vector(M) >= 0, 1, -1) * half * 1.4
    if (!is.null(hline)) rect(as.vector(x) - w, y - half, as.vector(x) + w, y + half, col = "white", border = NA)
    text(as.vector(x), y, label, cex = 0.85, xpd = NA)
  }
  title(main = main, line = 1 + 1.6 * rows)
  title(xlab = xlab, line = 2.5)
  title(ylab = ylab, line = left - 1.2)
  fc_legend(legend)
  invisible(x)
}

# Actual series, one-step-ahead forecasts and future forecasts.
fc_plot <- function(D, F, future = NULL, main = "", ylab = "Value",
                    fitted_label = "Forecast") {
  n <- length(D)
  h <- length(future)
  fc_canvas(c(1, max(n + h, 2)), c(D, F, future), "Period", ylab, main,
            legend = list(legend = c("Actual", fitted_label, "Future forecast"),
                          col = fc_col[c("dark", "blue", "orange")],
                          pch = c(19, 17, 17), lty = c(1, 2, 2), lwd = 2))
  cex <- if (n + h > 60) 0.7 else 1
  lines(seq_len(n), D, type = "o", pch = 19, cex = cex, lwd = 1.5, col = fc_col[["dark"]])
  lines(seq_len(n), F, type = "o", pch = 17, cex = cex, lty = 2, lwd = 1.5, col = fc_col[["blue"]])
  if (h > 0) {
    abline(v = n + 0.5, lty = 3, col = "grey50")
    if (!is.na(F[n])) segments(n, F[n], n + 1, future[1], lty = 2, lwd = 1.5, col = fc_col[["orange"]])
    lines(n + seq_len(h), future, type = "o", pch = 17, cex = 1.3 * cex,
          lty = 2, lwd = 1.5, col = fc_col[["orange"]])
  }
}

# Actual series with several forecast lines (F_list: named list of vectors).
fc_plot_lines <- function(D, F_list, main, ylab, cols = unname(fc_col[c("blue", "orange", "green", "purple")])) {
  n <- length(D)
  cols <- rep_len(cols, length(F_list))
  fc_canvas(c(1, max(n, 2)), c(D, unlist(F_list)), "Period", ylab, main,
            legend = list(legend = c("Actual", names(F_list)), col = c(fc_col[["dark"]], cols), lwd = 2, lty = 1))
  lines(seq_len(n), D, type = "o", pch = 19, cex = 0.8, lwd = 1.5, col = fc_col[["dark"]])
  for (i in seq_along(F_list)) lines(seq_along(F_list[[i]]), F_list[[i]], lwd = 2.2, col = cols[i])
}

# Forecast error in every period: shows bias (slides 25-26).
fc_plot_errors <- function(D, F, from = 1) {
  idx <- which(!is.na(F) & seq_along(D) >= from)
  e <- F[idx] - D[idx]
  fc_canvas(range(idx) + c(-0.5, 0.5), c(e, 0), "Period", "Error e = F - D",
            sprintf("Forecast error by period (average error = %s)", fc_fmt(mean(e), fc_digits(D))),
            legend = list(legend = c("Forecast too high", "Forecast too low", "Average error"),
                          col = fc_col[c("orange", "blue", "dark")],
                          pch = c(15, 15, NA), pt.cex = 1.6, lty = c(NA, NA, 2), lwd = 2))
  rect(idx - 0.3, pmin(0, e), idx + 0.3, pmax(0, e), border = NA,
       col = ifelse(e > 0, fc_col[["orange"]], fc_col[["blue"]]))
  abline(h = 0, col = "grey50")
  abline(h = mean(e), lty = 2, lwd = 2, col = fc_col[["dark"]])
}

# Actual against forecast: points on the line are perfect forecasts.
fc_plot_scatter <- function(D, F, from = 1, name = "Actual") {
  idx <- which(!is.na(F) & seq_along(D) >= from)
  both <- c(D[idx], F[idx])
  fc_canvas(range(both) + c(-1, 1) * max(diff(range(both)) * 0.03, 1e-6), both, "Forecast F", "Actual D",
            "Actual against forecast",
            legend = list(legend = c("Period", "Perfect forecast (D = F)"), col = fc_col[c("blue", "dark")],
                          pch = c(19, NA), lty = c(NA, 2), lwd = 2))
  abline(0, 1, lty = 2, lwd = 2, col = fc_col[["dark"]])
  points(F[idx], D[idx], pch = 19, cex = 1.2, col = fc_col[["blue"]])
}

fc_plot_tracking <- function(track, limit) {
  out <- abs(track$signal) > limit
  fc_canvas(range(track$Period) + c(-0.5, 0.5), c(track$signal, -limit, limit), "Period",
            "Tracking signal (MADs)", "Tracking signal = running sum of (D - F) / MAD",
            legend = list(legend = c("Tracking signal", "Outside the limits", "Control limits"),
                          col = fc_col[c("blue", "orange", "dark")], pch = c(19, 19, NA),
                          lty = c(1, NA, 2), lwd = 2))
  abline(h = 0, col = "grey50")
  abline(h = c(-limit, limit), lty = 2, lwd = 2, col = fc_col[["dark"]])
  lines(track$Period, track$signal, lwd = 2, col = fc_col[["blue"]])
  points(track$Period, track$signal, pch = 19, col = ifelse(out, fc_col[["orange"]], fc_col[["blue"]]))
}

# Regression line used for the initial values: S0 is its value at time 0.
fc_plot_initial <- function(D, reg, ylab) {
  n <- length(D)
  fc_canvas(c(0, n), c(D, reg$a, reg$a + reg$b * reg$k), "Period", ylab,
            sprintf("Initial values: D = %s, fitted to periods 1 to %d", fc_line_text(reg), reg$k),
            legend = list(legend = c("Used in the regression", "Not used", "Regression line", "S0 (t = 0)"),
                          col = fc_col[c("dark", "light", "orange", "orange")],
                          pch = c(19, 19, NA, 18), lty = c(NA, NA, 1, NA), lwd = 2, pt.cex = c(1, 1, 1, 1.8)))
  segments(0, reg$a, reg$k, reg$a + reg$b * reg$k, lwd = 2.5, col = fc_col[["orange"]])
  points(seq_len(n), D, pch = 19, cex = 1.2, col = ifelse(seq_len(n) <= reg$k, fc_col[["dark"]], fc_col[["light"]]))
  points(0, reg$a, pch = 18, cex = 2.2, col = fc_col[["orange"]])
}

# Bar chart for a one-parameter search (e.g. N in moving averages).
fc_plot_search_bar <- function(x, y, best, xlab, ylab) {
  fc_bars(y, x, xlab = xlab, ylab = ylab, col = ifelse(x == best, "#D95F02", "#9DB4CF"), digits = 2,
          main = paste0("Best ", xlab, " = ", best, " (", ylab, " = ",
                        fc_fmt(min(y, na.rm = TRUE)), ")"))
}

# Line chart for a continuous one-parameter search (e.g. alpha).
fc_plot_search_line <- function(x, y, best, xlab, ylab) {
  fc_canvas(range(x), y, "", ylab,
            paste0("Best ", xlab, " = ", best, " (", ylab, " = ",
                   fc_fmt(min(y, na.rm = TRUE)), ")"), x_axis = FALSE)
  at <- seq(0, 1, by = 0.1)
  abline(v = at, col = fc_col[["grid"]])
  axis(1, at, col = "grey60")
  title(xlab = xlab, line = 2.5)
  lines(x, y, lwd = 2.5, col = fc_col[["blue"]])
  points(best, min(y, na.rm = TRUE), pch = 19, cex = 1.6, col = fc_col[["orange"]])
}

# Heat map for a two-parameter search (Z: rows alpha, columns beta).
fc_plot_search_map <- function(values, Z, alpha, beta, main) {
  par(mar = c(4.2, 4.2, 2.6, 1.2))
  image(values, values, Z, col = grDevices::colorRampPalette(c("#2C7BB6", "#F2F7FB"))(40), xlab = "alpha", ylab = "beta", las = 1, main = main)
  if (diff(range(Z, na.rm = TRUE)) > 1e-9) contour(values, values, Z, add = TRUE, col = "grey30", labcex = 0.8)
  points(alpha, beta, pch = 19, cex = 2, col = fc_col[["orange"]])
}

# ---- Shared results area (main panel) --------------------------------------------

# Period-by-period table. r is the result list returned by a module:
#   D, F (length n), future (length h), from, extra (optional data frame, n + h rows)
fc_period_table <- function(r) {
  n <- length(r$D)
  h <- length(r$future)
  tab <- data.frame(Period = seq_len(n + h))
  tab[["Actual (D)"]] <- c(r$D, rep(NA, h))
  if (!is.null(r$extra)) for (nm in names(r$extra)) tab[[nm]] <- r$extra[[nm]]
  tab[["Forecast (F)"]] <- c(r$F, r$future)
  e <- c(r$F - r$D, rep(NA, h))
  tab[["Error (e = F - D)"]] <- e
  tab[["|e|"]] <- abs(e)
  tab[["|e / D| (%)"]] <- ifelse(c(r$D, rep(NA, h)) == 0, NA, abs(e / c(r$D, rep(NA, h))) * 100)
  used <- c(!is.na(r$F) & seq_len(n) >= r$from, rep(FALSE, h))
  tab[["In error measures"]] <- ifelse(used, "yes", "")
  tab$Period <- as.integer(tab$Period)
  tab
}

fc_results_ui <- function(ns, method = NULL, extra = NULL) {
  tagList(
    h3(textOutput(ns("headline"))),
    uiOutput(ns("notes")),
    plotOutput(ns("plot"), height = "380px"),
    h4("Error measures"),
    tableOutput(ns("errors")),
    uiOutput(ns("search_ui")),
    extra,
    h4("Forecast errors"),
    plotOutput(ns("error_plot"), height = "320px"),
    plotOutput(ns("tracking_plot"), height = "320px"),
    uiOutput(ns("tracking_text")),
    plotOutput(ns("scatter_plot"), height = "360px"),
    h4("Forecasts by period"),
    div(style = "overflow-x: auto;", tableOutput(ns("table"))),
    downloadButton(ns("download"), "Download table (CSV)"),
    br(), br(),
    if (!is.null(method)) wellPanel(h4("Method"), withMathJax(method))
  )
}

# res() must return a list with:
#   label, series_name, D, F, future, from, extra (or NULL),
#   notes and warnings (character, optional), ts_limit (optional),
#   search (NULL or list(title, caption, plot, table))
fc_results_server <- function(output, session, res, prefix) {
  ns <- session$ns
  # Periods with a forecast are needed for the error plots.
  measured <- function(r) {
    validate(need(fc_errors(r$D, r$F, r$from)$n > 0, "There is no period in which the forecast error can be measured."))
  }

  output$headline <- renderText({
    r <- res()
    sprintf("%s \u2014 forecast for period %d: %s",
            r$label, length(r$D) + 1, fc_fmt(r$future[1], fc_digits(r$D)))
  })

  output$notes <- renderUI({
    r <- res()
    err <- fc_errors(r$D, r$F, r$from)
    warnings <- c(r$warnings,
                  if (err$n == 0) "There is no period in which the forecast error can be measured.",
                  if (err$zeros > 0) sprintf("Demand is 0 in %d period(s). These periods are not used in the MAPE, because e / D is not defined.", err$zeros))
    if (length(r$notes) + length(warnings) == 0) return(NULL)
    tagList(
      if (length(warnings)) div(class = "alert alert-warning", lapply(warnings, p)),
      if (length(r$notes)) div(class = "text-muted", lapply(r$notes, p))
    )
  })

  output$plot <- renderPlot(execOnResize = TRUE, {
    r <- res()
    fc_plot(r$D, r$F, r$future,
            main = paste("Actual series and", r$label, "forecasts"),
            ylab = r$series_name)
  })

  output$errors <- renderTable({
    r <- res()
    fc_error_table(fc_errors(r$D, r$F, r$from))
  }, digits = function() fc_digits(res()$D))

  output$error_plot <- renderPlot(execOnResize = TRUE, {
    r <- res()
    measured(r)
    fc_plot_errors(r$D, r$F, r$from)
  })

  output$scatter_plot <- renderPlot(execOnResize = TRUE, {
    r <- res()
    measured(r)
    fc_plot_scatter(r$D, r$F, r$from)
  })

  limit <- function(r) {
    ok <- !is.null(r$ts_limit) && !is.na(r$ts_limit) && r$ts_limit > 0
    if (ok) r$ts_limit else 4
  }

  output$tracking_plot <- renderPlot(execOnResize = TRUE, {
    r <- res()
    measured(r)
    fc_plot_tracking(fc_tracking(r$D, r$F, r$from), limit(r))
  })

  output$tracking_text <- renderUI({
    r <- res()
    req(fc_errors(r$D, r$F, r$from)$n > 0)
    last <- utils::tail(fc_tracking(r$D, r$F, r$from), 1)
    p(class = "text-muted", sprintf(
      "Last tracking signal = %s / %s = %s. It is %s the limits of \u00b1%s MADs. A positive signal means that demand is greater than the forecast, a negative signal that demand is less than the forecast.",
      fc_fmt(last$RSFE), fc_fmt(last$MAD), fc_fmt(last$signal),
      if (abs(last$signal) > limit(r)) "outside" else "inside", format(limit(r))))
  })

  output$table <- renderTable(fc_period_table(res()), digits = function() fc_digits(res()$D), na = "")

  output$search_ui <- renderUI({
    s <- res()$search
    if (is.null(s)) return(NULL)
    tagList(
      h4(s$title),
      plotOutput(ns("search_plot"), height = "320px"),
      if (!is.null(s$caption)) p(class = "text-muted", s$caption),
      if (!is.null(s$table)) tableOutput(ns("search_table"))
    )
  })

  output$search_plot <- renderPlot(execOnResize = TRUE, {
    s <- res()$search
    req(s)
    s$plot()
  })

  output$search_table <- renderTable({
    s <- res()$search
    req(s, s$table)
    s$table
  }, digits = 3)

  output$download <- downloadHandler(
    filename = function() paste0(prefix, "_results.csv"),
    content = function(file) utils::write.csv(fc_period_table(res()), file, row.names = FALSE, na = "")
  )
}
