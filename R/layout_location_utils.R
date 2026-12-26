# =============================================================================
# layout_location_utils.R
# Shared helpers for the Facility Layout and Facility Location modules:
# reading files and typed tables, number formats, tables and plots.
# All functions start with "fl_" so they do not clash with other modules.
# =============================================================================

fl_col <- c(dark = "#3B3B3B", blue = "#2C7BB6", orange = "#D95F02", green = "#1B9E77",
            purple = "#7570B3", light = "#9DB4CF", grid = "#E5E5E5")

# n different colours: the four main colours first, then lighter and darker versions.
fl_colours <- function(n) {
  base <- c("#2C7BB6", "#D95F02", "#1B9E77", "#7570B3", "#9DB4CF", "#3B3B3B",
            "#F4B183", "#8FD0BC", "#BDBADB", "#8C8C8C")
  rep(base, length.out = n)
}

# ---- Messages ---------------------------------------------------------------

# Stop with a message that is meant for the user.
fl_stop <- function(...) {
  stop(structure(class = c("fl_error", "error", "condition"),
                 list(message = paste0(...), call = NULL)))
}

# Run a calculation and show problems as a normal message, not as a red R error.
fl_guard <- function(expr) {
  problem <- NULL
  value <- tryCatch(expr, error = function(e) { problem <<- e; NULL })
  if (is.null(problem)) return(value)
  if (inherits(problem, "shiny.silent.error")) stop(problem)
  shiny::validate(shiny::need(FALSE, if (inherits(problem, "fl_error")) conditionMessage(problem) else
    "The data could not be read. Please compare your table with the example file."))
}

fl_list <- function(x, max = 6L) {
  if (length(x) > max) x <- c(x[seq_len(max)], "...")
  paste(x, collapse = ", ")
}

# ---- Text and numbers -------------------------------------------------------

fl_clean <- function(x) {
  x[is.na(x)] <- ""
  x <- gsub("[\u00a0\u202f\u2007]", " ", x)
  x <- gsub("[\u200b\ufeff\r]", "", x)
  trimws(gsub("[\n\t ]+", " ", x))
}

# Empty cells and dashes ("-", "--", long dash) mean "no value".
fl_blank <- function(x) x == "" | grepl("^[-\u2013\u2014\u2212]+$", x) | x %in% c("NA", "N/A")

# Simple key for comparing names: lower case, no Turkish letters, no signs.
# chartr is used because tolower("I") is not "i" on a Turkish computer.
fl_key <- function(x) {
  x <- chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", x)
  x <- chartr("\u0130\u0131\u015e\u015f\u011e\u011f\u00dc\u00fc\u00d6\u00f6\u00c7\u00e7",
              "iissgguuoocc", x)
  gsub("[^a-z0-9]", "", x)
}

fl_is_total <- function(x) {
  fl_key(x) %in% c("total", "totals", "sum", "toplam", "geneltoplam", "grandtotal",
                   "rowtotal", "columntotal", "rowtotals", "columntotals")
}

fl_number_text <- function(x) {
  x <- gsub("\u2212", "-", x)
  x <- gsub("[$%\u20ac\u20ba\u00a3]|\\b(TL|USD|EUR)\\b", "", x)
  x <- trimws(x)
  # "1 250 000" -> "1250000"
  g <- grepl("^[-+]?[0-9]{1,3}( [0-9]{3})+([.,][0-9]+)?$", x)
  x[g] <- gsub(" ", "", x[g])
  x
}

fl_number_pattern <- paste0(
  "^[-+]?([0-9]+[.,]?[0-9]*|[.,][0-9]+|[0-9]{1,3}(,[0-9]{3})+(\\.[0-9]+)?|",
  "[0-9]{1,3}(\\.[0-9]{3})+(,[0-9]+)?)([eE][-+]?[0-9]+)?$")

fl_is_number <- function(x) grepl(fl_number_pattern, fl_number_text(x))

# Text to numbers. Accepts 0.5 and 0,5, 1,250.5 and 1.250,5. A value like "30.000"
# can be 30 or 30000: the other numbers of the table decide, otherwise we ask the user.
# dec is the usual decimal sign of the file (if known).
fl_numbers <- function(x, dec = NULL) {
  out <- rep(NA_real_, length(x))
  y <- fl_number_text(as.character(x))
  ok <- grepl(fl_number_pattern, y)
  if (!any(ok)) return(out)
  n_dot <- nchar(gsub("[^.]", "", y))
  n_com <- nchar(gsub("[^,]", "", y))
  both <- ok & n_dot > 0 & n_com > 0
  many <- ok & !both & (n_dot > 1 | n_com > 1)
  one <- ok & !both & !many & (n_dot + n_com == 1)
  unclear <- one & grepl("^[-+]?[1-9][0-9]{0,2}[.,][0-9]{3}$", y)
  native <- grepl("e0$", y)                        # real numbers of an Excel sheet
  sign_of <- ifelse(n_dot > 0, ".", ",")
  last <- ifelse(regexpr("\\.[^.]*$", y) > regexpr(",[^,]*$", y), ".", ",")
  other <- function(s) ifelse(s == ".", ",", ".")
  d <- rep(".", length(y))
  d[both] <- last[both]
  d[many] <- other(sign_of[many])
  d[one] <- sign_of[one]
  if (any(unclear)) {
    known <- unique(d[(both | many | (one & !unclear)) & !native])
    if (length(known) == 1L) {
      d[unclear] <- known
    } else {
      sure <- if (is.null(dec)) rep(FALSE, length(y)) else sign_of == dec
      if (any(unclear & !sure)) {
        fl_stop("The number \"", y[unclear & !sure][1L], "\" is not clear: it can be a decimal number or a ",
                "thousands separator. Please write it without a thousands separator (for example 30000).")
      }
    }
  }
  thousands <- other(d)
  y <- ifelse(thousands == ",", gsub(",", "", y, fixed = TRUE), gsub(".", "", y, fixed = TRUE))
  y <- sub(",", ".", y, fixed = TRUE)
  out[ok] <- suppressWarnings(as.numeric(y[ok]))
  out
}

# Numbers for tables and texts: 1,234.5 (no needless zeros).
fl_fmt <- function(x, digits = 2) {
  out <- formatC(round(x, digits), format = "f", digits = digits, big.mark = ",")
  if (digits > 0) out <- sub("\\.?0+$", "", out)
  out[out == "-0"] <- "0"
  out[is.na(x)] <- ""
  trimws(out)
}

# ---- Reading tables ---------------------------------------------------------
# A "raw" table is a character matrix; attribute "dec" keeps the usual decimal sign.

fl_trim_raw <- function(m, dec = attr(m, "dec")) {
  m[] <- fl_clean(m)
  m <- m[rowSums(m != "") > 0, , drop = FALSE]
  while (ncol(m) > 0 && all(m[, ncol(m)] == "")) m <- m[, -ncol(m), drop = FALSE]
  while (ncol(m) > 0 && all(m[, 1L] == "")) m <- m[, -1L, drop = FALSE]
  dimnames(m) <- NULL
  attr(m, "dec") <- dec
  m
}

# Split CSV or typed text into cells. Separators: tab, semicolon, comma or (numbers only) spaces.
fl_split_text <- function(text) {
  lines <- unlist(strsplit(paste(text, collapse = "\n"), "\r\n|\n|\r"))
  lines <- sub("^\ufeff", "", lines)
  sep <- NULL
  if (length(lines) && grepl("^\"?sep=.\"?$", lines[1L])) {
    sep <- sub("^\"?sep=(.)\"?$", "\\1", lines[1L])
    lines <- lines[-1L]
  }
  lines <- lines[grepl("[^[:space:]]", lines)]
  if (!length(lines)) fl_stop("The table is empty.")
  plain <- gsub("\"[^\"]*\"", "", lines)
  often <- function(s) mean(grepl(s, plain, fixed = TRUE)) >= 0.5
  if (is.null(sep)) sep <- if (often("\t")) "\t" else if (often(";")) ";" else ","
  if (sep == "," && !any(grepl("[,;\t]", plain))) {
    cells <- unlist(strsplit(trimws(lines), "[[:space:]]+"))
    if (all(fl_is_number(cells) | fl_blank(cells) | toupper(cells) == "M")) sep <- ""
  }
  con <- textConnection(lines, encoding = "UTF-8")
  on.exit(close(con))
  n <- max(utils::count.fields(con, sep = sep, quote = "\"", comment.char = ""), 1L, na.rm = TRUE)
  m <- as.matrix(utils::read.table(text = lines, sep = sep, quote = "\"", header = FALSE,
    colClasses = "character", fill = TRUE, comment.char = "", na.strings = character(0),
    col.names = paste0("V", seq_len(n)), encoding = "UTF-8"))
  fl_trim_raw(m, dec = if (sep == ";") "," else if (sep %in% c(",", "")) "." else NULL)
}

# One Excel sheet as text cells. Every cell keeps its own type while reading.
fl_read_sheet <- function(path, sheet) {
  df <- suppressMessages(readxl::read_excel(path, sheet = sheet, col_names = FALSE,
                                            col_types = "list", .name_repair = "minimal"))
  if (!nrow(df) || !ncol(df)) return(matrix("", 0L, 0L))
  cell <- function(v) {
    if (is.null(v) || length(v) == 0L || is.na(v[1L])) return("")
    if (inherits(v, c("POSIXct", "Date"))) return(paste(format(v[1L], "%Y-%m-%d"), "(date)"))
    if (is.numeric(v)) {
      s <- sprintf("%.15g", v[1L])
      # "e0" marks a real Excel number, so 12.375 is never read as 12375
      return(if (grepl(".", s, fixed = TRUE) && !grepl("e", s)) paste0(s, "e0") else s)
    }
    as.character(v[1L])
  }
  m <- matrix(unlist(lapply(df, function(column) vapply(column, cell, character(1))), use.names = FALSE),
              nrow = nrow(df))
  fl_trim_raw(m, dec = NULL)
}

# Read a whole file: a named list with one raw table per non-empty sheet.
fl_read_file <- function(path, name) {
  ext <- sub(".*\\.", "", chartr("CELSTVX", "celstvx", name))
  if (ext %in% c("xlsx", "xls")) {
    sheets <- tryCatch(readxl::excel_sheets(path), error = function(e)
      fl_stop("The file \"", name, "\" could not be opened as an Excel file. Save it again as .xlsx or .csv."))
    book <- lapply(sheets, function(s) fl_read_sheet(path, s))
    names(book) <- sheets
  } else if (ext %in% c("csv", "txt")) {
    bytes <- readBin(path, "raw", n = file.size(path))
    if (length(bytes) >= 2L && bytes[1L] == 0xff && bytes[2L] == 0xfe) {
      text <- iconv(list(bytes[-(1:2)]), "UTF-16LE", "UTF-8")
    } else {
      text <- rawToChar(bytes[bytes != 0])
      # Turkish Excel saves CSV files in code page 1254.
      if (validUTF8(text)) Encoding(text) <- "UTF-8" else text <- iconv(text, "CP1254", "UTF-8", sub = "?")
    }
    if (is.na(text) || !grepl("[^[:space:]]", text)) fl_stop("The file \"", name, "\" is empty.")
    book <- list(fl_split_text(text))
    names(book) <- name
  } else {
    fl_stop("The file \"", name, "\" is not supported. Please upload .xlsx, .xls or .csv.")
  }
  book <- book[vapply(book, function(m) length(m) > 0L, logical(1))]
  if (!length(book)) fl_stop("The file \"", name, "\" is empty.")
  book
}

# Remove title lines above a table (rows with one filled cell only).
fl_drop_titles <- function(raw) {
  dec <- attr(raw, "dec")
  while (nrow(raw) > 2L && ncol(raw) > 2L && sum(raw[1L, ] != "") <= 1L) {
    raw <- fl_trim_raw(raw[-1L, , drop = FALSE], dec)
  }
  raw
}

# Position of each name of "a" in "b": the same text, or the same key.
fl_match <- function(a, b) {
  k <- match(a, b)
  if (anyNA(k) && !anyDuplicated(fl_key(a)) && !anyDuplicated(fl_key(b)) && all(nzchar(fl_key(c(a, b))))) {
    k <- match(fl_key(a), fl_key(b))
  }
  k
}

fl_check_names <- function(x, what) {
  if (any(!nzchar(x))) fl_stop(what, ": every row needs a name.")
  if (anyDuplicated(x)) fl_stop(what, ": the name \"", x[anyDuplicated(x)], "\" is used more than once.")
  invisible(x)
}

# Read a matrix (trips, distances, flows, costs), with or without row and column names.
# Result: values (NA = empty cell, Inf = M), rows, cols (NULL if the table has no names), notes.
fl_matrix <- function(raw, label, square = TRUE, allow_m = FALSE) {
  notes <- character(0)
  if (is.null(raw) || !length(raw)) fl_stop(label, ": the table is empty.")
  raw <- fl_drop_titles(raw)
  dec <- attr(raw, "dec")
  is_m <- function(x) allow_m & x %in% c("M", "m")
  is_text <- function(x) !fl_blank(x) & !fl_is_number(x) & !is_m(x)
  # Names: most filled cells are text (one wrong cell does not make a row of names)
  is_names <- function(x) any(is_text(x)) && mean(is_text(x[!fl_blank(x)])) > 0.5
  counts <- function(x) length(x) > 0L && identical(x, as.character(seq_along(x)))
  rows <- cols <- NULL
  header <- FALSE
  if (nrow(raw) > 1L && ncol(raw) > 1L) {
    # A first column with row numbers, followed by the names
    if (counts(raw[-1L, 1L]) && !fl_is_number(raw[1L, 1L]) && all(is_text(raw[-1L, 2L])) &&
        any(is_text(raw[1L, -(1:2)]))) raw <- raw[, -1L, drop = FALSE]
    top <- raw[1L, -1L]
    left <- raw[-1L, 1L]
    named <- fl_blank(raw[1L, 1L]) || is_text(raw[1L, 1L])
    by_number <- named && counts(top) && (if (square) identical(top, left) else TRUE)
    header <- (named && is_names(top)) || by_number
    if (by_number) {
      notes <- c(notes, paste0(label, ": the first row (1, 2, 3, ...) was read as names."))
    }
  }
  body <- raw
  corner <- ""
  if (header) {
    cols <- raw[1L, ]
    corner <- cols[1L]
    body <- raw[-1L, , drop = FALSE]
  }
  first <- body[, 1L]
  has_rows <- ncol(body) > 1L && (is_names(first) || (header && !all(fl_blank(first)) && (
    if (square) nrow(body) == ncol(body) - 1L
    else fl_blank(corner) || grepl("machine|makine|from|location|department|job", fl_key(corner)))))
  if (has_rows) {
    rows <- first
    body <- body[, -1L, drop = FALSE]
    if (header) cols <- cols[-1L]
  }
  if (header) {
    empty <- cols == "" & colSums(!fl_blank(body)) == 0
    body <- body[, !empty, drop = FALSE]; cols <- cols[!empty]
    if (any(cols == "")) fl_stop(label, ": a column with values has no name in the first row. ",
                                 "If the numbers have decimal commas, separate the columns with semicolons.")
    if (any(fl_is_total(cols))) {
      notes <- c(notes, paste0(label, ": the total column was not used."))
      body <- body[, !fl_is_total(cols), drop = FALSE]; cols <- cols[!fl_is_total(cols)]
    }
    fl_check_names(cols, paste(label, "(columns)"))
  }
  if (has_rows) {
    if (any(fl_is_total(rows))) {
      notes <- c(notes, paste0(label, ": the total row was not used."))
      body <- body[!fl_is_total(rows), , drop = FALSE]; rows <- rows[!fl_is_total(rows)]
    }
    fl_check_names(rows, paste(label, "(rows)"))
  }
  if (!length(body)) fl_stop(label, ": no numbers were found.")
  if (square) {
    if (nrow(body) != ncol(body)) {
      fl_stop(label, ": the matrix must be square, but it has ", nrow(body), " rows and ", ncol(body),
              " columns. Put the names in the first row and first column and write 0 or - in empty cells.")
    }
    if (is.null(rows)) rows <- cols
    if (is.null(cols)) cols <- rows
    if (!is.null(rows)) {
      k <- fl_match(rows, cols)
      if (anyNA(k)) fl_stop(label, ": the row and column names are not the same (", fl_list(rows[is.na(k)]),
                            " is not in the first row).")
      if (any(k != seq_along(k))) notes <- c(notes, paste0(label, ": the columns were put in the order of the rows."))
      body <- body[, k, drop = FALSE]
      cols <- rows
    }
  }
  where <- function(i) paste0("row ", if (is.null(rows)) i[1L] else paste0("\"", rows[i[1L]], "\""),
                              ", column ", if (is.null(cols)) i[2L] else paste0("\"", cols[i[2L]], "\""))
  bad <- which(matrix(is_text(body), nrow(body)), arr.ind = TRUE)
  if (nrow(bad)) fl_stop(label, ": \"", body[bad[1L, 1L], bad[1L, 2L]], "\" is not a number (", where(bad[1L, ]), ").")
  values <- matrix(fl_numbers(body, dec), nrow(body))
  values[matrix(is_m(body), nrow(body))] <- Inf
  neg <- which(!is.na(values) & values < 0, arr.ind = TRUE)
  if (nrow(neg)) fl_stop(label, ": negative values are not allowed (", where(neg[1L, ]), ").")
  if (square && any(diag(values) != 0, na.rm = TRUE)) {
    i <- which(!is.na(diag(values)) & diag(values) != 0)[1L]
    fl_stop(label, ": the diagonal must be empty, - or 0 (", where(c(i, i)), ").")
  }
  list(values = values, rows = rows, cols = cols, notes = notes)
}

# Cells such as "(11, 6)" are one column in the lecture tables: split them into x and y.
fl_split_pairs <- function(raw) {
  dec <- attr(raw, "dec")
  pair <- function(x) grepl("^[(\\[].*[0-9].*[,;].*[0-9].*[])]$", x)
  for (j in seq_len(ncol(raw))) {
    head_xy <- fl_key(raw[1L, j]) %in% c("xy", "ab", "xiyi", "aibi") ||
      (nrow(raw) > 1L && any(fl_key(raw[seq_len(min(5L, nrow(raw))), j]) %in% c("xy", "ab")))
    p <- pair(raw[, j]) | (head_xy & grepl("^[-0-9.]+[,;] ?[-0-9.]+$", raw[, j]))
    if (!any(p)) next
    a <- b <- rep("", nrow(raw))
    for (i in which(p)) {
      inside <- gsub("[]()\\[]", "", raw[i, j])
      part <- trimws(strsplit(inside, if (grepl(";", inside)) ";" else ",")[[1L]])
      if (length(part) != 2L) fl_stop("The point \"", raw[i, j], "\" is not clear. Write x and y in two columns.")
      a[i] <- part[1L]; b[i] <- part[2L]
    }
    a[!p] <- ifelse(raw[!p, j] == "", "", "x")
    b[!p] <- ifelse(raw[!p, j] == "", "", "y")
    raw <- cbind(raw[, seq_len(j - 1L), drop = FALSE], a, b, raw[, seq_len(ncol(raw)) > j, drop = FALSE])
    dimnames(raw) <- NULL
    attr(raw, "dec") <- dec
    break
  }
  raw
}

# Read a list: one row per point or site, a name and some number columns.
# fields: named list; each one has a pattern for the column name and a title for messages.
# Columns are found by name; if the names are not known, by their order.
fl_records <- function(raw, label, fields, prefix = "P") {
  notes <- character(0)
  if (is.null(raw) || !length(raw)) fl_stop(label, ": the table is empty.")
  raw <- fl_split_pairs(raw)
  dec <- attr(raw, "dec")
  raw <- raw[, colSums(raw != "") > 0, drop = FALSE]
  has_num <- which(rowSums(matrix(fl_is_number(raw), nrow(raw))) > 0)
  if (!length(has_num)) fl_stop(label, ": no numbers were found.")
  start <- has_num[1L]
  head <- if (start > 1L) raw[start - 1L, ] else rep("", ncol(raw))
  body <- raw[start:nrow(raw), , drop = FALSE]
  key <- fl_key(head)
  share <- function(j) {
    x <- body[!fl_blank(body[, j]), j]
    if (length(x)) mean(fl_is_number(x)) else 0
  }
  numeric_col <- vapply(seq_len(ncol(body)), share, numeric(1)) >= 0.5
  is_index <- numeric_col & key %in% c("", "no", "nr", "id", "sno", "sira", "sirano", "number") & start > 1L &
    vapply(seq_len(ncol(body)), function(j) identical(body[, j], as.character(seq_len(nrow(body)))), logical(1))
  if (start > 1L && any(head == "" & numeric_col & !is_index)) {
    fl_stop(label, ": a column with numbers has no name in the first row. ",
            "If the numbers have decimal commas, separate the columns with semicolons.")
  }
  # A list without titles can also start with row numbers
  if (start == 1L && sum(numeric_col) == length(fields) + 1L &&
      identical(body[, which(numeric_col)[1L]], as.character(seq_len(nrow(body))))) {
    is_index[which(numeric_col)[1L]] <- TRUE
  }
  # Name column: a known title first, otherwise the first text column
  known <- grepl(paste0("name|^ad$|^adi$|city|location|customer|department|point|facility|site|area|plant|",
                        "school|supplier|hall|machine|sehir|tesis|bolum"), key)
  text_col <- which(!numeric_col)
  name_col <- if (any(known[text_col])) text_col[known[text_col]][1L] else if (length(text_col)) text_col[1L] else
    if (any(known & numeric_col)) which(known & numeric_col)[1L] else NULL
  # Number columns
  pos <- rep(NA_integer_, length(fields)); names(pos) <- names(fields)
  for (f in names(fields)) {
    hit <- setdiff(which(grepl(fields[[f]]$pattern, key) & !is_index), c(name_col, pos))
    if (any(numeric_col[hit])) hit <- hit[numeric_col[hit]]
    if (length(hit) > 1L) fl_stop(label, ": more than one column can be the ", fields[[f]]$title, " (",
                                  fl_list(head[hit]), "). Keep only one of them.")
    if (length(hit)) pos[f] <- hit
  }
  if (anyNA(pos)) {
    free <- setdiff(which(numeric_col & !is_index), c(pos, name_col))
    need <- names(pos)[is.na(pos)]
    if (length(free) != length(need)) {
      titles <- vapply(fields[need], function(f) f$title, character(1))
      fl_stop(label, ": the column for ", paste(titles, collapse = " and "), " was not found",
              if (start > 1L) paste0(" (columns in the file: ", fl_list(head[head != ""], 10L), ")"), ". ",
              "Please use the column names of the example file.")
    }
    pos[need] <- free
    if (start > 1L) notes <- c(notes, paste0(label, ": column names were matched by order (",
      paste0("\"", head[free], "\" = ", vapply(fields[need], function(f) f$title, character(1)), collapse = ", "), ")."))
  }
  extra <- setdiff(which(numeric_col & !is_index), c(pos, name_col))
  if (length(extra)) notes <- c(notes, paste0(label, ": columns not used: ", fl_list(head[extra]), "."))
  nm <- if (!is.null(name_col)) body[, name_col] else
     if (any(is_index)) paste0(prefix, body[, which(is_index)[1L]]) else
    paste0(prefix, seq_len(nrow(body)))
  # Totals and notes under the table
  drop <- fl_is_total(nm)
  if (any(drop)) notes <- c(notes, paste0(label, ": the total row was not used."))
  only_text <- rowSums(matrix(!fl_blank(body[, pos, drop = FALSE]), nrow(body))) == 0
  if (any(only_text & !drop)) notes <- c(notes, paste0(label, ": rows without numbers were not used (",
                                                      fl_list(nm[only_text & !drop]), ")."))
  keep <- !(drop | only_text)
  body <- body[keep, , drop = FALSE]; nm <- nm[keep]
  if (!length(nm)) fl_stop(label, ": no numbers were found.")
  fl_check_names(nm, label)
  out <- data.frame(Name = nm, stringsAsFactors = FALSE)
  # All number columns are read together, so they use the same decimal sign
  cells <- body[, pos, drop = FALSE]
  values <- matrix(fl_numbers(cells, dec), nrow(cells))
  for (j in seq_along(pos)) {
    bad <- which(is.na(values[, j]))
    if (length(bad)) {
      v <- cells[bad[1L], j]
      fl_stop(label, ": the ", fields[[j]]$title, " of \"", nm[bad[1L]], "\" is ",
              if (fl_blank(v)) "missing." else paste0("not a number (\"", v, "\")."))
    }
    out[[names(pos)[j]]] <- values[, j]
  }
  list(data = out, notes = notes)
}

# Points on a map: name, x, y and (optional) load.
fl_points <- function(raw, label, load = TRUE, load_title = "load") {
  fields <- list(
    x = list(pattern = "^(x|xi|a|ai)$|^x(coord|koord|pos|axis|km|m$|ft|unit)|^lon|^boylam", title = "x coordinate"),
    y = list(pattern = "^(y|yi|b|bi)$|^y(coord|koord|pos|axis|km|m$|ft|unit)|^lat|^enlem", title = "y coordinate"))
  if (load) fields$load <- list(title = load_title, pattern = paste0(
    "load|weight|^(w|wi|l|li)$|trip|^ton|truck|demand|faculty|population|people|volume|flow|frequency|",
    "quantity|yuk|agirlik|talep|sefer|miktar"))
  r <- fl_records(raw, label, fields)
  if (load && any(r$data$load < 0)) fl_stop(label, ": the ", load_title, " cannot be negative (",
                                            r$data$Name[r$data$load < 0][1L], ").")
  if (load && sum(r$data$load) <= 0) fl_stop(label, ": the total ", load_title, " must be larger than zero.")
  if (max(abs(as.matrix(r$data[-1L]))) > 1e12) fl_stop(label, ": the numbers are too large.")
  r
}

# ---- Typed values -----------------------------------------------------------

# Split typed names or numbers: semicolons or new lines, otherwise commas.
fl_typed_split <- function(text) {
  text <- if (is.null(text)) "" else text
  x <- strsplit(text, if (grepl("[;\n\t]", text)) "[;\n\t]+" else ",")[[1L]]
  x <- fl_clean(x)
  if (grepl("[;\n\t]", text)) x[nzchar(x)] else x
}

fl_typed_numbers <- function(text, label) {
  x <- fl_typed_split(text)
  v <- fl_numbers(x, dec = if (grepl("[;\n\t]", text)) "," else ".")
  if (!length(x) || anyNA(v)) fl_stop(label, ": enter one number per item, separated by commas.")
  v
}

# Use the typed names if the matrix has no names of its own.
fl_typed_names <- function(text, n, label) {
  x <- fl_typed_split(text)
  if (length(x) != n) fl_stop(label, ": ", length(x), " names are given, but the matrix needs ", n, ".")
  fl_check_names(x, label)
  x
}

# ---- Data source panel (used by every module) -------------------------------

# typed: inputs for the "Type in" option; tables: list(list(label, pattern, optional));
# templates: named list of example tables that can be downloaded.
fl_data_ui <- function(ns, examples, typed, tables, help, templates) {
  two <- length(tables) > 1L
  shiny::tagList(
    shiny::radioButtons(ns("src"), "Data source", inline = TRUE,
      choices = c("Example" = "example", "Type in" = "type", "Upload a file" = "upload")),
    shiny::conditionalPanel("input.src != 'upload'", ns = ns,
      shiny::selectInput(ns("example"), "Example data set", choices = examples)),
    shiny::conditionalPanel("input.src == 'type'", ns = ns,
      shiny::helpText("The boxes start with the selected example. Separate values with commas",
        "(use semicolons if you write decimal commas). You can also paste cells from Excel."),
      typed),
    shiny::conditionalPanel("input.src == 'upload'", ns = ns,
      shiny::fileInput(ns("file"),
        if (two) paste0("Excel or CSV file: ", tables[[1L]]$label, " (or one workbook with both tables)")
        else "Excel (.xlsx, .xls) or CSV file", accept = c(".xlsx", ".xls", ".csv", ".txt")),
      if (two) shiny::fileInput(ns("file2"), paste0("Second file: ", tables[[2L]]$label,
        if (isTRUE(tables[[2L]]$optional)) " (optional)" else " (only if it is not in the first file)"),
        accept = c(".xlsx", ".xls", ".csv", ".txt")),
      shiny::uiOutput(ns("sheet_ui")),
      shiny::helpText(help),
      shiny::tagList(lapply(seq_along(templates), function(i) shiny::div(style = "margin-bottom: 5px;",
        shiny::downloadButton(ns(paste0("template", i)), paste0("Example file: ", names(templates)[i], " (CSV)")))))
    )
  )
}

# Example tables are saved with semicolons; the first line tells Excel the separator.
fl_write_csv <- function(df, file) {
  body <- utils::capture.output(utils::write.table(df, sep = ";", row.names = FALSE, quote = FALSE, na = ""))
  writeLines(c("sep=;", body), file)
}

# Server part of the upload: returns a reactive list(tables = raw tables, notes).
fl_upload_server <- function(input, output, session, tables, templates) {
  two <- length(tables) > 1L
  optional <- two && isTRUE(tables[[2L]]$optional)
  # Which file was uploaded last
  clock <- shiny::reactiveValues(n = 0, file = 0, file2 = 0)
  shiny::observeEvent(input$file, { clock$n <- clock$n + 1; clock$file <- clock$n }, priority = 10)
  shiny::observeEvent(input$file2, { clock$n <- clock$n + 1; clock$file2 <- clock$n }, priority = 10)
  book <- shiny::reactive({
    shiny::validate(shiny::need(input$file, "Please upload a file."))
    fl_guard(fl_read_file(input$file$datapath, input$file$name))
  })
  book2 <- shiny::reactive({
    # A new workbook with several sheets replaces an older second file
    if (is.null(input$file2) || (length(book()) > 1L && clock$file > clock$file2)) return(NULL)
    fl_guard(fl_read_file(input$file2$datapath, input$file2$name))
  })
  like <- function(book, k) grepl(tables[[k]]$pattern, fl_key(names(book)))
  auto1 <- function(b) {
    if (!two) return(names(b)[if (any(like(b, 1L))) which(like(b, 1L))[1L] else 1L])
    hit <- which(like(b, 1L) & !like(b, 2L))
    if (!length(hit)) hit <- which(!like(b, 2L))
    names(b)[if (length(hit)) hit[1L] else 1L]
  }
  auto2 <- function(b, used) {
    rest <- setdiff(names(b), used)
    hit <- rest[like(b[rest], 2L)]
    if (length(hit)) return(hit[1L])
    if (length(rest) && (!optional || length(b) == 2L)) rest[1L] else "(none)"
  }
  choose <- function(value, choices, auto) if (!is.null(value) && value %in% choices) value else auto

  output$sheet_ui <- shiny::renderUI({
    shiny::req(input$file)
    b <- book()
    s1 <- auto1(b)
    b2 <- if (two) book2()
    ns <- session$ns
    shiny::tagList(
      if (length(b) > 1L) shiny::selectInput(ns("sheet"), paste("Sheet with", tables[[1L]]$label), names(b), s1),
      if (two && !is.null(b2) && length(b2) > 1L)
        shiny::selectInput(ns("sheet2"), paste("Sheet with", tables[[2L]]$label), names(b2), auto2(b2, character(0))),
      if (two && is.null(b2) && length(b) > 1L)
        shiny::selectInput(ns("sheet2"), paste("Sheet with", tables[[2L]]$label), c(names(b), "(none)"), auto2(b, s1))
    )
  })

  for (i in seq_along(templates)) local({
    k <- i
    output[[paste0("template", k)]] <- shiny::downloadHandler(
      filename = function() paste0("example_", gsub("[^A-Za-z0-9]+", "_", names(templates)[k]), ".csv"),
      content = function(file) fl_write_csv(templates[[k]], file))
  })

  shiny::reactive({
    b <- book()
    s1 <- choose(input$sheet, names(b), auto1(b))
    from <- function(label, file, b, s) paste0("Read ", label, " from ", file, if (length(b) > 1L) paste0(", sheet \"", s, "\""))
    out <- list(first = b[[s1]], second = NULL, notes = from(tables[[1L]]$label, input$file$name, b, s1))
    if (two) {
      b2 <- book2()
      src <- if (is.null(b2)) b else b2
      file <- if (is.null(b2)) input$file$name else input$file2$name
      s2 <- if (is.null(b2) && length(b) < 2L) "(none)" else
        choose(input$sheet2, c(names(src), "(none)"), auto2(src, if (is.null(b2)) s1 else character(0)))
      if (s2 != "(none)") {
        out$second <- src[[s2]]
        out$notes <- c(out$notes, from(tables[[2L]]$label, file, src, s2))
      } else if (!optional) {
        shiny::validate(shiny::need(FALSE, paste0("The table with ", tables[[2L]]$label, " is missing. ",
          "Put it on a second sheet of the workbook or upload it as a second file.")))
      }
    }
    out
  })
}

fl_notes <- function(notes) {
  if (!length(notes)) return(NULL)
  shiny::div(class = "text-muted", style = "margin-bottom: 10px;", lapply(notes, function(x) shiny::div(x)))
}

# ---- Tables -----------------------------------------------------------------

# HTML table from a character matrix. style: matrix of CSS texts for the cells.
fl_html_table <- function(cells, rows, cols, corner = "", style = NULL, bold_last = FALSE) {
  t <- shiny::tags
  if (is.null(style)) style <- matrix("", nrow(cells), ncol(cells))
  if (bold_last) {
    style[nrow(style), ] <- paste0(style[nrow(style), ], "font-weight:bold;")
    style[-nrow(style), ncol(style)] <- paste0(style[-nrow(style), ncol(style)], "font-weight:bold;")
  }
  head <- t$tr(t$th(corner), lapply(cols, function(x) t$th(style = "text-align:right;", x)))
  body <- lapply(seq_len(nrow(cells)), function(i) t$tr(t$th(rows[i]), lapply(seq_len(ncol(cells)), function(j)
    t$td(style = paste0("text-align:right;", style[i, j]), cells[i, j]))))
  t$div(style = "overflow-x:auto;",
        t$table(class = "table table-bordered table-condensed", style = "width:auto;", t$thead(head), t$tbody(body)))
}

# ---- Plots ------------------------------------------------------------------

# Shorten long names; if the beginnings are the same, keep the end of the name ("Dep..12")
fl_short <- function(x, n = 18L) {
  long <- nchar(x) > n
  out <- ifelse(long, paste0(substr(x, 1L, n - 2L), ".."), x)
  if (anyDuplicated(out)) {
    out <- ifelse(long, paste0(substr(x, 1L, max(1L, n - 5L)), "..", substr(x, nchar(x) - 2L, nchar(x))), x)
  }
  out
}

# Width of the left margin (in lines) for horizontal names
fl_margin <- function(names, cex = 1) min(13, max(3, 0.52 * cex * max(nchar(names)) + 1.2))

# Axis with normal numbers (never 1e+05)
fl_axis <- function(side, at = graphics::axTicks(side), ...) {
  graphics::axis(side, at = at, labels = formatC(at, format = "fg", digits = 8, big.mark = ","), las = 1, ...)
}

# Horizontal bars with the values at the end; the first value is on top.
fl_hbars <- function(values, names, main, xlab, col = fl_col[["blue"]], digits = 2) {
  n <- length(values)
  col <- rep(col, length.out = n)
  names <- fl_short(names, 24L)
  cex <- if (n > 14L) 0.75 else 0.95
  old <- graphics::par(mar = c(4.2, fl_margin(names, cex), 3, 1)); on.exit(graphics::par(old))
  top <- max(values, 0); low <- min(values, 0)
  if (top == low) top <- 1
  b <- graphics::barplot(rev(values), names.arg = rev(names), horiz = TRUE, las = 1, col = rev(col), border = NA,
    xlim = c(low - if (low < 0) 0.16 * (top - low) else 0, top + 0.16 * (top - low)), xaxt = "n",
    xlab = xlab, main = main, cex.names = cex)
  fl_axis(1)
  graphics::text(rev(values), b, fl_fmt(rev(values), digits), pos = ifelse(rev(values) < 0, 2, 4), cex = cex, xpd = NA)
}

# Heat map of a matrix with the values in the cells. box: cells with an orange frame.
fl_heatmap <- function(values, rows, cols, main, xlab = "To", ylab = "From", box = NULL, digits = 1) {
  nr <- nrow(values); nc <- ncol(values)
  rows <- fl_short(rows); cols <- fl_short(cols, max(6L, min(18L, floor(110 / nc))))
  old <- graphics::par(mar = c(1, fl_margin(rows) + 1.2, 5, 1)); on.exit(graphics::par(old))
  graphics::plot(NA, xlim = c(0.5, nc + 0.5), ylim = c(nr + 0.5, 0.5), xaxs = "i", yaxs = "i",
                 axes = FALSE, xlab = "", ylab = "")
  finite <- values[is.finite(values)]
  top <- if (length(finite) && max(finite) > 0) max(finite) else 1
  level <- pmin(pmax(values / top, 0), 1)
  ramp <- grDevices::colorRamp(c("#FFFFFF", "#2C7BB6"))
  cex <- max(0.45, min(1, 11 / max(nr, nc)))
  for (i in seq_len(nr)) for (j in seq_len(nc)) {
    v <- values[i, j]
    fill <- if (is.na(v)) "#F4F4F4" else if (is.infinite(v)) "#D9D9D9" else grDevices::rgb(ramp(level[i, j]), maxColorValue = 255)
    graphics::rect(j - 0.5, i - 0.5, j + 0.5, i + 0.5, col = fill, border = "white")
    graphics::text(j, i, if (is.na(v)) "-" else if (is.infinite(v)) "M" else fl_fmt(v, digits), cex = cex,
                   col = if (is.finite(v) && level[i, j] > 0.6) "white" else fl_col[["dark"]])
  }
  if (!is.null(box)) for (k in seq_len(nrow(box))) {
    graphics::rect(box[k, 2L] - 0.48, box[k, 1L] - 0.47, box[k, 2L] + 0.48, box[k, 1L] + 0.47,
                   border = fl_col[["orange"]], lwd = 3)
  }
  graphics::axis(3, seq_len(nc), cols, tick = FALSE, line = -0.8, cex.axis = max(0.6, cex))
  graphics::axis(2, seq_len(nr), rows, tick = FALSE, line = -0.8, las = 1, cex.axis = max(0.6, cex))
  graphics::mtext(xlab, 3, line = 1.6, cex = 0.9)
  graphics::mtext(ylab, 2, line = fl_margin(rows) - 0.2, cex = 0.9)
  graphics::title(main = main, line = 3.3)
}

# Range with some space around the points
fl_range <- function(v, extra = 0.12) {
  r <- range(v); d <- diff(r)
  if (d == 0) d <- 1
  r + c(-1, 1) * extra * d
}

# Empty map with equal scales; the legend stands on the right, outside the map.
fl_map <- function(x, y, main, right = 13, xlab = "x coordinate", ylab = "y coordinate") {
  graphics::par(mar = c(4.2, 4.5, 3, right))
  graphics::plot(NA, xlim = fl_range(x), ylim = fl_range(y), asp = 1, las = 1, xlab = xlab, ylab = ylab, main = main)
  graphics::grid(col = fl_col[["grid"]], lty = 1)
}

fl_side_legend <- function(legend, ...) {
  u <- graphics::par("usr")
  graphics::legend(u[2L] + 0.01 * (u[1L] - u[2L]) * -1, u[4L], legend = legend, xpd = NA, bty = "n", ...)
}

# Names next to points: above, below, right or left, wherever there is free space
fl_labels <- function(x, y, labels, avoid_x = x, avoid_y = y, cex = 0.9, col = fl_col[["dark"]]) {
  w <- graphics::strwidth(labels, cex = cex); h <- graphics::strheight("A", cex = cex)
  gap_y <- 1.6 * h; gap_x <- 1.2 * graphics::strwidth("M")
  taken <- matrix(0, 0L, 4L)
  u <- graphics::par("usr")
  for (i in seq_along(x)) {
    cx <- x[i] + c(0, 0, gap_x + w[i] / 2, -gap_x - w[i] / 2)
    cy <- y[i] + c(gap_y, -gap_y, 0, 0)
    box <- cbind(cx - w[i] / 2, cx + w[i] / 2, cy - 0.7 * h, cy + 0.7 * h)
    clash <- vapply(1:4, function(k) {
      b <- box[k, ]
      sum(taken[, 1L] < b[2L] & taken[, 2L] > b[1L] & taken[, 3L] < b[4L] & taken[, 4L] > b[3L]) +
        sum(avoid_x > b[1L] & avoid_x < b[2L] & avoid_y > b[3L] - h / 2 & avoid_y < b[4L] + h / 2) +
        (b[1L] < u[1L] || b[2L] > u[2L] || b[3L] < u[3L] || b[4L] > u[4L])
    }, numeric(1))
    k <- which.min(clash)
    taken <- rbind(taken, box[k, ])
    graphics::text(cx[k], cy[k], labels[i], cex = cex, col = rep(col, length.out = length(x))[i], xpd = NA)
  }
}

# Circle size that shows the load
fl_bubble <- function(load) 0.8 + 2.4 * sqrt(load / max(load))
