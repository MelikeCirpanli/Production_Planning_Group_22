# =====================================================================
# Topic: Inventory Planning (Assignment 5)
#
# Sub-modules (one tab each, reached from "Inventory Planning" in the menu)
#  1) ABC analysis:        $ volume = annual demand x unit cost, sorted,
#                          cumulative %, class A / B / C (limits 80 % / 95 %)
#  2) EOQ & reorder point: Q* = sqrt(2 K lambda / h),  T = Q / lambda,
#                          G(Q) = K lambda / Q + h Q / 2
#                          R = lambda tau. If tau > T: n = floor(tau / T)
#                          orders are already on the way and
#                          R = lambda (tau - n T) = lambda tau - n Q
#  3) Production lot size: h' = h (1 - lambda / P),  Q* = sqrt(2 K lambda / h')
#                          uptime T1 = Q / P, downtime T2 = Q / lambda - Q / P
#                          H = Q (1 - lambda / P),  G(Q) = K lambda / Q + h H / 2
#  4) All-units discount:  for each price c_j: EOQ_j = sqrt(2 K lambda / h_j)
#                          realizable if q_j <= EOQ_j < q_(j+1)
#                          candidate = EOQ_j, or q_j if EOQ_j < q_j
#                          G_j(Q) = lambda c_j + K lambda / Q + h_j Q / 2
#  5) Newsvendor:          c_o = c - v,  c_u = p - c + B
#                          critical ratio = c_u / (c_u + c_o),  F(Q*) = CR
#                          order quantity = max(Q* - u, 0)
#
# Common rules
#  * Holding cost is entered as h or as I x c.
#  * Time units: 1 year = 12 months = 52 weeks = "working days per year".
#    Everything is converted to "per year" before any calculation.
#  * Q, safety stock and reorder points are rounded UP to whole units and
#    the cost of the rounded policy is shown.
#
# Only shiny and readxl are used (both already in manifest.json). Excel
# download uses writexl / openxlsx if installed, otherwise a small
# built-in .xlsx writer (no new package is needed).
# All names start with "inv_" so they do not clash with other modules.
# =====================================================================


# ---------------------------------------------------------------------
# 1) GENERAL HELPERS
# ---------------------------------------------------------------------

inv_units <- c("Day" = "day", "Week" = "week", "Month" = "month", "Year" = "year")

# How many "unit"s are there in one year
inv_per_year <- function(unit, wd) {
  switch(unit, day = wd, week = 52, month = 12, year = 1)
}

# Number formatting for the screen: whole numbers without decimals
inv_fmt <- function(x, digits = 2) {
  vapply(x, function(v) {
    if (is.null(v) || length(v) == 0 || is.na(v)) return("-")
    if (!is.finite(v)) return(as.character(v))
    if (abs(v - round(v)) < 1e-9) return(format(round(v), big.mark = ",", scientific = FALSE))
    if (abs(v) < 1 && digits >= 2) return(as.character(signif(v, 4)))  # e.g. 0.7692
    format(round(v, digits), nsmall = digits, big.mark = ",", scientific = FALSE)
  }, character(1))
}

# Numeric columns of a data frame -> formatted text (for renderTable)
inv_fmt_df <- function(df) {
  for (j in seq_along(df)) if (is.numeric(df[[j]])) df[[j]] <- inv_fmt(df[[j]])
  df
}

# Round up to whole units (the small tolerance keeps 400.0000000001 at 400)
inv_up <- function(x) ceiling(x - 1e-9)

# Checks one numeric input; returns a message or NULL
inv_num_msg <- function(x, label, positive = TRUE) {
  if (is.null(x) || length(x) == 0 || is.na(x)) return(paste0(label, " is missing."))
  if (x < 0) return(paste0(label, " cannot be negative."))
  if (positive && x == 0) return(paste0(label, " must be greater than zero."))
  NULL
}

# Red box with all problems in the inputs
inv_warning_box <- function(msgs) {
  if (length(msgs) == 0) return(NULL)
  div(class = "alert alert-danger",
      strong("Please check the inputs:"),
      tags$ul(lapply(msgs, tags$li)))
}

# Yellow box with notes that do not stop the calculation
inv_note_box <- function(notes) {
  if (length(notes) == 0) return(NULL)
  div(class = "alert alert-warning", tags$ul(lapply(notes, tags$li)))
}

# Blue box with the one-sentence policy summary
inv_summary_box <- function(txt) {
  div(class = "alert alert-info", style = "font-size: 16px;", strong("Policy: "), txt)
}

inv_stop_msg <- "Results are shown after the inputs are corrected (see the warning above)."

# Text -> number. Accepts "1,200.50", "$45", "25%" (= 0.25), "12,5" (= 12.5).
# eu = TRUE (semicolon files): "." is a thousands separator ("1.200,50").
inv_as_num <- function(x, eu = FALSE) {
  if (is.numeric(x)) return(as.numeric(x))
  x <- trimws(as.character(x))
  pct <- grepl("%\\s*$", x)
  x <- gsub("[[:space:]$%€£₺]|TL|USD|EUR", "", x)
  tr <- grepl("^-?[0-9]{1,3}(\\.[0-9]{3})+(,[0-9]+)?$", x) & (eu | grepl(",", x, fixed = TRUE))
  x[tr] <- gsub(".", "", x[tr], fixed = TRUE)
  en <- !tr & grepl("^-?[0-9]{1,3}(,[0-9]{3})+(\\.[0-9]+)?$", x)
  x[en] <- gsub(",", "", x[en], fixed = TRUE)
  x[!en] <- gsub(",", ".", x[!en], fixed = TRUE)
  v <- suppressWarnings(as.numeric(x))
  v[pct] <- v[pct] / 100
  v
}

# Column names -> simple keys ("Annual demand" -> "annualdemand")
inv_key <- function(x) gsub("[^a-z0-9]", "", tolower(x))

# Finds the first column whose name fits one of the aliases (or NA).
# Exact names are tried first, then names that start with an alias.
inv_find_col <- function(df, aliases, exclude = integer(0)) {
  keys <- inv_key(names(df))
  keys[exclude] <- NA
  j <- match(aliases, keys)
  j <- j[!is.na(j)]
  if (length(j)) return(j[1])
  for (a in aliases[nchar(aliases) >= 4]) {
    k <- which(startsWith(keys, a))
    if (length(k)) return(k[1])
  }
  NA_integer_
}

# How many alias groups (e.g. demand, cost, ...) appear among these names
inv_alias_hits <- function(names_, groups) {
  keys <- inv_key(names_)
  as.numeric(sum(vapply(groups, function(a) {
    any(keys %in% a) ||
      any(vapply(a[nchar(a) >= 4], function(x) any(startsWith(keys, x)), logical(1)))
  }, logical(1))))
}

# Time unit written in a column name ("Lead time (days)" -> "day")
inv_unit_from_text <- function(x) {
  x <- tolower(x)
  if (grepl("day|daily", x)) "day"
  else if (grepl("week|\\bwk", x)) "week"
  else if (grepl("month|\\bmo\\b", x)) "month"
  else if (grepl("year|annual|\\byr\\b", x)) "year"
  else NA_character_
}

# Lines of a text / csv file -> table of text cells (no header yet)
inv_lines_to_raw <- function(lines) {
  lines <- sub("^﻿", "", lines)
  lines <- lines[nzchar(trimws(lines))]
  if (!length(lines)) stop("The file is empty.")
  top <- paste(head(lines, 30), collapse = "\n")
  sep <- if (grepl("\t", top, fixed = TRUE)) "\t" else if (grepl(";", top, fixed = TRUE)) ";" else ","
  n <- max(count.fields(textConnection(lines), sep = sep, quote = "\"", comment.char = ""), na.rm = TRUE)
  raw <- read.table(text = lines, sep = sep, quote = "\"", header = FALSE, colClasses = "character",
                    fill = TRUE, col.names = paste0("V", seq_len(n)), strip.white = TRUE,
                    comment.char = "", na.strings = character(0))
  attr(raw, "eu") <- sep == ";"
  raw
}

# Table of text cells -> data frame. Empty rows / columns are removed, title
# lines above the header are skipped (the header is the first mostly-text row,
# or the one with the most known column names), numeric columns become numbers.
inv_raw_to_df <- function(raw, want = NULL) {
  eu <- isTRUE(attr(raw, "eu"))
  raw <- as.data.frame(lapply(raw, function(v) { v <- trimws(as.character(v)); v[is.na(v)] <- ""; v }),
                       stringsAsFactors = FALSE)
  raw <- raw[rowSums(raw != "") > 0, colSums(raw != "") > 0, drop = FALSE]
  if (nrow(raw) == 0) stop("The file is empty.")
  rows <- seq_len(min(15, nrow(raw)))
  is_text <- vapply(rows, function(i) {
    ne <- unlist(raw[i, ], use.names = FALSE); ne <- ne[ne != ""]
    length(ne) >= min(2, ncol(raw)) && mean(is.na(inv_as_num(ne, eu))) >= 0.5
  }, logical(1))
  cand <- rows[is_text]
  hdr <- 0
  if (length(cand)) {
    hdr <- cand[1]
    if (!is.null(want)) {
      hits <- vapply(cand, function(i) inv_alias_hits(unlist(raw[i, ], use.names = FALSE), want), numeric(1))
      if (max(hits) > 0) hdr <- cand[which.max(hits)]
    }
  }
  nm <- if (hdr > 0) unlist(raw[hdr, ], use.names = FALSE) else rep("", ncol(raw))
  nm[nm == ""] <- paste0("Column", which(nm == ""))
  df <- raw[setdiff(seq_len(nrow(raw)), seq_len(hdr)), , drop = FALSE]
  names(df) <- make.unique(nm)
  rownames(df) <- NULL
  for (j in seq_along(df)) {
    v <- df[[j]]; num <- inv_as_num(v, eu)
    if (all(!is.na(num) | v == "")) df[[j]] <- num else df[[j]][v == ""] <- NA
  }
  df
}

# "Parameter | Value | (Unit)" layout -> one row per value column
inv_vertical <- function(raw, want) {
  eu <- isTRUE(attr(raw, "eu"))
  raw <- as.data.frame(lapply(raw, function(v) { v <- trimws(as.character(v)); v[is.na(v)] <- ""; v }),
                       stringsAsFactors = FALSE)
  raw <- raw[rowSums(raw != "") > 0, colSums(raw != "") > 0, drop = FALSE]
  if (ncol(raw) < 2) return(NULL)
  lab <- raw[[1]]
  numeric_col <- vapply(raw[-1], function(v) sum(!is.na(inv_as_num(v, eu))) >= 2, logical(1))
  vcols <- which(numeric_col) + 1
  if (!length(vcols)) return(NULL)
  ucols <- setdiff(seq_len(ncol(raw))[-1], vcols)          # text columns = units
  label <- if (length(ucols)) paste(lab, apply(raw[ucols], 1, paste, collapse = " ")) else lab
  out <- lapply(vcols, function(j) {
    val <- inv_as_num(raw[[j]], eu)
    ok <- !is.na(val) & lab != ""
    if (!any(ok)) return(NULL)
    first <- which(ok)[1]
    nm_cell <- raw[[j]][seq_len(first - 1)]
    nm_cell <- nm_cell[nm_cell != "" & is.na(inv_as_num(nm_cell, eu))]
    item <- if (length(nm_cell)) tail(nm_cell, 1) else paste("Column", j)
    if (grepl("^values?$", item, ignore.case = TRUE)) item <- "Item"
    row <- as.list(val[ok]); names(row) <- make.unique(label[ok])
    data.frame(c(list(Item = item), row), check.names = FALSE, stringsAsFactors = FALSE)
  })
  out <- out[!vapply(out, is.null, logical(1))]
  if (!length(out)) return(NULL)
  if (length(out) > 1 && length(unique(lapply(out, names))) > 1) out <- out[1]
  do.call(rbind, out)
}

# Reads an uploaded .csv / .txt (comma, semicolon or tab) or .xlsx / .xls file.
# Every sheet of a workbook is tried; the one with the most known column
# names (want = list of alias groups) is used, unless a sheet is chosen.
# vertical = TRUE also accepts the "Parameter | Value" layout.
inv_read_file <- function(path, name, want = NULL, vertical = FALSE, sheet = NULL, hint = NULL,
                          key = NULL) {
  ext <- tolower(tools::file_ext(name))
  raws <- if (ext %in% c("xlsx", "xls")) {
    sh <- readxl::excel_sheets(path)
    if (!is.null(sheet) && sheet %in% sh) sh <- sheet
    setNames(lapply(sh, function(s) {
      r <- suppressMessages(readxl::read_excel(path, sheet = s, col_names = FALSE, col_types = "text",
                                               .name_repair = "minimal"))
      r <- as.data.frame(r, stringsAsFactors = FALSE)
      names(r) <- paste0("V", seq_along(r))
      r
    }), sh)
  } else {
    list(File = inv_lines_to_raw(readLines(path, warn = FALSE, encoding = "UTF-8")))
  }
  best <- NULL; best_score <- -Inf
  for (s in names(raws)) {
    raw <- raws[[s]]
    if (nrow(raw) == 0 || ncol(raw) == 0) next
    df <- tryCatch(inv_raw_to_df(raw, want), error = function(e) NULL)
    # score = known column names; a column that only this module has (key) counts 10 times
    score <- function(nm) inv_alias_hits(nm, want) + if (is.null(key)) 0 else 10 * inv_alias_hits(nm, want[key])
    sc <- if (is.null(df) || nrow(df) == 0) -1 else if (is.null(want)) 0 else score(names(df))
    if (vertical && !is.null(want)) {
      vd <- tryCatch(inv_vertical(raw, want), error = function(e) NULL)
      if (!is.null(vd)) {
        vs <- score(names(vd))
        if (vs > sc) { df <- vd; sc <- vs }
      }
    }
    if (!is.null(hint) && grepl(hint, s, ignore.case = TRUE)) sc <- sc + 0.5   # tie-break by sheet name
    if (!is.null(df) && sc > best_score) {
      best <- df; best_score <- sc
      attr(best, "sheet") <- if (length(raws) > 1) s else NULL
    }
  }
  if (is.null(best)) stop("No data found in the file.")
  best
}

# Reads a table typed into a text box (header line + rows)
inv_parse_text <- function(txt, want = NULL) {
  inv_raw_to_df(inv_lines_to_raw(strsplit(txt, "\n", fixed = TRUE)[[1]]), want)
}

# ---- Excel (.xlsx) writer ------------------------------------------------
inv_xml_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

inv_col_letter <- function(j) {
  s <- ""
  while (j > 0) {
    r <- (j - 1) %% 26
    s <- paste0(LETTERS[r + 1], s)
    j <- (j - 1) %/% 26
  }
  s
}

# Smallest possible .xlsx: one sheet, numbers as numbers, text as text
inv_write_xlsx_basic <- function(df, path, sheet = "Results") {
  cell <- function(v, ref) {
    if (length(v) == 0 || is.na(v)) return("")
    if (is.numeric(v) && is.finite(v))
      return(sprintf("<c r=\"%s\"><v>%s</v></c>", ref, format(v, digits = 15, scientific = FALSE)))
    sprintf("<c r=\"%s\" t=\"inlineStr\"><is><t>%s</t></is></c>", ref,
            inv_xml_escape(as.character(v)))
  }
  letters_ <- vapply(seq_along(df), inv_col_letter, character(1))
  rows <- character(nrow(df) + 1)
  rows[1] <- paste0("<row r=\"1\">",
                    paste0(mapply(cell, names(df), paste0(letters_, 1)), collapse = ""), "</row>")
  for (i in seq_len(nrow(df))) {
    cells <- vapply(seq_along(df), function(j) cell(df[[j]][i], paste0(letters_[j], i + 1)), character(1))
    rows[i + 1] <- paste0("<row r=\"", i + 1, "\">", paste0(cells, collapse = ""), "</row>")
  }
  ns_main <- "http://schemas.openxmlformats.org/spreadsheetml/2006/main"
  ns_rel  <- "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
  ns_pkg  <- "http://schemas.openxmlformats.org/package/2006/relationships"
  head <- "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n"
  files <- list(
    "[Content_Types].xml" = paste0(head,
      "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\">",
      "<Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/>",
      "<Default Extension=\"xml\" ContentType=\"application/xml\"/>",
      "<Override PartName=\"/xl/workbook.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml\"/>",
      "<Override PartName=\"/xl/worksheets/sheet1.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml\"/>",
      "</Types>"),
    "_rels/.rels" = paste0(head, "<Relationships xmlns=\"", ns_pkg, "\">",
      "<Relationship Id=\"rId1\" Type=\"", ns_rel, "/officeDocument\" Target=\"xl/workbook.xml\"/>",
      "</Relationships>"),
    "xl/workbook.xml" = paste0(head, "<workbook xmlns=\"", ns_main, "\" xmlns:r=\"", ns_rel, "\">",
      "<sheets><sheet name=\"", inv_xml_escape(sheet), "\" sheetId=\"1\" r:id=\"rId1\"/></sheets></workbook>"),
    "xl/_rels/workbook.xml.rels" = paste0(head, "<Relationships xmlns=\"", ns_pkg, "\">",
      "<Relationship Id=\"rId1\" Type=\"", ns_rel, "/worksheet\" Target=\"worksheets/sheet1.xml\"/>",
      "</Relationships>"),
    "xl/worksheets/sheet1.xml" = paste0(head, "<worksheet xmlns=\"", ns_main, "\"><sheetData>",
      paste0(rows, collapse = ""), "</sheetData></worksheet>")
  )
  tmp <- tempfile("xlsx_")
  for (f in names(files)) {
    dir.create(dirname(file.path(tmp, f)), recursive = TRUE, showWarnings = FALSE)
    con <- file(file.path(tmp, f), open = "w", encoding = "UTF-8")
    writeLines(files[[f]], con)
    close(con)
  }
  path <- normalizePath(path, mustWork = FALSE)
  if (file.exists(path)) file.remove(path)
  old <- setwd(tmp)
  on.exit(setwd(old), add = TRUE)
  utils::zip(path, files = ".", flags = "-r9XqD")
  invisible(path)
}

inv_write_xlsx <- function(df, path, sheet = "Results") {
  if (requireNamespace("writexl", quietly = TRUE)) {
    writexl::write_xlsx(setNames(list(df), sheet), path)
  } else if (requireNamespace("openxlsx", quietly = TRUE)) {
    openxlsx::write.xlsx(df, path, sheetName = sheet)
  } else {
    inv_write_xlsx_basic(df, path, sheet)
  }
  invisible(path)
}

# Two download buttons (CSV + Excel) and their handlers
inv_download_ui <- function(ns, name) {
  div(style = "margin: 8px 0 18px;",
      downloadButton(ns(paste0(name, "_csv")), "Download CSV"),
      downloadButton(ns(paste0(name, "_xlsx")), "Download Excel"))
}

inv_download_server <- function(output, name, data_fun, file_stub) {
  output[[paste0(name, "_csv")]] <- downloadHandler(
    filename = function() paste0(file_stub, ".csv"),
    content  = function(file) write.csv(data_fun(), file, row.names = FALSE)
  )
  output[[paste0(name, "_xlsx")]] <- downloadHandler(
    filename = function() paste0(file_stub, ".xlsx"),
    content  = function(file) inv_write_xlsx(data_fun(), file)
  )
}

# ---- Holding cost: h directly or I x c ---------------------------------
inv_holding_ui <- function(ns, p, h = 2.5, I = 0.25, c = 10) {
  tagList(
    radioButtons(ns(paste0(p, "_hmode")), "Holding cost",
                 choices = c("Enter h directly" = "h", "Enter as I × c" = "ic"),
                 selected = "ic", inline = TRUE),
    conditionalPanel(
      condition = paste0("input.", p, "_hmode == 'h'"), ns = ns,
      numericInput(ns(paste0(p, "_h")), "h = holding cost ($ per unit per year)", h, min = 0)
    ),
    conditionalPanel(
      condition = paste0("input.", p, "_hmode == 'ic'"), ns = ns,
      fluidRow(
        column(6, numericInput(ns(paste0(p, "_I")), "I = annual interest rate (0.25 = 25%)", I, min = 0, step = 0.01)),
        column(6, numericInput(ns(paste0(p, "_c")), "c = unit cost ($)", c, min = 0))
      )
    )
  )
}

inv_holding_msgs <- function(input, p) {
  if (identical(input[[paste0(p, "_hmode")]], "h")) {
    inv_num_msg(input[[paste0(p, "_h")]], "Holding cost h")
  } else {
    c(inv_num_msg(input[[paste0(p, "_I")]], "Interest rate I"),
      inv_num_msg(input[[paste0(p, "_c")]], "Unit cost c"))
  }
}

inv_holding_value <- function(input, p) {
  if (identical(input[[paste0(p, "_hmode")]], "h")) input[[paste0(p, "_h")]]
  else input[[paste0(p, "_I")]] * input[[paste0(p, "_c")]]
}

# ---- Time units ----------------------------------------------------------
inv_rate_ui <- function(ns, p, label, value, unit = "week") {
  fluidRow(
    column(7, numericInput(ns(paste0(p, "_d")), label, value, min = 0)),
    column(5, selectInput(ns(paste0(p, "_dunit")), "per", inv_units, unit))
  )
}

inv_lead_ui <- function(ns, p, value, unit = "week") {
  tagList(
    fluidRow(
      column(7, numericInput(ns(paste0(p, "_tau")), "Lead time (τ)", value, min = 0)),
      column(5, selectInput(ns(paste0(p, "_lunit")), "in", inv_units, unit))
    ),
    numericInput(ns(paste0(p, "_wd")), "Working days per year", 250, min = 1),
    helpText("1 year = 12 months = 52 weeks = the working days entered above.",
             "All values are converted to 'per year' before the calculation.")
  )
}

# ---- Loading one item from a file (single-item modules) -----------------
inv_alias <- list(
  wd    = c("workingdays", "workingdaysperyear", "workdays", "daysperyear", "operatingdays", "wd"),
  d     = c("d", "demand", "annualdemand", "demandrate", "lambda", "yearlydemand", "annualusage",
            "usage", "monthlydemand", "weeklydemand", "dailydemand"),
  K     = c("k", "s", "a", "ordercost", "orderingcost", "setupcost", "setup", "costperorder",
            "costpersetup", "fixedcost", "orderingsetupcost", "replenishmentcost"),
  I     = c("i", "interestrate", "interest", "holdingrate", "carryingrate", "holdingcostrate",
            "carryingcostrate", "annualholdingrate", "inventorycarryingrate"),
  h     = c("h", "holdingcost", "holding", "carryingcost", "carrying", "inventoryholdingcost",
            "inventorycarryingcost", "storagecost"),
  c     = c("c", "unitcost", "costperunit", "purchasecost", "purchaseprice", "itemcost", "unitprice",
            "variablecost", "cost", "price"),
  tau   = c("leadtime", "tau", "lt", "l", "deliverytime", "replenishmentleadtime"),
  ss    = c("safetystock", "ss", "bufferstock"),
  P     = c("p", "productionrate", "production", "prodrate", "dailyproduction", "productionperday",
            "manufacturingrate", "supplyrate"),
  price = c("sellingprice", "saleprice", "salesprice", "price", "retailprice", "unitprice", "p", "r"),
  v     = c("salvage", "salvagevalue", "v", "residualvalue", "scrapvalue", "salvageprice"),
  B     = c("penalty", "penaltycost", "b", "goodwill", "goodwillcost", "lostsalescost",
            "shortagecost", "stockoutcost", "lostcustomer"),
  mu    = c("mean", "mu", "meandemand", "averagedemand", "expecteddemand", "avgdemand"),
  sd    = c("sd", "sigma", "std", "stdev", "stddev", "standarddeviation", "standarddev"),
  u     = c("u", "startinginventory", "initialinventory", "beginninginventory", "onhand",
            "inventoryonhand", "currentstock", "stock")
)
inv_item_alias <- c("item", "itemcode", "itemno", "itemnumber", "code", "sku", "part", "partno",
                    "partnumber", "product", "name", "description", "id")

inv_field_label <- c(wd = "Working days per year", d = "Demand rate", P = "Production rate P",
                     K = "Ordering / setup cost K", I = "Interest rate I", h = "Holding cost h",
                     c = "Unit cost c", tau = "Lead time", ss = "Safety stock", price = "Selling price p",
                     v = "Salvage value v", B = "Penalty B", mu = "Mean demand", sd = "Standard deviation",
                     u = "Starting inventory u")

# Sheet choice for Excel uploads ("Automatic" = the sheet with the best fitting columns)
inv_sheet_ui <- function(ns, id) {
  selectInput(ns(id), "Sheet (Excel)", choices = c("Automatic" = ""))
}
inv_sheet_server <- function(input, session, file_id, sheet_id) {
  observeEvent(input[[file_id]], {
    f <- input[[file_id]]
    sh <- if (tolower(tools::file_ext(f$name)) %in% c("xlsx", "xls"))
      tryCatch(readxl::excel_sheets(f$datapath), error = function(e) character(0)) else character(0)
    updateSelectInput(session, sheet_id, choices = c("Automatic" = "", sh), selected = "")
  })
}

inv_loader_ui <- function(ns, p, cols_help) {
  tagList(
    radioButtons(ns(paste0(p, "_src")), "Item data",
                 choices = c("Enter manually" = "manual",
                             "Load an item from a file (.csv / .xlsx)" = "file")),
    conditionalPanel(
      condition = paste0("input.", p, "_src == 'file'"), ns = ns,
      fileInput(ns(paste0(p, "_file")), NULL, accept = c(".csv", ".txt", ".xlsx", ".xls")),
      inv_sheet_ui(ns, paste0(p, "_sheet")),
      selectInput(ns(paste0(p, "_item")), "Item", choices = NULL),
      uiOutput(ns(paste0(p, "_loadinfo"))),
      helpText(cols_help, "Column names are recognised in many forms (e.g. 'Annual demand', 'D',",
               "'Setup cost', 'S', 'Holding cost (%)'). Title rows and a 'Parameter | Value' layout",
               "are also accepted. Units in the column names, e.g. 'Lead time (days)', are used.",
               "The values are copied into the fields below and can still be changed."),
      downloadLink(ns(paste0(p, "_sample")), "Download a sample item file")
    )
  )
}

# map: input fields (without prefix) that can be filled, in matching order
inv_loader_server <- function(input, output, session, p, map, sample_df, hint = NULL, key = NULL) {
  output[[paste0(p, "_sample")]] <- downloadHandler(
    filename = function() paste0("sample_items_", p, ".csv"),
    content  = function(file) write.csv(sample_df, file, row.names = FALSE)
  )
  inv_sheet_server(input, session, paste0(p, "_file"), paste0(p, "_sheet"))
  info <- reactiveVal(NULL)
  output[[paste0(p, "_loadinfo")]] <- renderUI(info())

  data <- reactive({
    f <- input[[paste0(p, "_file")]]
    req(f)
    df <- tryCatch(inv_read_file(f$datapath, f$name, want = inv_alias[map], vertical = TRUE,
                                 sheet = input[[paste0(p, "_sheet")]], hint = hint, key = key),
                   error = function(e) NULL)
    if (!is.null(df)) {
      nm <- names(df)
      attr(df, "orig") <- nm
      # "Holding cost (%)", "Holding cost rate", "Interest rate" ... -> interest rate I
      pct <- grepl("%|percent|rate", nm, ignore.case = TRUE) &
             grepl("holding|carrying|interest|inventory", nm, ignore.case = TRUE)
      names(df)[pct] <- paste0("interestrate_", seq_len(sum(pct)))
    }
    df
  })
  observeEvent(data(), {
    df <- data()
    if (is.null(df) || nrow(df) == 0) {
      info(div(class = "alert alert-danger", "The file could not be read."))
      return()
    }
    j <- inv_find_col(df, inv_item_alias)
    if (is.na(j) && !is.numeric(df[[1]])) j <- 1
    labels <- if (is.na(j)) paste("Row", seq_len(nrow(df))) else as.character(df[[j]])
    labels[is.na(labels) | labels == ""] <- paste("Row", which(is.na(labels) | labels == ""))
    updateSelectInput(session, paste0(p, "_item"), choices = setNames(seq_len(nrow(df)), make.unique(labels)))
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  observeEvent(list(data(), input[[paste0(p, "_item")]]), {
    df <- data()
    k <- suppressWarnings(as.integer(input[[paste0(p, "_item")]]))
    req(!is.null(df), length(k) == 1, !is.na(k), k <= nrow(df))
    orig <- attr(df, "orig")
    wd <- input[[paste0(p, "_wd")]]
    if (is.null(wd) || is.na(wd) || wd <= 0) wd <- 250
    dunit <- input[[paste0(p, "_dunit")]]
    used <- integer(0); found <- character(0); done <- list(); notes <- character(0)
    for (id in map) {
      j <- inv_find_col(df, inv_alias[[id]], exclude = used)
      val <- if (is.na(j)) NA else inv_as_num(df[[j]][k])
      if (is.na(val)) next                       # empty cells keep the current value
      used <- c(used, j); found <- c(found, id); extra <- ""
      if (id == "I" && val > 1) { val <- val / 100; extra <- " (read as %)" }
      if (id == "wd") wd <- val
      if (id %in% c("d", "tau")) {
        u <- inv_unit_from_text(orig[j])
        box <- if (id == "d") "_dunit" else "_lunit"
        if (!is.na(u)) {
          updateSelectInput(session, paste0(p, box), selected = u)
          extra <- paste0(" (per ", u, ")")
          if (id == "d") dunit <- u
        } else {
          notes <- c(notes, paste0("The column '", orig[j], "' has no time unit: check the unit box next to ",
                                   inv_field_label[[id]], "."))
        }
      }
      if (id == "P") {
        u <- inv_unit_from_text(orig[j])
        if (!is.na(u) && !is.null(dunit) && u != dunit) {
          val <- val * inv_per_year(u, wd) / inv_per_year(dunit, wd)
          extra <- paste0(" (converted from per ", u, " to per ", dunit, ")")
        }
      }
      updateNumericInput(session, paste0(p, "_", id), value = val)
      done[[length(done) + 1]] <- tags$li(paste0(inv_field_label[[id]], " = ", inv_fmt(val),
                                                 "  ← '", orig[j], "'", extra))
    }
    if ("I" %in% found && ("c" %in% found || !"c" %in% map || !"h" %in% found))
      updateRadioButtons(session, paste0(p, "_hmode"), selected = "ic")
    else if ("h" %in% found)
      updateRadioButtons(session, paste0(p, "_hmode"), selected = "h")
    miss <- setdiff(map, found)
    if ("h" %in% found) miss <- setdiff(miss, c("I", "c"))
    if ("I" %in% found) miss <- setdiff(miss, "h")
    sheet <- attr(df, "sheet")
    info(div(class = "alert alert-info", style = "padding: 8px 12px; font-size: 13px;",
      if (!is.null(sheet)) div(strong("Sheet used: "), sheet),
      if (length(done)) tagList(strong("Read from the file:"), tags$ul(done))
      else strong("No known column names were found in the file."),
      if (length(miss)) div(strong("Not in the file (current value kept): "),
                            paste(inv_field_label[miss], collapse = ", ")),
      if (length(notes)) tags$ul(style = "color: #8a6d3b;", lapply(notes, tags$li))))
  }, ignoreInit = TRUE)
}

inv_abc_alias <- list(
  item = inv_item_alias,
  d = c("annualdemand", "demand", "annualusage", "usage", "yearlydemand", "annualunits",
        "unitsperyear", "demandperyear", "d", "quantity", "qty", "units"),
  c = c("unitcost", "costperunit", "unitprice", "priceperunit", "cost", "price", "itemcost", "c",
        "unitvalue", "value")
)
inv_qd_alias <- list(
  from  = c("from", "fromquantity", "minquantity", "minimumquantity", "min", "minqty", "lowerbound",
            "lower", "quantity", "qty", "orderquantity", "quantityrange", "range", "breakpoint",
            "break", "q", "orderrange"),
  price = c("price", "unitprice", "priceperunit", "discountprice", "unitcost", "costperunit", "cost", "c")
)
inv_nv_alias <- list(
  d = c("demand", "d", "sales", "dailysales", "unitssold", "sold", "x", "quantity", "qty", "units",
        "observeddemand"),
  p = c("probability", "prob", "p", "px", "pd", "frequency", "freq", "relativefrequency", "count",
        "numberofdays", "numberofweeks", "numberofperiods", "occurrences", "observations", "times",
        "days", "weeks", "periods")
)

# Start of a quantity range: "0-499" -> 0, "1,000+" -> 1000, "less than 500" -> 0
inv_range_start <- function(x) {
  v <- inv_as_num(x)
  x <- as.character(x)
  bad <- is.na(v) & !is.na(x) & x != ""
  v[bad] <- vapply(x[bad], function(s) {
    if (grepl("less|under|below|up ?to|^\\s*<", s, ignore.case = TRUE)) return(0)
    m <- regmatches(s, regexpr("[0-9][0-9.,]*", s))
    if (!length(m)) NA_real_ else inv_as_num(sub("[.,]$", "", m))
  }, numeric(1))
  v
}

# A time span (in years) in the easiest unit: the chosen unit if >= 1, else smaller
inv_nice_time <- function(T, unit, wd) {
  units <- c("year", "month", "week", "day")
  for (u in units[match(unit, units):4]) {
    v <- T * inv_per_year(u, wd)
    if (v >= 1 || u == "day")
      return(paste(inv_fmt(v, 1), if (u == "day") "working days" else paste0(u, "s")))
  }
}

# Demand table for the newsvendor: Demand + Probability (or frequency) columns,
# or a single list of observed demands (their relative frequencies are used)
inv_nv_standardize <- function(df) {
  if (is.null(df) || nrow(df) == 0) return("The demand table could not be read.")
  numcols <- which(vapply(df, function(v) any(!is.na(inv_as_num(v))), logical(1)))
  jd <- inv_find_col(df, inv_nv_alias$d)
  if (is.na(jd)) jd <- numcols[1]
  if (is.na(jd)) return("No numeric demand values were found in the demand table.")
  jp <- inv_find_col(df, inv_nv_alias$p, exclude = jd)
  d <- inv_as_num(df[[jd]])
  if (is.na(jp)) {
    others <- setdiff(numcols, jd)
    if (length(others) == 1 && !anyDuplicated(d[!is.na(d)])) jp <- others
  }
  if (is.na(jp)) {                         # list of observed demands
    d <- d[!is.na(d)]
    if (!length(d)) return("No numeric demand values were found in the demand table.")
    tab <- table(d)
    out <- data.frame(Demand = as.numeric(names(tab)), Probability = as.numeric(tab))
    attr(out, "history") <- length(d)
    return(out)
  }
  p <- inv_as_num(df[[jp]])
  keep <- !(is.na(d) & is.na(p))
  data.frame(Demand = d[keep], Probability = p[keep])
}

# Sample item files (also show the expected column names)
inv_sample_items <- data.frame(
  Item = c("P-100", "P-200", "P-300"),
  Demand = c(200, 1000, 35),
  OrderCost = c(100, 500, 60),
  HoldingCost = c(NA, 3, NA),
  InterestRate = c(0.25, NA, 0.20),
  UnitCost = c(10, 12, 45),
  LeadTime = c(2, 1, 6),
  ProductionRate = c(800, 4000, 120),
  SafetyStock = c(0, 50, 10),
  stringsAsFactors = FALSE
)

inv_sample_news <- data.frame(
  Item = c("Newspaper", "Christmas tree"),
  UnitCost = c(0.25, 15), Price = c(0.75, 40), Salvage = c(0.10, 2), Penalty = c(0, 5),
  Mean = c(11.73, 300), SD = c(4.74, 60), StartingInventory = c(0, 40),
  stringsAsFactors = FALSE
)


# ---------------------------------------------------------------------
# 2) CALCULATIONS (independent of the screen)
# ---------------------------------------------------------------------

# ---- ABC analysis ------------------------------------------------------
# An item is A while the cumulative % (including the item) <= limit A,
# B while it is <= limit B, otherwise C. The first item is always A.
inv_abc <- function(item, demand, cost, limA = 80, limB = 95) {
  vol <- demand * cost
  o <- order(vol, decreasing = TRUE)
  tot <- sum(vol)
  cum <- 100 * cumsum(vol[o]) / tot
  cls <- ifelse(cum <= limA + 1e-9, "A", ifelse(cum <= limB + 1e-9, "B", "C"))
  cls[1] <- "A"
  data.frame(
    Rank = seq_along(o),
    Item = as.character(item[o]),
    `Annual demand` = demand[o],
    `Unit cost` = cost[o],
    `Annual $ volume` = vol[o],
    `% of $ volume` = 100 * vol[o] / tot,
    `Cumulative % of $ volume` = cum,
    `Cumulative % of items` = 100 * seq_along(o) / length(o),
    Class = cls,
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

inv_abc_summary <- function(tab) {
  rows <- lapply(c("A", "B", "C"), function(k) {
    s <- tab[tab$Class == k, ]
    data.frame(Class = k, `Number of items` = nrow(s),
               `% of items` = 100 * nrow(s) / nrow(tab),
               `Annual $ volume` = sum(s$`Annual $ volume`),
               `% of $ volume` = 100 * sum(s$`Annual $ volume`) / sum(tab$`Annual $ volume`),
               check.names = FALSE)
  })
  do.call(rbind, rows)
}

# ---- Reorder point (lead time may be longer than the cycle) -------------
# lambda per year, tau and T in years. Returns on-hand reorder point R,
# the number n of orders already on the way, and lambda*tau + SS.
inv_reorder <- function(lambda, tau, Q, ss = 0) {
  T <- Q / lambda
  n <- floor(tau / T + 1e-9)
  list(T = T, n = n, R = lambda * tau - n * Q + ss, RIP = lambda * tau + ss)
}

# ---- EOQ ---------------------------------------------------------------
inv_eoq_policy <- function(Q, lambda, K, h, tau, ss) {
  ro <- inv_reorder(lambda, tau, Q, ss)
  list(Q = Q, N = lambda / Q, T = ro$T, n = ro$n, R = ro$R, RIP = ro$RIP, ss = ss,
       order = K * lambda / Q, hold = h * (Q / 2 + ss),
       total = K * lambda / Q + h * (Q / 2 + ss))
}

inv_eoq <- function(lambda, K, h, tau, ss = 0) {
  Qs <- sqrt(2 * K * lambda / h)
  ex <- inv_eoq_policy(Qs, lambda, K, h, tau, ss)
  ro <- inv_eoq_policy(inv_up(Qs), lambda, K, h, tau, inv_up(ss))
  ro$R <- inv_up(ro$R)
  ro$RIP <- inv_up(ro$RIP)
  list(exact = ex, round = ro)
}

# ---- EPQ (production lot size) ------------------------------------------
inv_epq_policy <- function(Q, lambda, P, K, h, tau) {
  T <- Q / lambda; T1 <- Q / P; T2 <- T - T1
  H <- Q * (1 - lambda / P)
  # When to start the next run: tau before the stock reaches zero.
  n <- floor(tau / T + 1e-9)
  r <- tau - n * T                      # part of tau inside one cycle
  if (r <= T2 + 1e-12) {                # falls into the downtime: stock is decreasing
    R <- lambda * r; rising <- FALSE
  } else {                              # falls into the uptime: stock is increasing
    R <- (P - lambda) * (T - r); rising <- TRUE
  }
  list(Q = Q, N = lambda / Q, T = T, T1 = T1, T2 = T2, H = H, n = n, R = R, rising = rising,
       setup = K * lambda / Q, hold = h * H / 2, total = K * lambda / Q + h * H / 2)
}

inv_epq <- function(lambda, P, K, h, tau) {
  hp <- h * (1 - lambda / P)
  Qs <- sqrt(2 * K * lambda / hp)
  ex <- inv_epq_policy(Qs, lambda, P, K, h, tau)
  ro <- inv_epq_policy(inv_up(Qs), lambda, P, K, h, tau)
  ro$R <- inv_up(ro$R)
  list(exact = ex, round = ro, hp = hp)
}

# ---- All-units quantity discount ---------------------------------------
inv_qd_cost <- function(Q, lambda, K, c, h) lambda * c + K * lambda / Q + h * Q / 2

inv_qd <- function(lambda, K, from, price, hmode, h = NA, I = NA) {
  n <- length(from)
  upper <- c(from[-1], Inf)
  hj <- if (hmode == "h") rep(h, n) else I * price
  eoq <- sqrt(2 * K * lambda / hj)
  real <- eoq >= from & eoq < upper
  cand <- ifelse(real, eoq, ifelse(eoq < from, from, NA))
  cand_r <- ifelse(is.na(cand), NA, pmax(inv_up(cand), inv_up(from)))
  # the rounded quantity must stay inside the price range
  over <- !is.na(cand_r) & is.finite(upper) & cand_r >= upper
  cand_r[over] <- inv_up(upper[over]) - 1
  tot_ex <- ifelse(is.na(cand), NA, inv_qd_cost(cand, lambda, K, price, hj))
  tot_r  <- ifelse(is.na(cand_r), NA, inv_qd_cost(cand_r, lambda, K, price, hj))
  best <- which.min(tot_r)
  range <- ifelse(is.finite(upper),
                  paste0(inv_fmt(from), " ≤ Q < ", inv_fmt(upper)),
                  paste0("Q ≥ ", inv_fmt(from)))
  status <- ifelse(real, "Yes",
                   ifelse(eoq < from, "No - below range, use break point",
                          "No - above range, not a candidate"))
  tab <- data.frame(
    `Price range` = range,
    `Unit price` = price,
    `Holding cost h` = hj,
    EOQ = eoq,
    Realizable = status,
    `Candidate Q (exact)` = cand,
    `Candidate Q (rounded up)` = cand_r,
    `Annual purchase cost` = ifelse(is.na(cand_r), NA, lambda * price),
    `Annual ordering cost` = ifelse(is.na(cand_r), NA, K * lambda / cand_r),
    `Annual holding cost` = ifelse(is.na(cand_r), NA, hj * cand_r / 2),
    `Total annual cost (exact Q)` = tot_ex,
    `Total annual cost (rounded Q)` = tot_r,
    Best = ifelse(seq_len(n) == best, "<< BEST", ""),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  list(table = tab, best = best, Q = cand_r[best], price = price[best], h = hj[best],
       total = tot_r[best], hj = hj, eoq = eoq, cand_r = cand_r, upper = upper)
}

# ---- Newsvendor ----------------------------------------------------------
inv_nv_normal_cost <- function(Q, mu, sd, co, cu) {
  z <- (Q - mu) / sd
  L <- dnorm(z) - z * (1 - pnorm(z))           # standard loss function
  short <- sd * L                               # E(D - Q)+
  over <- Q - mu + short                        # E(Q - D)+
  list(over = over, short = short, cost = co * over + cu * short, F = pnorm(z))
}

inv_nv_discrete_cost <- function(Q, d, p, co, cu) {
  over <- sum(pmax(Q - d, 0) * p)
  short <- sum(pmax(d - Q, 0) * p)
  list(over = over, short = short, cost = co * over + cu * short, F = sum(p[d <= Q + 1e-9]))
}

# Sorts the discrete distribution, joins equal demands, makes sum(p) = 1
inv_nv_dist <- function(d, p) {
  agg <- tapply(p, d, sum)
  d <- as.numeric(names(agg)); p <- as.numeric(agg) / sum(agg)
  data.frame(Demand = d, Probability = p, `Cumulative F(d)` = cumsum(p), check.names = FALSE)
}


# ---------------------------------------------------------------------
# 3) SAMPLE DATA
# ---------------------------------------------------------------------
inv_abc_sample_text <- paste(
  "Item, Annual demand, Unit cost",
  "A-101, 1200, 45.00", "A-102, 300, 250.00", "A-103, 5000, 1.20", "A-104, 800, 18.50",
  "A-105, 150, 600.00", "A-106, 2500, 3.75", "A-107, 60, 95.00", "A-108, 4000, 0.80",
  "A-109, 900, 12.00", "A-110, 350, 30.00", "A-111, 7000, 0.35", "A-112, 120, 22.00",
  "A-113, 2000, 9.50", "A-114, 40, 410.00", "A-115, 600, 4.20",
  sep = "\n")

inv_nv_dist_text <- paste(
  "Demand, Probability",
  "10, 0.05", "11, 0.10", "12, 0.15", "13, 0.20", "14, 0.20", "15, 0.15", "16, 0.10", "17, 0.05",
  sep = "\n")


# ---------------------------------------------------------------------
# 4) SCREEN (UI)
# ---------------------------------------------------------------------
inventory_planning_ui <- function(id) {
  ns <- NS(id)
  tagList(
  h2("Inventory Planning"),
  p("Enter the item data. Each tab answers: how much to order, when to order, and what the policy costs."),
  tabsetPanel(
    # ---- 1) ABC analysis ----
    tabPanel("ABC analysis",
      sidebarLayout(
        sidebarPanel(
          radioButtons(ns("abc_src"), "Item list",
                       choices = c("Type or paste the list (sample is loaded)" = "text",
                                   "Upload a file (.csv / .xlsx)" = "file")),
          conditionalPanel(
            condition = "input.abc_src == 'text'", ns = ns,
            textAreaInput(ns("abc_text"), "Item code, Annual demand, Unit cost",
                          inv_abc_sample_text, rows = 10)
          ),
          conditionalPanel(
            condition = "input.abc_src == 'file'", ns = ns,
            fileInput(ns("abc_file"), NULL, accept = c(".csv", ".txt", ".xlsx", ".xls")),
            inv_sheet_ui(ns, "abc_sheet"),
            downloadLink(ns("abc_sample"), "Download the sample item list")
          ),
          selectInput(ns("abc_col_item"), "Item code column", choices = NULL),
          selectInput(ns("abc_col_d"), "Annual demand column", choices = NULL),
          selectInput(ns("abc_col_c"), "Unit cost column", choices = NULL),
          hr(),
          h4("Class limits (cumulative % of $ volume)"),
          fluidRow(
            column(6, numericInput(ns("abc_A"), "A up to (%)", 80, min = 1, max = 100)),
            column(6, numericInput(ns("abc_B"), "B up to (%)", 95, min = 1, max = 100))
          ),
          helpText("Annual $ volume = annual demand × unit cost. Items are sorted from the largest",
                   "volume. An item is A while the cumulative % is at most the A limit, B while it is",
                   "at most the B limit, and C after that (the first item is always A).")
        ),
        mainPanel(
          uiOutput(ns("abc_warn")),
          uiOutput(ns("abc_note")),
          uiOutput(ns("abc_summary")),
          h4("Classes"),
          tableOutput(ns("abc_class")),
          plotOutput(ns("abc_plot"), height = "420px"),
          h4("ABC table"),
          inv_download_ui(ns, "abc_dl"),
          tableOutput(ns("abc_table"))
        )
      )
    ),

    # ---- 2) EOQ and reorder point ----
    tabPanel("EOQ & reorder point",
      sidebarLayout(
        sidebarPanel(
          inv_loader_ui(ns, "eoq", "Columns: Item, Demand, OrderCost, HoldingCost or InterestRate + UnitCost, LeadTime, SafetyStock."),
          hr(),
          inv_rate_ui(ns, "eoq", "Demand rate (λ)", 200, "week"),
          numericInput(ns("eoq_K"), "K = ordering cost ($ per order)", 100, min = 0),
          inv_holding_ui(ns, "eoq"),
          inv_lead_ui(ns, "eoq", 2, "week"),
          numericInput(ns("eoq_ss"), "Safety stock (units, optional)", 0, min = 0),
          helpText("Q* = √(2Kλ / h),  T = Q / λ,  R = λτ (+ safety stock).",
                   "If τ > T, n = floor(τ / T) orders are on the way and R = λτ − nQ.")
        ),
        mainPanel(
          uiOutput(ns("eoq_warn")),
          uiOutput(ns("eoq_summary")),
          uiOutput(ns("eoq_note")),
          h4("Results"),
          tableOutput(ns("eoq_table")),
          inv_download_ui(ns, "eoq_dl"),
          plotOutput(ns("eoq_plot"), height = "400px")
        )
      )
    ),

    # ---- 3) Production lot size (EPQ) ----
    tabPanel("Production lot size (EPQ)",
      sidebarLayout(
        sidebarPanel(
          inv_loader_ui(ns, "epq", "Columns: Item, Demand, ProductionRate, OrderCost (setup cost), HoldingCost or InterestRate + UnitCost, LeadTime."),
          hr(),
          inv_rate_ui(ns, "epq", "Demand rate (λ)", 1000, "month"),
          numericInput(ns("epq_P"), "Production rate (P, same time unit as demand)", 4000, min = 0),
          numericInput(ns("epq_K"), "K = setup cost ($ per production run)", 500, min = 0),
          inv_holding_ui(ns, "epq", h = 3, I = 0.25, c = 12),
          inv_lead_ui(ns, "epq", 0, "day"),
          helpText("h' = h(1 − λ/P),  Q* = √(2Kλ / h'),  uptime T1 = Q/P,",
                   "downtime T2 = Q/λ − Q/P,  maximum inventory H = Q(1 − λ/P).",
                   "Lead time = setup lead time before a production run (0 = start when the stock is zero).")
        ),
        mainPanel(
          uiOutput(ns("epq_warn")),
          uiOutput(ns("epq_summary")),
          h4("Results"),
          tableOutput(ns("epq_table")),
          inv_download_ui(ns, "epq_dl"),
          plotOutput(ns("epq_plot"), height = "400px")
        )
      )
    ),

    # ---- 4) All-units quantity discount ----
    tabPanel("Quantity discount",
      sidebarLayout(
        sidebarPanel(
          inv_loader_ui(ns, "qd", "Columns: Item, Demand, OrderCost, HoldingCost or InterestRate, LeadTime."),
          hr(),
          inv_rate_ui(ns, "qd", "Demand rate (λ)", 600, "year"),
          numericInput(ns("qd_K"), "K = ordering cost ($ per order)", 8, min = 0),
          radioButtons(ns("qd_hmode"), "Holding cost",
                       choices = c("Enter h directly" = "h", "Enter as I × c (c = price of the range)" = "ic"),
                       selected = "ic"),
          conditionalPanel(
            condition = "input.qd_hmode == 'h'", ns = ns,
            numericInput(ns("qd_h"), "h = holding cost ($ per unit per year)", 0.06, min = 0)
          ),
          conditionalPanel(
            condition = "input.qd_hmode == 'ic'", ns = ns,
            numericInput(ns("qd_I"), "I = annual interest rate (0.20 = 20%)", 0.20, min = 0, step = 0.01)
          ),
          inv_lead_ui(ns, "qd", 1, "month"),
          hr(),
          h4("Price breaks (all-units)"),
          uiOutput(ns("qd_rows_ui")),
          actionButton(ns("qd_add"), "Add range", icon = icon("plus")),
          actionButton(ns("qd_del"), "Remove last range", icon = icon("minus")),
          br(), br(),
          fileInput(ns("qd_bfile"), "Or upload the price breaks (.csv / .xlsx: From, Price)",
                    accept = c(".csv", ".txt", ".xlsx", ".xls")),
          inv_sheet_ui(ns, "qd_bsheet"),
          helpText("Each row: the smallest order quantity of the range and its unit price.",
                   "The quantities must increase from row to row.")
        ),
        mainPanel(
          uiOutput(ns("qd_warn")),
          uiOutput(ns("qd_summary")),
          uiOutput(ns("qd_note")),
          h4("Candidate order quantities"),
          tableOutput(ns("qd_table")),
          inv_download_ui(ns, "qd_dl"),
          plotOutput(ns("qd_plot"), height = "420px")
        )
      )
    ),

    # ---- 5) Newsvendor ----
    tabPanel("Newsvendor (single period)",
      sidebarLayout(
        sidebarPanel(
          inv_loader_ui(ns, "nv", "Columns: Item, UnitCost, Price, Salvage, Penalty, Mean, SD, StartingInventory."),
          hr(),
          fluidRow(
            column(6, numericInput(ns("nv_c"), "Unit cost c ($)", 0.25, min = 0)),
            column(6, numericInput(ns("nv_price"), "Selling price p ($)", 0.75, min = 0))
          ),
          fluidRow(
            column(6, numericInput(ns("nv_v"), "Salvage value v ($)", 0.10, min = 0)),
            column(6, numericInput(ns("nv_B"), "Penalty for a lost customer B ($, optional)", 0, min = 0))
          ),
          radioButtons(ns("nv_dist"), "Demand distribution",
                       choices = c("Normal" = "normal", "Discrete table" = "discrete"), inline = TRUE),
          conditionalPanel(
            condition = "input.nv_dist == 'normal'", ns = ns,
            fluidRow(
              column(6, numericInput(ns("nv_mu"), "Mean (μ)", 11.73, min = 0)),
              column(6, numericInput(ns("nv_sd"), "Standard deviation (σ)", 4.74, min = 0))
            )
          ),
          conditionalPanel(
            condition = "input.nv_dist == 'discrete'", ns = ns,
            radioButtons(ns("nv_dsrc"), NULL,
                         choices = c("Type the table" = "text", "Upload a file (.csv / .xlsx)" = "file"),
                         inline = TRUE),
            conditionalPanel(
              condition = "input.nv_dsrc == 'text'", ns = ns,
              textAreaInput(ns("nv_dtext"), "Demand, Probability (or frequency)", inv_nv_dist_text, rows = 9)
            ),
            conditionalPanel(
              condition = "input.nv_dsrc == 'file'", ns = ns,
              fileInput(ns("nv_dfile"), NULL, accept = c(".csv", ".txt", ".xlsx", ".xls")),
              inv_sheet_ui(ns, "nv_dsheet"),
              helpText("Demand + probability (or frequency) columns, or one column with a list of",
                       "observed demands (their relative frequencies are used).")
            )
          ),
          numericInput(ns("nv_u"), "Starting inventory u (units)", 0, min = 0),
          helpText("cₒ = c − v (cost of one unit too many), cᵤ = p − c + B (cost of one unit too few).",
                   "Critical ratio = cᵤ / (cᵤ + cₒ); Q* is the smallest quantity with F(Q*) ≥ critical ratio.")
        ),
        mainPanel(
          uiOutput(ns("nv_warn")),
          uiOutput(ns("nv_summary")),
          uiOutput(ns("nv_note")),
          h4("Results"),
          tableOutput(ns("nv_table")),
          inv_download_ui(ns, "nv_dl"),
          plotOutput(ns("nv_plot"), height = "380px"),
          conditionalPanel(
            condition = "input.nv_dist == 'discrete'", ns = ns,
            h4("Demand distribution"),
            tableOutput(ns("nv_dtable"))
          )
        )
      )
    )
  )
  )
}


# ---------------------------------------------------------------------
# 5) CALCULATIONS ON THE SCREEN (SERVER)
# ---------------------------------------------------------------------
inventory_planning_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # =================================================================
    # ABC analysis
    # =================================================================
    abc_data <- reactive({
      if (input$abc_src == "text") {
        df <- tryCatch(inv_parse_text(input$abc_text, inv_abc_alias), error = function(e) NULL)
      } else {
        f <- input$abc_file
        validate(need(!is.null(f), "Upload an item list (item code, annual demand, unit cost)."))
        df <- tryCatch(inv_read_file(f$datapath, f$name, want = inv_abc_alias, sheet = input$abc_sheet,
                                     hint = "abc|pareto|item"), error = function(e) NULL)
      }
      validate(need(!is.null(df) && nrow(df) > 0 && ncol(df) >= 2,
                    "The item list could not be read. It needs a header line and the columns item code, annual demand and unit cost."))
      df
    })
    inv_sheet_server(input, session, "abc_file", "abc_sheet")

    observeEvent(abc_data(), {
      df <- abc_data(); nm <- names(df)
      used <- integer(0)
      pick <- function(aliases, numeric_only) {
        j <- inv_find_col(df, aliases, exclude = used)
        if (is.na(j)) {                      # first free (numeric) column
          free <- setdiff(seq_along(nm), used)
          if (numeric_only) free <- free[vapply(df[free], is.numeric, logical(1))]
          j <- if (length(free)) free[1] else setdiff(seq_along(nm), used)[1]
        }
        used <<- c(used, j)
        nm[j]
      }
      it <- pick(inv_item_alias, FALSE); dd <- pick(inv_abc_alias$d, TRUE); cc <- pick(inv_abc_alias$c, TRUE)
      updateSelectInput(session, "abc_col_item", choices = nm, selected = it)
      updateSelectInput(session, "abc_col_d", choices = nm, selected = dd)
      updateSelectInput(session, "abc_col_c", choices = nm, selected = cc)
    })

    output$abc_sample <- downloadHandler(
      filename = function() "sample_abc_items.csv",
      content = function(file) write.csv(inv_parse_text(inv_abc_sample_text), file, row.names = FALSE)
    )

    # Rows without demand and cost and "Total" rows are left out (with a note)
    abc_clean <- reactive({
      df <- abc_data()
      req(input$abc_col_item %in% names(df), input$abc_col_d %in% names(df), input$abc_col_c %in% names(df))
      item <- as.character(df[[input$abc_col_item]])
      d <- inv_as_num(df[[input$abc_col_d]]); cst <- inv_as_num(df[[input$abc_col_c]])
      total <- grepl("^\\s*(grand\\s*)?(total|sum|toplam)\\b", item, ignore.case = TRUE)
      empty <- is.na(d) & is.na(cst)
      notes <- NULL
      if (any(total)) notes <- c(notes, paste0("Total row(s) left out: ", paste(item[total], collapse = ", "), "."))
      if (any(empty & !total)) notes <- c(notes, paste0(sum(empty & !total), " row(s) without demand and unit cost were left out."))
      if (!is.null(attr(df, "sheet"))) notes <- c(notes, paste0("Sheet used: ", attr(df, "sheet"), "."))
      keep <- !total & !empty
      item[is.na(item) | item == ""] <- paste("Row", which(is.na(item) | item == ""))
      list(item = item[keep], d = d[keep], cst = cst[keep], notes = notes)
    })
    output$abc_note <- renderUI(inv_note_box(abc_clean()$notes))

    abc_msgs <- reactive({
      cl <- abc_clean()
      d <- cl$d; cst <- cl$cst; it <- cl$item
      validate(need(length(d) > 0, "The item list has no rows with data."))
      m <- c(inv_num_msg(input$abc_A, "Limit A"), inv_num_msg(input$abc_B, "Limit B"))
      if (is.null(m) && !(input$abc_A < input$abc_B && input$abc_B <= 100))
        m <- c(m, "The limits must satisfy 0 < A limit < B limit ≤ 100.")
      if (input$abc_col_d == input$abc_col_c) m <- c(m, "Demand and unit cost must be different columns.")
      if (any(is.na(d))) m <- c(m, paste0("Annual demand is missing or not a number for item(s) ",
                                          paste(it[is.na(d)], collapse = ", "), "."))
      if (any(is.na(cst))) m <- c(m, paste0("Unit cost is missing or not a number for item(s) ",
                                            paste(it[is.na(cst)], collapse = ", "), "."))
      if (any(d < 0, na.rm = TRUE)) m <- c(m, paste0("Annual demand is negative for item(s) ",
                                                     paste(it[which(d < 0)], collapse = ", "), "."))
      if (any(cst < 0, na.rm = TRUE)) m <- c(m, paste0("Unit cost is negative for item(s) ",
                                                       paste(it[which(cst < 0)], collapse = ", "), "."))
      if (is.null(m) && sum(d * cst) <= 0) m <- c(m, "The total $ volume is zero.")
      m
    })

    abc <- reactive({
      validate(need(length(abc_msgs()) == 0, inv_stop_msg))
      cl <- abc_clean()
      inv_abc(cl$item, cl$d, cl$cst, input$abc_A, input$abc_B)
    })

    output$abc_warn <- renderUI(inv_warning_box(abc_msgs()))
    output$abc_class <- renderTable(inv_fmt_df(inv_abc_summary(abc())))
    output$abc_table <- renderTable(inv_fmt_df(abc()))
    output$abc_summary <- renderUI({
      s <- inv_abc_summary(abc())
      inv_summary_box(paste0(
        "Class A has ", s$`Number of items`[1], " items (", inv_fmt(s$`% of items`[1], 1), "% of the items) with ",
        inv_fmt(s$`% of $ volume`[1], 1), "% of the $ volume; class B has ", s$`Number of items`[2],
        " items with ", inv_fmt(s$`% of $ volume`[2], 1), "% and class C has ", s$`Number of items`[3],
        " items with ", inv_fmt(s$`% of $ volume`[3], 1), "% - control the A items most closely."))
    })
    output$abc_plot <- renderPlot({
      tab <- abc()
      cols <- c(A = "#2F6FB0", B = "#F2A541", C = "#9AA5B1")[tab$Class]
      op <- par(mar = c(7, 5, 3, 5)); on.exit(par(op))
      names_ <- if (nrow(tab) <= 40) tab$Item else rep("", nrow(tab))
      bp <- barplot(tab$`Annual $ volume`, col = cols, border = NA, names.arg = names_, las = 2,
                    ylim = c(0, max(tab$`Annual $ volume`) * 1.1), ylab = "Annual $ volume",
                    main = "Pareto chart of the annual $ volume", cex.names = 0.8)
      par(new = TRUE)
      plot(bp, tab$`Cumulative % of $ volume`, type = "b", pch = 19, col = "#B4501E",
           xlim = par("usr")[1:2], xaxs = "i", ylim = c(0, 105), yaxs = "i",
           axes = FALSE, xlab = "", ylab = "")
      axis(4, at = seq(0, 100, 20), labels = paste0(seq(0, 100, 20), "%"))
      mtext("Cumulative %", side = 4, line = 3)
      abline(h = c(input$abc_A, input$abc_B), lty = 2, col = "grey40")
      legend("right", c("Class A", "Class B", "Class C", "Cumulative %"),
             fill = c("#2F6FB0", "#F2A541", "#9AA5B1", NA), border = NA,
             col = c(NA, NA, NA, "#B4501E"), lty = c(NA, NA, NA, 1), pch = c(NA, NA, NA, 19), bty = "n")
    })
    inv_download_server(output, "abc_dl", function() abc(), "abc_analysis")

    # =================================================================
    # EOQ and reorder point
    # =================================================================
    inv_loader_server(input, output, session, "eoq", c("wd", "d", "K", "I", "h", "c", "tau", "ss"), inv_sample_items,
                      hint = "eoq|reorder|order")

    eoq_msgs <- reactive({
      c(inv_num_msg(input$eoq_d, "Demand rate (λ)"),
        inv_num_msg(input$eoq_K, "Ordering cost K"),
        inv_holding_msgs(input, "eoq"),
        inv_num_msg(input$eoq_tau, "Lead time (τ)", positive = FALSE),
        inv_num_msg(input$eoq_wd, "Working days per year"),
        inv_num_msg(input$eoq_ss, "Safety stock", positive = FALSE))
    })

    eoq <- reactive({
      validate(need(length(eoq_msgs()) == 0, inv_stop_msg))
      per <- inv_per_year(input$eoq_dunit, input$eoq_wd)
      lambda <- input$eoq_d * per
      tau <- input$eoq_tau / inv_per_year(input$eoq_lunit, input$eoq_wd)
      h <- inv_holding_value(input, "eoq")
      r <- inv_eoq(lambda, input$eoq_K, h, tau, input$eoq_ss)
      c_ <- if (identical(input$eoq_hmode, "ic")) input$eoq_c else NA
      list(r = r, lambda = lambda, tau = tau, h = h, per = per, unit = input$eoq_dunit,
           wd = input$eoq_wd, c = c_)
    })

    eoq_tab <- reactive({
      e <- eoq(); ex <- e$r$exact; ro <- e$r$round; u <- e$unit
      tab <- data.frame(
        Measure = c("Demand per year (λ)", "Holding cost per unit per year (h)",
                    "Order quantity Q", "Orders per year (λ / Q)",
                    paste0("Time between orders T (", u, "s)"), "Time between orders T (working days)",
                    paste0("Lead time τ (", u, "s)"), "Orders already on the way when ordering",
                    "Safety stock", "Reorder point R (stock on hand)",
                    "Reorder point on inventory position (λτ + SS)",
                    "Annual ordering cost (Kλ / Q)", "Annual holding cost h(Q/2 + SS)",
                    "Annual total cost (ordering + holding)"),
        `Exact optimum` = c(e$lambda, e$h, ex$Q, ex$N, ex$T * e$per, ex$T * e$wd, e$tau * e$per,
                            ex$n, ex$ss, ex$R, ex$RIP, ex$order, ex$hold, ex$total),
        `Rounded policy (used)` = c(e$lambda, e$h, ro$Q, ro$N, ro$T * e$per, ro$T * e$wd, e$tau * e$per,
                                    ro$n, ro$ss, ro$R, ro$RIP, ro$order, ro$hold, ro$total),
        check.names = FALSE, stringsAsFactors = FALSE)
      if (!is.na(e$c)) {
        tab <- rbind(tab, data.frame(
          Measure = c("Annual purchase cost (λc)", "Annual total cost incl. purchase"),
          `Exact optimum` = c(e$lambda * e$c, ex$total + e$lambda * e$c),
          `Rounded policy (used)` = c(e$lambda * e$c, ro$total + e$lambda * e$c),
          check.names = FALSE))
      }
      tab
    })

    output$eoq_warn <- renderUI(inv_warning_box(eoq_msgs()))
    output$eoq_table <- renderTable(inv_fmt_df(eoq_tab()))
    output$eoq_summary <- renderUI({
      e <- eoq(); ro <- e$r$round
      txt <- paste0("Order ", inv_fmt(ro$Q), " units when the stock on hand falls to ", inv_fmt(ro$R), " units")
      if (ro$n > 0) txt <- paste0(txt, " (", ro$n, if (ro$n == 1) " order is" else " orders are",
                                  " already on the way at that moment)")
      inv_summary_box(paste0(txt, "; this happens about every ", inv_nice_time(ro$T, e$unit, e$wd),
                             ", and the policy costs $", inv_fmt(ro$total), " per year."))
    })
    output$eoq_note <- renderUI({
      e <- eoq(); ex <- e$r$exact; ro <- e$r$round
      notes <- paste0("Q* = ", inv_fmt(ex$Q), " is rounded up to ", inv_fmt(ro$Q),
                      "; the annual cost changes from $", inv_fmt(ex$total), " to $", inv_fmt(ro$total),
                      " (+", formatC(100 * (ro$total / ex$total - 1), format = "f", digits = 3), "%).")
      if (ro$n > 0)
        notes <- c(notes, paste0("The lead time (", inv_fmt(e$tau * e$per), " ", e$unit,
                                 "s) is longer than the cycle time (", inv_fmt(ro$T * e$per), " ", e$unit,
                                 "s): ", ro$n, " order(s) of ", inv_fmt(ro$Q), " units are already on the way, so R = λτ − ",
                                 ro$n, " × Q = ", inv_fmt(ro$R), " (inventory position ", inv_fmt(ro$RIP), ")."))
      inv_note_box(notes)
    })
    output$eoq_plot <- renderPlot({
      e <- eoq(); ro <- e$r$round
      Q <- ro$Q; ss <- ro$ss; T <- ro$T; tau <- e$tau; lambda <- e$lambda; per <- e$per
      ncyc <- max(4, ceiling(tau / T) + 3)
      t <- as.vector(rbind((0:(ncyc - 1)) * T, (1:ncyc) * T))
      y <- rep(c(ss + Q, ss), ncyc)
      plot(t * per, y, type = "l", lwd = 2, col = "#2F6FB0", ylim = c(0, (ss + Q) * 1.25),
           xlab = paste0("Time (", e$unit, "s)"), ylab = "Inventory on hand (units)",
           main = "Inventory level over time (rounded policy)")
      segments(((1:(ncyc - 1)) * T) * per, ss, ((1:(ncyc - 1)) * T) * per, ss + Q, col = "#2F6FB0", lwd = 2)
      abline(h = ro$R, lty = 2, col = "#B4501E")
      if (ss > 0) abline(h = ss, lty = 3, col = "grey40")
      arrive <- (1:(ncyc - 1)) * T
      placed <- arrive - tau
      keep <- placed >= 0
      if (any(keep)) {
        lvl <- ss + Q - lambda * (placed[keep] %% T)
        points(placed[keep] * per, lvl, pch = 25, bg = "#B4501E", col = "#B4501E", cex = 1.3)
        hgt <- (ss + Q) * (1.05 + 0.06 * (seq_len(sum(keep)) %% 3))
        arrows(placed[keep] * per, hgt, arrive[keep] * per, hgt, length = 0.08, col = "grey45")
      }
      legend("topright", c("Inventory on hand", paste0("Reorder point R = ", inv_fmt(ro$R)),
                           "Order placed", "Lead time (order -> arrival)"),
             col = c("#2F6FB0", "#B4501E", "#B4501E", "grey45"), lty = c(1, 2, NA, 1),
             pch = c(NA, NA, 25, NA), pt.bg = "#B4501E", bty = "n", cex = 0.9)
    })
    inv_download_server(output, "eoq_dl", function() eoq_tab(), "eoq_policy")

    # =================================================================
    # Production lot size (EPQ)
    # =================================================================
    inv_loader_server(input, output, session, "epq", c("wd", "d", "P", "K", "I", "h", "c", "tau"), inv_sample_items,
                      hint = "epq|production|lot", key = "P")

    epq_msgs <- reactive({
      m <- c(inv_num_msg(input$epq_d, "Demand rate (λ)"),
             inv_num_msg(input$epq_P, "Production rate P"),
             inv_num_msg(input$epq_K, "Setup cost K"),
             inv_holding_msgs(input, "epq"),
             inv_num_msg(input$epq_tau, "Lead time (τ)", positive = FALSE),
             inv_num_msg(input$epq_wd, "Working days per year"))
      if (is.null(m) && input$epq_P <= input$epq_d)
        m <- c(m, paste0("Production rate P (", input$epq_P, ") must be larger than the demand rate λ (",
                         input$epq_d, "). With P ≤ λ the plant cannot build up any stock."))
      m
    })

    epq <- reactive({
      validate(need(length(epq_msgs()) == 0, inv_stop_msg))
      per <- inv_per_year(input$epq_dunit, input$epq_wd)
      lambda <- input$epq_d * per; P <- input$epq_P * per
      tau <- input$epq_tau / inv_per_year(input$epq_lunit, input$epq_wd)
      h <- inv_holding_value(input, "epq")
      list(r = inv_epq(lambda, P, input$epq_K, h, tau), lambda = lambda, P = P, tau = tau, h = h,
           per = per, unit = input$epq_dunit, wd = input$epq_wd)
    })

    epq_tab <- reactive({
      e <- epq(); ex <- e$r$exact; ro <- e$r$round; u <- e$unit
      data.frame(
        Measure = c("Demand per year (λ)", "Production per year (P)",
                    "Holding cost per unit per year (h)", "Modified holding cost h' = h(1 − λ/P)",
                    "Lot size Q", "Production runs per year (λ / Q)",
                    paste0("Cycle time T (", u, "s)"), paste0("Uptime T1 = Q/P (", u, "s)"),
                    paste0("Downtime T2 (", u, "s)"), "Cycle time T (working days)",
                    "Maximum inventory H = Q(1 − λ/P)",
                    "Stock level to start the next setup",
                    "Annual setup cost (Kλ / Q)", "Annual holding cost (hH / 2)", "Annual total cost"),
        `Exact optimum` = c(e$lambda, e$P, e$h, e$r$hp, ex$Q, ex$N, ex$T * e$per, ex$T1 * e$per,
                            ex$T2 * e$per, ex$T * e$wd, ex$H, ex$R, ex$setup, ex$hold, ex$total),
        `Rounded policy (used)` = c(e$lambda, e$P, e$h, e$r$hp, ro$Q, ro$N, ro$T * e$per, ro$T1 * e$per,
                                    ro$T2 * e$per, ro$T * e$wd, ro$H, ro$R, ro$setup, ro$hold, ro$total),
        check.names = FALSE, stringsAsFactors = FALSE)
    })

    output$epq_warn <- renderUI(inv_warning_box(epq_msgs()))
    output$epq_table <- renderTable(inv_fmt_df(epq_tab()))
    output$epq_summary <- renderUI({
      e <- epq(); ro <- e$r$round; u <- e$unit
      when <- if (e$tau == 0) "when the stock reaches zero"
              else if (ro$rising) paste0("when the stock rises to ", inv_fmt(ro$R), " units during the run before")
              else paste0("when the stock falls to ", inv_fmt(ro$R), " units")
      inv_summary_box(paste0(
        "Produce lots of ", inv_fmt(ro$Q), " units and start the next run ", when,
        "; a run lasts ", inv_nice_time(ro$T1, u, e$wd), ", the machine is idle for ",
        inv_nice_time(ro$T2, u, e$wd), ", a new run starts about every ", inv_nice_time(ro$T, u, e$wd),
        ", the stock peaks at ", inv_fmt(ro$H, 1), " units, and the policy costs $",
        inv_fmt(ro$total), " per year."))
    })
    output$epq_plot <- renderPlot({
      e <- epq(); ro <- e$r$round; per <- e$per
      ncyc <- 4
      k <- 0:(ncyc - 1)
      t <- as.vector(rbind(k * ro$T, k * ro$T + ro$T1, (k + 1) * ro$T))
      y <- rep(c(0, ro$H, 0), ncyc)
      plot(t * per, y, type = "l", lwd = 2, col = "#2F6FB0", ylim = c(0, ro$H * 1.25),
           xlab = paste0("Time (", e$unit, "s)"), ylab = "Inventory on hand (units)",
           main = "Inventory level over time (rounded policy)")
      polygon(c(0, ro$T1, ro$T1, 0) * per, c(0, 0, ro$H * 1.2, ro$H * 1.2), col = rgb(0.18, 0.44, 0.69, 0.08), border = NA)
      text(ro$T1 / 2 * per, ro$H * 1.15, "uptime T1", cex = 0.9)
      text((ro$T1 + ro$T2 / 2) * per, ro$H * 1.15, "downtime T2", cex = 0.9)
      abline(h = ro$H, lty = 3, col = "grey40")
      text(0, ro$H, paste0("H = ", inv_fmt(ro$H, 1)), pos = 3, cex = 0.85, adj = 0)
      if (e$tau > 0) abline(h = ro$R, lty = 2, col = "#B4501E")
      legend("topright", c("Inventory on hand", if (e$tau > 0) paste0("Start setup at ", inv_fmt(ro$R))),
             col = c("#2F6FB0", if (e$tau > 0) "#B4501E"), lty = c(1, if (e$tau > 0) 2), bty = "n")
    })
    inv_download_server(output, "epq_dl", function() epq_tab(), "epq_policy")

    # =================================================================
    # All-units quantity discount
    # =================================================================
    inv_loader_server(input, output, session, "qd", c("wd", "d", "K", "I", "h", "tau"), inv_sample_items,
                      hint = "discount|price")

    qd_rows <- reactiveVal(data.frame(From = c(0, 500, 1000), Price = c(0.30, 0.29, 0.28)))

    # current values of the editable table
    qd_current <- function() {
      df <- qd_rows()
      get <- function(name, i, old) {
        v <- input[[paste0(name, i)]]
        if (is.null(v)) old else if (length(v) == 0 || is.na(v)) NA_real_ else v
      }
      n <- nrow(df)
      data.frame(From  = vapply(seq_len(n), function(i) get("qd_from_", i, df$From[i]), numeric(1)),
                 Price = vapply(seq_len(n), function(i) get("qd_price_", i, df$Price[i]), numeric(1)))
    }

    output$qd_rows_ui <- renderUI({
      df <- qd_rows()
      tagList(
        fluidRow(column(6, strong("From quantity")), column(6, strong("Unit price ($)"))),
        lapply(seq_len(nrow(df)), function(i) {
          fluidRow(
            column(6, numericInput(ns(paste0("qd_from_", i)), NULL, df$From[i], min = 0)),
            column(6, numericInput(ns(paste0("qd_price_", i)), NULL, df$Price[i], min = 0, step = 0.01))
          )
        })
      )
    })

    observeEvent(input$qd_add, {
      df <- isolate(qd_current())
      last_from <- if (all(is.na(df$From))) 0 else max(df$From, na.rm = TRUE)
      last_price <- if (all(is.na(df$Price))) NA else df$Price[nrow(df)]
      qd_rows(rbind(df, data.frame(From = if (last_from == 0) 100 else last_from * 2, Price = last_price)))
    })
    observeEvent(input$qd_del, {
      df <- isolate(qd_current())
      if (nrow(df) > 1) qd_rows(df[-nrow(df), , drop = FALSE])
      else showNotification("At least one price range is needed.", type = "warning")
    })
    inv_sheet_server(input, session, "qd_bfile", "qd_bsheet")
    observeEvent(list(input$qd_bfile, input$qd_bsheet), {
      f <- input$qd_bfile
      req(f)
      df <- tryCatch(inv_read_file(f$datapath, f$name, want = inv_qd_alias, sheet = input$qd_bsheet,
                                   hint = "discount|price|break"), error = function(e) NULL)
      if (is.null(df) || nrow(df) == 0 || ncol(df) < 2) {
        showNotification("The price break file could not be read.", type = "error"); return()
      }
      jf <- inv_find_col(df, inv_qd_alias$from)
      jp <- inv_find_col(df, inv_qd_alias$price, exclude = if (is.na(jf)) integer(0) else jf)
      if (is.na(jf)) jf <- setdiff(seq_along(df), jp)[1]
      if (is.na(jp)) jp <- setdiff(seq_along(df), jf)[1]
      from <- inv_range_start(df[[jf]]); price <- inv_as_num(df[[jp]])
      keep <- !(is.na(from) & is.na(price))
      qd_rows(data.frame(From = from[keep], Price = price[keep]))
      sh <- attr(df, "sheet")
      showNotification(paste0(sum(keep), " price ranges loaded from the columns '", names(df)[jf], "' and '",
                              names(df)[jp], "'", if (!is.null(sh)) paste0(" (sheet ", sh, ")"), "."),
                       type = "message", duration = 8)
    }, ignoreInit = TRUE)

    qd_msgs <- reactive({
      tb <- qd_current()
      m <- c(inv_num_msg(input$qd_d, "Demand rate (λ)"),
             inv_num_msg(input$qd_K, "Ordering cost K"),
             if (identical(input$qd_hmode, "h")) inv_num_msg(input$qd_h, "Holding cost h")
             else inv_num_msg(input$qd_I, "Interest rate I"),
             inv_num_msg(input$qd_tau, "Lead time (τ)", positive = FALSE),
             inv_num_msg(input$qd_wd, "Working days per year"))
      for (i in seq_len(nrow(tb))) {
        m <- c(m, inv_num_msg(tb$From[i], paste0("Price break row ", i, ": 'From quantity'"), positive = FALSE),
               inv_num_msg(tb$Price[i], paste0("Price break row ", i, ": 'Unit price'")))
      }
      if (nrow(tb) >= 2 && !any(is.na(tb$From))) {
        bad <- which(diff(tb$From) <= 0)
        for (i in bad)
          m <- c(m, paste0("Price breaks are not in increasing order: row ", i + 1, " (from ", tb$From[i + 1],
                           ") must start above row ", i, " (from ", tb$From[i], ")."))
      }
      m
    })

    qd <- reactive({
      validate(need(length(qd_msgs()) == 0, inv_stop_msg))
      tb <- qd_current()
      per <- inv_per_year(input$qd_dunit, input$qd_wd)
      lambda <- input$qd_d * per
      tau <- input$qd_tau / inv_per_year(input$qd_lunit, input$qd_wd)
      r <- inv_qd(lambda, input$qd_K, tb$From, tb$Price, input$qd_hmode, input$qd_h, input$qd_I)
      ro <- inv_reorder(lambda, tau, r$Q)
      list(r = r, tb = tb, lambda = lambda, tau = tau, per = per, unit = input$qd_dunit,
           R = inv_up(ro$R), n = ro$n, T = ro$T)
    })

    output$qd_warn <- renderUI(inv_warning_box(qd_msgs()))
    output$qd_table <- renderTable(inv_fmt_df(qd()$r$table))
    output$qd_note <- renderUI({
      tb <- qd_current()
      notes <- NULL
      if (nrow(tb) >= 2 && !any(is.na(tb$Price)) && any(diff(tb$Price) >= 0))
        notes <- c(notes, "The unit price does not decrease in every range - please check the price breaks.")
      if (!is.na(tb$From[1]) && tb$From[1] > 1)
        notes <- c(notes, paste0("Order quantities below ", tb$From[1], " are not offered by the table."))
      e <- tryCatch(qd(), error = function(err) NULL)
      if (!is.null(e) && e$n > 0)
        notes <- c(notes, paste0("The lead time is longer than the cycle time: ", e$n,
                                 " order(s) are already on the way when a new order is placed."))
      inv_note_box(notes)
    })
    output$qd_summary <- renderUI({
      e <- qd(); r <- e$r
      txt <- paste0("Order ", inv_fmt(r$Q), " units at $", inv_fmt(r$price), " per unit when the stock falls to ",
                    inv_fmt(e$R), " units")
      if (e$n > 0) txt <- paste0(txt, " (", e$n, " order(s) already on the way)")
      inv_summary_box(paste0(txt, "; this happens about every ", inv_nice_time(e$T, e$unit, input$qd_wd),
                             ", and the total annual cost including the purchase cost is $", inv_fmt(r$total), "."))
    })
    output$qd_plot <- renderPlot({
      e <- qd(); r <- e$r; tb <- e$tb; K <- input$qd_K; lambda <- e$lambda
      n <- nrow(tb)
      qmax <- max(c(tb$From[n] * 1.5, r$cand_r * 2, r$eoq * 1.5, 10), na.rm = TRUE)
      qs <- seq(max(1, qmax / 500), qmax, length.out = 600)
      at_cand <- r$table$`Total annual cost (rounded Q)`
      lo <- min(at_cand, na.rm = TRUE)
      hi <- max(vapply(seq_len(n), function(j) inv_qd_cost(max(tb$From[j], qmax / 10), lambda, K, tb$Price[j], r$hj[j]),
                       numeric(1)), at_cand, na.rm = TRUE)
      cols <- grDevices::hcl.colors(max(n, 2), "Dark 3")[seq_len(n)]
      plot(NA, xlim = c(0, qmax), ylim = c(lo - 0.05 * (hi - lo) - 1e-9, hi + 0.05 * (hi - lo) + 1e-9),
           xlab = "Order quantity Q", ylab = "Total annual cost incl. purchase ($)",
           main = "Annual cost curves of all prices (solid = valid range)")
      for (j in seq_len(n)) {
        g <- inv_qd_cost(qs, lambda, K, tb$Price[j], r$hj[j])
        lines(qs, g, lty = 3, col = cols[j])
        ok <- qs >= tb$From[j] & qs < r$upper[j]
        lines(qs[ok], g[ok], lwd = 3, col = cols[j])
      }
      abline(v = tb$From[-1], lty = 2, col = "grey70")
      okc <- !is.na(r$cand_r)
      points(r$cand_r[okc], at_cand[okc], pch = 21, bg = "white", cex = 1.4)
      points(r$Q, r$total, pch = 19, col = "red", cex = 2)
      legend("topright", c(paste0("Price $", tb$Price), "Candidate", "Best Q"),
             col = c(cols, "black", "red"), lwd = c(rep(3, n), NA, NA), pch = c(rep(NA, n), 21, 19), bty = "n")
    })
    inv_download_server(output, "qd_dl", function() qd()$r$table, "quantity_discount_policy")

    # =================================================================
    # Newsvendor
    # =================================================================
    inv_loader_server(input, output, session, "nv", c("c", "price", "v", "B", "mu", "sd", "u"), inv_sample_news,
                      hint = "news|single|period", key = c("price", "v", "mu", "sd"))

    nv_raw <- reactive({
      if (input$nv_dist != "discrete") return(NULL)
      if (input$nv_dsrc == "text") {
        df <- tryCatch(inv_parse_text(input$nv_dtext, inv_nv_alias), error = function(e) NULL)
      } else {
        f <- input$nv_dfile
        if (is.null(f)) return("Upload a demand distribution file (Demand, Probability).")
        df <- tryCatch(inv_read_file(f$datapath, f$name, want = inv_nv_alias, sheet = input$nv_dsheet,
                                     hint = "news|demand|distribution|sales", key = "p"), error = function(e) NULL)
      }
      out <- inv_nv_standardize(df)
      if (!is.character(out)) attr(out, "sheet") <- attr(df, "sheet")
      out
    })
    inv_sheet_server(input, session, "nv_dfile", "nv_dsheet")

    nv_msgs <- reactive({
      m <- c(inv_num_msg(input$nv_c, "Unit cost c"),
             inv_num_msg(input$nv_price, "Selling price p"),
             inv_num_msg(input$nv_v, "Salvage value v", positive = FALSE),
             inv_num_msg(input$nv_B, "Penalty cost B", positive = FALSE),
             inv_num_msg(input$nv_u, "Starting inventory u", positive = FALSE))
      if (is.null(m)) {
        if (input$nv_v >= input$nv_c) m <- c(m, "The salvage value v must be smaller than the unit cost c (otherwise cₒ ≤ 0).")
        if (input$nv_price + input$nv_B <= input$nv_c) m <- c(m, "The selling price p (+ penalty B) must be larger than the unit cost c (otherwise cᵤ ≤ 0).")
      }
      if (input$nv_dist == "normal") {
        m <- c(m, inv_num_msg(input$nv_mu, "Mean demand (μ)", positive = FALSE),
               inv_num_msg(input$nv_sd, "Standard deviation (σ)"))
      } else {
        df <- nv_raw()
        if (is.character(df)) {
          m <- c(m, df)
        } else {
          d <- inv_as_num(df[[1]]); p <- inv_as_num(df[[2]])
          if (any(is.na(d)) || any(is.na(p)))
            m <- c(m, paste0("Missing or non-numeric values in the demand table, row(s) ",
                             paste(which(is.na(d) | is.na(p)), collapse = ", "), "."))
          if (any(d < 0, na.rm = TRUE)) m <- c(m, "Demand values cannot be negative.")
          if (any(p < 0, na.rm = TRUE)) m <- c(m, "Probabilities cannot be negative.")
          if (!any(is.na(p)) && sum(p) <= 0) m <- c(m, "The probabilities add up to zero.")
        }
      }
      m
    })

    nv <- reactive({
      validate(need(length(nv_msgs()) == 0, inv_stop_msg))
      co <- input$nv_c - input$nv_v
      cu <- input$nv_price - input$nv_c + input$nv_B
      cr <- cu / (cu + co)
      u <- input$nv_u
      if (input$nv_dist == "normal") {
        mu <- input$nv_mu; sd <- input$nv_sd
        z <- qnorm(cr); Qs <- mu + z * sd; Qr <- inv_up(Qs)
        cost <- function(Q) inv_nv_normal_cost(Q, mu, sd, co, cu)
        dist <- NULL; psum <- 1
      } else {
        df <- nv_raw()
        d <- inv_as_num(df[[1]]); p <- inv_as_num(df[[2]]); psum <- sum(p)
        dist <- inv_nv_dist(d, p)
        k <- which(dist$`Cumulative F(d)` >= cr - 1e-9)[1]
        Qs <- dist$Demand[k]; Qr <- inv_up(Qs); z <- NA
        mu <- sum(dist$Demand * dist$Probability); sd <- NA
        cost <- function(Q) inv_nv_discrete_cost(Q, dist$Demand, dist$Probability, co, cu)
      }
      list(co = co, cu = cu, cr = cr, z = z, Qs = Qs, Qr = Qr, mu = mu, sd = sd, u = u,
           order = max(Qr - u, 0), ex = cost(Qs), ro = cost(Qr), cost = cost, dist = dist, psum = psum)
    })

    nv_tab <- reactive({
      r <- nv()
      data.frame(
        Measure = c("Overage cost cₒ = c − v", "Underage cost cᵤ = p − c + B",
                    "Critical ratio cᵤ / (cᵤ + cₒ)", "z value (normal demand)",
                    "Mean demand", "Optimal stock level Q*", "Starting inventory u", "Units to order",
                    "P(no stock-out) = F(Q)", "Expected units left over E(Q − D)+",
                    "Expected units short E(D − Q)+", "Expected cost cₒE(Q−D)+ + cᵤE(D−Q)+",
                    "Expected profit (all Q units bought at c)"),
        `Exact optimum` = c(r$co, r$cu, r$cr, r$z, r$mu, r$Qs, r$u, max(r$Qs - r$u, 0), r$ex$F,
                            r$ex$over, r$ex$short, r$ex$cost, (input$nv_price - input$nv_c) * r$mu - r$ex$cost),
        `Rounded policy (used)` = c(r$co, r$cu, r$cr, r$z, r$mu, r$Qr, r$u, r$order, r$ro$F,
                                    r$ro$over, r$ro$short, r$ro$cost, (input$nv_price - input$nv_c) * r$mu - r$ro$cost),
        check.names = FALSE, stringsAsFactors = FALSE)
    })

    output$nv_warn <- renderUI(inv_warning_box(nv_msgs()))
    output$nv_table <- renderTable(inv_fmt_df(nv_tab()))
    output$nv_dtable <- renderTable({ req(!is.null(nv()$dist)); inv_fmt_df(nv()$dist) })
    output$nv_summary <- renderUI({
      r <- nv()
      txt <- if (r$u >= r$Qr) {
        paste0("Do not order: the starting inventory of ", inv_fmt(r$u), " units already covers the optimal stock level of ",
               inv_fmt(r$Qr), " units")
      } else if (r$u > 0) {
        paste0("Order ", inv_fmt(r$order), " units to bring the stock from ", inv_fmt(r$u), " to ", inv_fmt(r$Qr), " units")
      } else {
        paste0("Order ", inv_fmt(r$Qr), " units for the period")
      }
      inv_summary_box(paste0(txt, "; with a critical ratio of ", inv_fmt(r$cr), " the expected cost of over- and",
                             " under-stocking is $", inv_fmt(r$ro$cost), "."))
    })
    output$nv_note <- renderUI({
      r <- nv()
      notes <- NULL
      raw <- if (input$nv_dist == "discrete") nv_raw() else NULL
      if (!is.null(attr(raw, "history")))
        notes <- c(notes, paste0("The table is a list of ", attr(raw, "history"),
                                 " observed demands; their relative frequencies are used as probabilities."))
      if (!is.null(attr(raw, "sheet"))) notes <- c(notes, paste0("Sheet used: ", attr(raw, "sheet"), "."))
      if (input$nv_dist == "discrete" && is.null(attr(raw, "history")) && abs(r$psum - 1) > 1e-6)
        notes <- c(notes, paste0("The probabilities add up to ", inv_fmt(r$psum),
                                 "; they were divided by this sum (frequencies are allowed)."))
      if (input$nv_dist == "normal" && r$Qs != r$Qr)
        notes <- c(notes, paste0("Q* = ", inv_fmt(r$Qs), " is rounded up to ", inv_fmt(r$Qr),
                                 "; the expected cost changes from $", inv_fmt(r$ex$cost), " to $", inv_fmt(r$ro$cost), "."))
      inv_note_box(notes)
    })
    output$nv_plot <- renderPlot({
      r <- nv()
      op <- par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1)); on.exit(par(op))
      if (input$nv_dist == "normal") {
        xs <- seq(max(0, r$mu - 3.5 * r$sd), r$mu + 3.5 * r$sd, length.out = 400)
        plot(xs, pnorm(xs, r$mu, r$sd), type = "l", lwd = 2, col = "#2F6FB0", ylim = c(0, 1),
             xlab = "Demand / stock level", ylab = "F(Q) = P(D ≤ Q)", main = "Demand distribution (CDF)")
        gs <- vapply(xs, function(q) r$cost(q)$cost, numeric(1))
      } else {
        d <- r$dist
        plot(stepfun(d$Demand, c(0, d$`Cumulative F(d)`)), do.points = TRUE, col = "#2F6FB0", lwd = 2,
             ylim = c(0, 1), xlab = "Demand / stock level", ylab = "F(Q) = P(D ≤ Q)",
             main = "Demand distribution (CDF)")
        xs <- seq(min(d$Demand), max(d$Demand), length.out = 400)
        xs <- sort(unique(c(xs, d$Demand)))
        gs <- vapply(xs, function(q) r$cost(q)$cost, numeric(1))
      }
      abline(h = r$cr, lty = 2, col = "#B4501E")
      abline(v = r$Qr, lty = 2, col = "red")
      legend("bottomright", c(paste0("Critical ratio = ", inv_fmt(r$cr)), paste0("Q* = ", inv_fmt(r$Qr))),
             col = c("#B4501E", "red"), lty = 2, bty = "n")
      plot(xs, gs, type = "l", lwd = 2, col = "#2F6FB0", xlab = "Stock level Q", ylab = "Expected cost ($)",
           main = "Expected over/under-stocking cost")
      points(r$Qr, r$ro$cost, pch = 19, col = "red", cex = 1.6)
      if (r$u > 0) abline(v = r$u, lty = 3, col = "grey40")
    })
    inv_download_server(output, "nv_dl", function() nv_tab(), "newsvendor_policy")
  })
}
