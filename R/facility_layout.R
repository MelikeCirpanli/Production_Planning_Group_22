# =====================================================================
# Topic: Facility Layout
#
# Sub-modules
#  1) From-to chart:      cost_ij = trips_ij x distance_ij x (cost per unit distance)
#  2) Assignment model:   machines -> locations, Hungarian method
#                         (M = not allowed, dummy machines if needed)
#  3) Pairwise exchange:  CRAFT idea, cost = sum_i sum_j f_ij x d_ij
#                         d_ij = |x_i - x_j| + |y_i - y_j|  (rectilinear)
#
# Only the shiny package is used (no new packages -> manifest.json
# does not have to be renewed).
# =====================================================================


# ---------------------------------------------------------------------
# 1) HELPER FUNCTIONS (the calculations; independent of the screen)
# ---------------------------------------------------------------------

# Reads a matrix typed in a text box: one row per line,
# numbers separated by spaces, commas or semicolons.
# "M" (or "m") is read as Inf  (= not allowed).
fl_parse_matrix <- function(txt) {
  lines <- trimws(strsplit(txt, "\n")[[1]])
  lines <- lines[lines != ""]
  if (length(lines) == 0) stop("The matrix is empty.")
  rows <- lapply(lines, function(l) {
    v <- strsplit(l, "[,; \t]+")[[1]]
    v <- v[v != ""]
    v[toupper(v) == "M"] <- "Inf"
    v[v %in% c("-", "—", "–")] <- "0"   # a dash (empty cell in the slides) = 0
    x <- suppressWarnings(as.numeric(v))
    if (any(is.na(x))) stop("Only numbers (or M) are allowed in the matrix.")
    x
  })
  k <- unique(lengths(rows))
  if (length(k) != 1) stop("Every row must have the same number of values.")
  matrix(unlist(rows), nrow = length(rows), byrow = TRUE)
}

# Reads a table with a header line (CSV style, comma or semicolon).
fl_parse_table <- function(txt) {
  txt <- gsub(";", ",", txt)
  df <- read.csv(text = txt, strip.white = TRUE, stringsAsFactors = FALSE)
  if (nrow(df) == 0) stop("The table is empty.")
  df
}

# Builds an HTML table from a matrix; cells in 'hl' (logical matrix) are coloured.
# 'cover' (logical matrix) shades cells crossed by a line (light blue; darker where two lines cross).
fl_html_matrix <- function(m, hl = NULL, digits = 2, cover = NULL) {
  fmt <- function(x) ifelse(is.infinite(x), "M", format(round(x, digits), big.mark = ","))
  cell_style <- "border:1px solid #ccc; padding:4px 8px; text-align:right;"
  head_style <- "border:1px solid #ccc; padding:4px 8px; background:#f2f2f2;"
  header <- tags$tr(tags$th("", style = head_style),
                    lapply(colnames(m), function(cn) tags$th(cn, style = head_style)))
  body <- lapply(seq_len(nrow(m)), function(i) {
    tags$tr(
      tags$th(rownames(m)[i], style = head_style),
      lapply(seq_len(ncol(m)), function(j) {
        st <- cell_style
        if (!is.null(cover) && cover[i, j] == 1) st <- paste(st, "background:#cfe8fc;")
        if (!is.null(cover) && cover[i, j] == 2) st <- paste(st, "background:#ffb74d;")
        if (!is.null(hl) && isTRUE(hl[i, j])) st <- paste(st, "background:#ffd54f; font-weight:bold;")
        tags$td(fmt(m[i, j]), style = st)
      })
    )
  })
  tags$table(style = "border-collapse:collapse; margin-bottom:10px;", header, body)
}

# ---- 1.1 From-to chart ----------------------------------------------
# Returns the cost matrix with a "Total" row and column added.
fl_fromto_cost <- function(trips, dist, c_unit) {
  cost <- trips * dist * c_unit
  full <- rbind(cbind(cost, Total = rowSums(cost)),
                Total = c(colSums(cost), sum(cost)))
  list(cost = cost, full = full, total = sum(cost))
}

# ---- 1.2 Assignment model: Hungarian method --------------------------
# Solves a SQUARE cost matrix (minimisation). Returns the column
# assigned to each row. (Potential-based O(n^3) Hungarian algorithm.)
fl_hungarian <- function(a) {
  n <- nrow(a)
  u <- rep(0, n + 1); v <- rep(0, n + 1)
  p <- rep(0L, n + 1); way <- rep(0L, n + 1)   # index k+1 stores column k (k = 0..n)
  for (i in 1:n) {
    p[1] <- i
    j0 <- 0L
    minv <- rep(Inf, n + 1); used <- rep(FALSE, n + 1)
    repeat {
      used[j0 + 1] <- TRUE
      i0 <- p[j0 + 1]; delta <- Inf; j1 <- 0L
      for (j in 1:n) {
        if (!used[j + 1]) {
          cur <- a[i0, j] - u[i0 + 1] - v[j + 1]
          if (cur < minv[j + 1]) { minv[j + 1] <- cur; way[j + 1] <- j0 }
          if (minv[j + 1] < delta) { delta <- minv[j + 1]; j1 <- j }
        }
      }
      for (j in 0:n) {
        if (used[j + 1]) {
          u[p[j + 1] + 1] <- u[p[j + 1] + 1] + delta
          v[j + 1] <- v[j + 1] - delta
        } else {
          minv[j + 1] <- minv[j + 1] - delta
        }
      }
      j0 <- j1
      if (p[j0 + 1] == 0) break
    }
    repeat {
      j1 <- way[j0 + 1]
      p[j0 + 1] <- p[j1 + 1]
      j0 <- j1
      if (j0 == 0) break
    }
  }
  col_of_row <- integer(n)
  for (j in 1:n) col_of_row[p[j + 1]] <- j
  col_of_row
}

# Maximum number of independent zeros (one per row and column), Kuhn's algorithm.
# Returns the column matched to each row (0 = none).
fl_zero_matching <- function(z) {
  n <- nrow(z); match_col <- integer(n); match_row <- integer(ncol(z))
  try_row <- function(i, seen) {
    for (j in which(z[i, ])) {
      if (!seen$v[j]) {
        seen$v[j] <- TRUE
        if (match_row[j] == 0 || try_row(match_row[j], seen)) {
          match_row[j] <<- i; match_col[i] <<- j
          return(TRUE)
        }
      }
    }
    FALSE
  }
  for (i in 1:n) { seen <- new.env(); seen$v <- rep(FALSE, ncol(z)); try_row(i, seen) }
  match_col
}

# Hungarian method by hand (steps 3-5 of the slides), after rows and columns are reduced.
# Each round: assign zeros, cover all zeros with the fewest lines,
# subtract the smallest uncovered number, add it where two lines cross.
fl_hungarian_steps <- function(red, max_rounds = 50) {
  n <- nrow(red); rounds <- list()
  for (r in 1:max_rounds) {
    z <- abs(red) < 1e-9
    mc <- fl_zero_matching(z)
    if (all(mc > 0)) {
      rounds[[r]] <- list(matrix = red, lines = n, assign = mc, done = TRUE)
      return(list(rounds = rounds, assign = mc))
    }
    # Minimum line cover (Konig): mark unassigned rows, then columns with zeros
    # in marked rows, then rows assigned in marked columns ... repeat.
    mr <- mc == 0; mcol <- rep(FALSE, n)
    repeat {
      newc <- apply(z[mr, , drop = FALSE], 2, any) & !mcol
      if (!any(newc)) break
      mcol <- mcol | newc
      newr <- (mc %in% which(mcol)) & !mr
      mr <- mr | newr
    }
    row_line <- !mr; col_line <- mcol
    nlines <- sum(row_line) + sum(col_line)
    unc <- red[!row_line, !col_line, drop = FALSE]
    delta <- min(unc)
    if (!is.finite(delta)) stop("No feasible assignment (too many M cells).")
    rounds[[r]] <- list(matrix = red, lines = nlines, assign = mc, done = FALSE,
                        row_line = row_line, col_line = col_line, delta = delta)
    red[!row_line, !col_line] <- red[!row_line, !col_line] - delta
    red[row_line, col_line]   <- red[row_line, col_line] + delta
  }
  stop("The Hungarian method did not finish.")
}

# Prepares the machine x location matrix (dummies, M) and solves it.
fl_assignment <- function(cost) {
  nm <- nrow(cost); nl <- ncol(cost)
  if (is.null(rownames(cost))) rownames(cost) <- paste0("M", 1:nm)
  if (is.null(colnames(cost))) colnames(cost) <- paste0("L", 1:nl)
  sq <- cost
  note <- NULL
  if (nl > nm) {             # more locations than machines -> dummy machines
    k <- nl - nm
    dummy <- matrix(0, k, nl, dimnames = list(paste0("Dummy", 1:k), colnames(cost)))
    sq <- rbind(sq, dummy)
    note <- paste(k, "dummy machine(s) with zero cost added.")
  } else if (nm > nl) {      # more machines than locations -> dummy locations
    k <- nm - nl
    dummy <- matrix(0, nm, k, dimnames = list(rownames(cost), paste0("Dummy", 1:k)))
    sq <- cbind(sq, dummy)
    note <- paste(k, "dummy location(s) added; machines assigned to them get no location.")
  }
  # Step 1: subtract the smallest number of each row
  step1 <- sweep(sq, 1, apply(sq, 1, min), "-")
  step1[is.nan(step1)] <- Inf
  # Step 2: subtract the smallest number of each column
  red <- sweep(step1, 2, apply(step1, 2, min), "-")
  red[is.nan(red)] <- Inf
  # Steps 3-5 (repeated until one zero can be chosen in every row and column)
  steps <- tryCatch(fl_hungarian_steps(red), error = function(e) NULL)
  if (!is.null(steps)) {
    col <- steps$assign
  } else {
    # no feasible all-zero assignment: solve with M = a very large number
    finite <- sq[is.finite(sq)]
    bigM <- (max(abs(finite), 1) + 1) * nrow(sq) * 1000
    a <- sq; a[is.infinite(a)] <- bigM
    col <- fl_hungarian(a)
  }
  res <- data.frame(
    Machine  = rownames(sq),
    Location = colnames(sq)[col],
    Cost     = sq[cbind(seq_len(nrow(sq)), col)],
    stringsAsFactors = FALSE
  )
  list(square = sq, step1 = step1, reduced = red, steps = steps, result = res,
       total = sum(res$Cost), feasible = all(is.finite(res$Cost)), note = note)
}

# ---- 1.3 Pairwise exchange (CRAFT idea) ------------------------------
fl_rect_dist <- function(x, y) abs(outer(x, x, "-")) + abs(outer(y, y, "-"))

fl_layout_cost <- function(flow, x, y) sum(flow * fl_rect_dist(x, y))

# Repeats: try every pairwise exchange, apply the best, until no improvement.
# not_allowed: character vector like c("B-C") = exchanges that are not considered
# (in CRAFT only adjacent or equal-area departments may be exchanged).
fl_pairwise_exchange <- function(names, x, y, flow, not_allowed = character(0), max_iter = 50) {
  n <- length(names)
  pairs <- combn(n, 2)
  key <- function(a, b) paste(sort(c(a, b)), collapse = "-")
  banned <- vapply(strsplit(not_allowed, "-"), function(p) key(trimws(p[1]), trimws(p[2])), "")
  keep <- apply(pairs, 2, function(pr) !(key(names[pr[1]], names[pr[2]]) %in% banned))
  pairs <- pairs[, keep, drop = FALSE]
  if (ncol(pairs) == 0) stop("No exchange is allowed.")
  current <- fl_layout_cost(flow, x, y)
  start_cost <- current
  iterations <- list()
  history <- data.frame(Iteration = 0L, Exchange = "Start", Cost = current,
                        stringsAsFactors = FALSE)
  for (it in 1:max_iter) {
    costs <- apply(pairs, 2, function(pr) {
      x2 <- x; y2 <- y
      x2[pr] <- x[rev(pr)]; y2[pr] <- y[rev(pr)]
      fl_layout_cost(flow, x2, y2)
    })
    tab <- data.frame(
      Exchange     = paste(names[pairs[1, ]], "<->", names[pairs[2, ]]),
      Cost         = costs,
      Change       = costs - current,
      stringsAsFactors = FALSE
    )
    best <- which.min(costs)
    improves <- costs[best] < current - 1e-9
    tab$Selected <- ifelse(seq_along(costs) == best & improves, "<< best", "")
    iterations[[it]] <- list(table = tab, current = current, improves = improves)
    if (!improves) break
    pr <- pairs[, best]
    x[pr] <- x[rev(pr)]; y[pr] <- y[rev(pr)]
    current <- costs[best]
    history <- rbind(history, data.frame(Iteration = as.integer(it), Exchange = tab$Exchange[best],
                                         Cost = current, stringsAsFactors = FALSE))
  }
  list(iterations = iterations, history = history,
       final = data.frame(Department = names, x = x, y = y),
       start_cost = start_cost, final_cost = current)
}


# ---------------------------------------------------------------------
# 2) SCREEN (UI)
# ---------------------------------------------------------------------
facility_layout_ui <- function(id) {
  ns <- NS(id)
  tagList(
  h2("Facility Layout"),
  p("Evaluate and improve layouts: from-to chart, assignment model (Hungarian method) and pairwise exchange (CRAFT idea)."),
  tabsetPanel(
    # ---- From-to chart ----
    tabPanel("From-to chart",
      sidebarLayout(
        sidebarPanel(
          textInput(ns("ft_names"), "Department names (comma separated)",
                    "Saws, Milling, Punch press, Drills, Lathes, Sanders"),
          textAreaInput(ns("ft_trips"), "Number of trips per day (from row to column)",
                        "- 43 26 14 40 -\n- - 75 60 - 23\n- - - - 45 16\n- 22 - - 28 -\n- 45 - 30 - 60\n- 12 - - - -",
                        rows = 7),
          textAreaInput(ns("ft_dist"), "Distances (from row to column)",
                        "- 18 40 30 65 24\n18 - 38 75 16 30\n40 38 - 22 38 12\n30 75 22 - 50 46\n65 16 38 50 - 60\n24 30 12 46 60 -",
                        rows = 7),
          numericInput(ns("ft_c"), "Cost per unit distance", value = 0.20, min = 0, step = 0.05),
          numericInput(ns("ft_k"), "How many of the largest cells to highlight", value = 3, min = 1, step = 1),
          helpText("One row per line; numbers separated by spaces or commas.",
                   "Write - for an empty cell. Example data: Example 10.2 (total $4,801.2 per day).")
        ),
        mainPanel(
          h4("Cost matrix = trips x distance x cost per unit distance"),
          uiOutput(ns("ft_table")),
          h4(textOutput(ns("ft_total")))
        )
      )
    ),
    # ---- Assignment model ----
    tabPanel("Assignment model",
      sidebarLayout(
        sidebarPanel(
          textInput(ns("as_machines"), "Machine names (comma separated)",
                    "Punch press, Grinder, Lathe, Welder"),
          textInput(ns("as_locations"), "Location names (comma separated)", "A, B, C, D"),
          textAreaInput(ns("as_cost"), "Cost of each machine (row) at each location (column)",
                        "94 13 62 71\n62 19 84 96\n75 88 18 80\n11 M 81 21", rows = 5),
          helpText("Write M for a machine-location pair that is not allowed.",
                   "If there are more locations than machines, dummy machines (zero cost) are added.",
                   "Example data: Example 10.3, Melder Inc. (optimum $114 per hour).")
        ),
        mainPanel(
          h4("Step 0: cost matrix"),
          uiOutput(ns("as_square")),
          h4("Step 1: subtract the smallest number of each row"),
          uiOutput(ns("as_step1")),
          h4("Step 2: subtract the smallest number of each column"),
          uiOutput(ns("as_reduced")),
          h4("Steps 3-5: assign zeros, cover zeros with the fewest lines, adjust"),
          p("Yellow = chosen zero. Blue = covered by one line. Orange = two lines cross."),
          uiOutput(ns("as_rounds")),
          h4("Optimal assignment"),
          tableOutput(ns("as_result")),
          h4(textOutput(ns("as_total"))),
          textOutput(ns("as_note"))
        )
      )
    ),
    # ---- Pairwise exchange ----
    tabPanel("Pairwise exchange (CRAFT)",
      sidebarLayout(
        sidebarPanel(
          textAreaInput(ns("pe_cent"), "Departments and centroids (Department, x, y)",
                        "Department, x, y\nA, 30, 35\nB, 80, 35\nC, 20, 10\nD, 70, 10", rows = 6),
          textAreaInput(ns("pe_flow"), "Trips per period (from row to column, same order)",
                        "- 2 7 4\n3 - 5 5\n6 7 - 3\n8 2 3 -", rows = 5),
          textInput(ns("pe_banned"), "Exchanges that are NOT allowed (optional, e.g. B-C)", "B-C"),
          helpText("Cost = sum of trips(i,j) x rectilinear distance(i,j) over all cells (unit cost = 1).",
                   "The cost of an exchange is predicted by swapping the two centroids.",
                   "In CRAFT only adjacent or equal-area departments are exchanged; list the other pairs above.",
                   "Example data: Example 10.4 (start 3,050; iteration 1 picks A-C with 2,715).",
                   "Later iterations continue from the swapped centroids. The slides recompute the real",
                   "centroids from the new department shapes (2,810), so from iteration 2 the numbers can differ.")
        ),
        mainPanel(
          h4(textOutput(ns("pe_summary"))),
          tableOutput(ns("pe_history")),
          uiOutput(ns("pe_iterations")),
          h4("Final layout"),
          tableOutput(ns("pe_final")),
          plotOutput(ns("pe_plot"), height = "350px")
        )
      )
    )
  )
  )
}


# ---------------------------------------------------------------------
# 3) CALCULATIONS ON THE SCREEN (SERVER)
# ---------------------------------------------------------------------
facility_layout_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    split_names <- function(s) { v <- trimws(strsplit(s, ",")[[1]]); v[v != ""] }

    # ---- From-to chart ----
    ft <- reactive({
      trips <- fl_parse_matrix(input$ft_trips)
      dist  <- fl_parse_matrix(input$ft_dist)
      validate(need(all(dim(trips) == dim(dist)),
                    "The trips and distance matrices must have the same size."))
      validate(need(nrow(trips) == ncol(trips), "The matrices must be square."))
      nm <- split_names(input$ft_names)
      if (length(nm) != nrow(trips)) nm <- paste0("D", seq_len(nrow(trips)))
      dimnames(trips) <- dimnames(dist) <- list(nm, nm)
      fl_fromto_cost(trips, dist, input$ft_c)
    })

    output$ft_table <- renderUI({
      r <- ft()
      k <- min(max(1, input$ft_k), length(r$cost))
      thr <- sort(r$cost, decreasing = TRUE)[k]
      hl <- matrix(FALSE, nrow(r$full), ncol(r$full))
      n <- nrow(r$cost)
      hl[1:n, 1:n] <- r$cost >= thr & r$cost > 0
      fl_html_matrix(r$full, hl)
    })

    output$ft_total <- renderText({
      paste("Total cost:", format(round(ft()$total, 2), big.mark = ","))
    })

    # ---- Assignment model ----
    as <- reactive({
      cost <- fl_parse_matrix(input$as_cost)
      m <- split_names(input$as_machines); l <- split_names(input$as_locations)
      rownames(cost) <- if (length(m) == nrow(cost)) m else paste0("M", seq_len(nrow(cost)))
      colnames(cost) <- if (length(l) == ncol(cost)) l else paste0("L", seq_len(ncol(cost)))
      fl_assignment(cost)
    })

    output$as_square  <- renderUI(fl_html_matrix(as()$square))
    output$as_step1   <- renderUI(fl_html_matrix(as()$step1))
    output$as_reduced <- renderUI(fl_html_matrix(as()$reduced))

    output$as_rounds <- renderUI({
      r <- as(); n <- nrow(r$square)
      if (is.null(r$steps)) return(p("No feasible all-zero assignment could be found (check the M cells)."))
      lapply(seq_along(r$steps$rounds), function(k) {
        rd <- r$steps$rounds[[k]]
        m <- rd$matrix; dimnames(m) <- dimnames(r$square)
        hl <- matrix(FALSE, n, n)
        a <- rd$assign; hl[cbind(which(a > 0), a[a > 0])] <- TRUE
        cover <- NULL
        if (!rd$done) cover <- outer(rd$row_line, rd$col_line, "+")
        tagList(
          h5(strong(paste("Round", k))),
          fl_html_matrix(m, hl, cover = cover),
          if (rd$done) p(strong(paste0(n, " zeros chosen, one in every row and column -> optimal.")))
          else p(paste0("Only ", sum(a > 0), " zeros can be chosen. Lines needed: ", rd$lines,
                        " < ", n, " -> not optimal. Smallest uncovered number = ",
                        round(rd$delta, 2), ": subtract it from uncovered cells, add it where lines cross."))
        )
      })
    })
    output$as_result <- renderTable(as()$result, digits = 2)
    output$as_total  <- renderText({
      r <- as()
      if (!r$feasible) return("No feasible assignment: some machine can only be placed at an M cell.")
      paste("Total cost of the optimal assignment:", round(r$total, 2))
    })
    output$as_note <- renderText({
      n <- as()$note
      paste(if (is.null(n)) "" else n,
            "The costs are read from the original (Step 0) matrix.")
    })

    # ---- Pairwise exchange ----
    pe <- reactive({
      cent <- fl_parse_table(input$pe_cent)
      validate(need(ncol(cent) >= 3, "The centroid table needs: Department, x, y"))
      flow <- fl_parse_matrix(input$pe_flow)
      validate(need(nrow(flow) == nrow(cent) && ncol(flow) == nrow(cent),
                    "The flow matrix must have one row and one column per department."))
      validate(need(nrow(cent) >= 2, "At least two departments are needed."))
      banned <- trimws(strsplit(input$pe_banned, ",")[[1]])
      banned <- banned[grepl("-", banned)]
      fl_pairwise_exchange(as.character(cent[[1]]), as.numeric(cent[[2]]),
                           as.numeric(cent[[3]]), flow, not_allowed = banned)
    })

    output$pe_summary <- renderText({
      r <- pe()
      paste0("Starting cost: ", round(r$start_cost, 2),
             "   ->   Final cost: ", round(r$final_cost, 2))
    })
    output$pe_history <- renderTable(pe()$history, digits = 2)

    output$pe_iterations <- renderUI({
      r <- pe()
      lapply(seq_along(r$iterations), function(i) {
        it <- r$iterations[[i]]
        tagList(
          h4(paste0("Iteration ", i, " (current cost ", round(it$current, 2), ")")),
          renderTable(it$table, digits = 2),
          if (!it$improves) p(strong("No exchange reduces the cost - stop.")) else NULL
        )
      })
    })

    output$pe_final <- renderTable(pe()$final, digits = 2)

    output$pe_plot <- renderPlot({
      f <- pe()$final
      plot(f$x, f$y, pch = 15, cex = 4, col = "steelblue",
           xlim = range(f$x) + c(-10, 10), ylim = range(f$y) + c(-10, 10),
           xlab = "x", ylab = "y", main = "Final department centroids")
      text(f$x, f$y, f$Department, col = "white", font = 2)
    })
  })
}
