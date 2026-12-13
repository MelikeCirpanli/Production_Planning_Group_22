# =====================================================================
# Topic: Facility Location
#
# Sub-modules
#  1) Weighted factor rating:  score_s = sum_f weight_f x score_fs
#     Break-even:              TC_s(Q) = F_s + v_s x Q
#                              crossover of s and t: Q = (F_s - F_t) / (v_t - v_s)
#  2) Load-distance:           LD_s = sum_i l_i x d_is   (rectilinear or Euclidean)
#     Centre of gravity:       x* = sum(l_i x_i) / sum(l_i),  y* = sum(l_i y_i) / sum(l_i)
#  3) Single new facility:
#     Rectilinear (minisum):   weighted median of x and of y
#     Euclidean:               Weiszfeld iterations, started from the gravity point
#        x_(k+1) = sum(w_i x_i / d_i) / sum(w_i / d_i)   (same for y)
#
# Only the shiny package is used (no new packages -> manifest.json
# does not have to be renewed).
# =====================================================================


# ---------------------------------------------------------------------
# 1) HELPER FUNCTIONS (the calculations; independent of the screen)
# ---------------------------------------------------------------------

# Reads a table with a header line (CSV style, comma or semicolon).
floc_parse_table <- function(txt) {
  txt <- gsub(";", ",", txt)
  df <- read.csv(text = txt, strip.white = TRUE, stringsAsFactors = FALSE,
                 check.names = FALSE)
  if (nrow(df) == 0) stop("The table is empty.")
  df
}

# ---- 1.1 Weighted factor rating ---------------------------------------
# df: Factor, Weight, Site1, Site2, ...
floc_factor_rating <- function(df) {
  w <- as.numeric(df[[2]])
  scores <- as.matrix(df[, -(1:2), drop = FALSE])
  storage.mode(scores) <- "double"
  weighted <- scores * w                       # every score x its factor weight
  detail <- data.frame(Factor = df[[1]], Weight = w, weighted, check.names = FALSE)
  totals <- colSums(weighted)
  rank_tab <- data.frame(Site = names(totals), `Weighted score` = totals,
                         check.names = FALSE, stringsAsFactors = FALSE)
  rank_tab <- rank_tab[order(-rank_tab$`Weighted score`), ]
  rank_tab <- cbind(Rank = seq_len(nrow(rank_tab)), rank_tab)
  list(detail = detail, ranking = rank_tab, weight_sum = sum(w))
}

# ---- 1.2 Break-even ----------------------------------------------------
# df: Site, Fixed, Variable
floc_crossovers <- function(df) {
  s <- as.character(df[[1]]); Fc <- as.numeric(df[[2]]); v <- as.numeric(df[[3]])
  out <- list()
  for (i in 1:(length(s) - 1)) for (j in (i + 1):length(s)) {
    q <- if (v[i] == v[j]) NA else (Fc[j] - Fc[i]) / (v[i] - v[j])
    out[[length(out) + 1]] <- data.frame(
      Sites = paste(s[i], "-", s[j]),
      `Crossover volume` = q,
      `Total cost there` = if (is.na(q)) NA else Fc[i] + v[i] * q,
      Note = if (is.na(q)) "parallel lines (no crossover)"
             else if (q < 0) "negative volume (not relevant)" else "",
      check.names = FALSE, stringsAsFactors = FALSE)
  }
  do.call(rbind, out)
}

# Volume ranges in which each site is the cheapest (lower envelope).
floc_cheapest_ranges <- function(df, qmax) {
  s <- as.character(df[[1]]); Fc <- as.numeric(df[[2]]); v <- as.numeric(df[[3]])
  cr <- floc_crossovers(df)$`Crossover volume`
  br <- sort(unique(c(0, cr[!is.na(cr) & cr > 0 & cr < qmax], qmax)))
  best <- sapply(seq_len(length(br) - 1), function(k) {
    q <- (br[k] + br[k + 1]) / 2
    s[which.min(Fc + v * q)]
  })
  # merge neighbouring intervals with the same site
  from <- br[1]; rows <- list()
  for (k in seq_along(best)) {
    if (k == length(best) || best[k + 1] != best[k]) {
      rows[[length(rows) + 1]] <- data.frame(`From volume` = from, `To volume` = br[k + 1],
                                             `Cheapest site` = best[k], check.names = FALSE)
      from <- br[k + 1]
    }
  }
  do.call(rbind, rows)
}

# ---- 1.3 Load-distance and centre of gravity ---------------------------
floc_dist <- function(x1, y1, x2, y2, type) {
  if (type == "rect") abs(x1 - x2) + abs(y1 - y2) else sqrt((x1 - x2)^2 + (y1 - y2)^2)
}

floc_gravity <- function(x, y, l) c(x = sum(l * x) / sum(l), y = sum(l * y) / sum(l))

# pts: Name, x, y, load    cand: Site, x, y
# cog_digits: round the centre of gravity before computing its ld score (NA = no rounding)
floc_load_distance <- function(pts, cand, type, cog_digits = NA) {
  pn <- as.character(pts[[1]])
  px <- as.numeric(pts[[2]]); py <- as.numeric(pts[[3]]); l <- as.numeric(pts[[4]])
  cx <- as.numeric(cand[[2]]); cy <- as.numeric(cand[[3]])
  # every cell = load x distance from the candidate to that point
  detail <- t(sapply(seq_along(cx), function(s) l * floc_dist(px, py, cx[s], cy[s], type)))
  if (length(cx) == 1) detail <- matrix(detail, nrow = 1)
  colnames(detail) <- paste0(pn, " (", l, ")")
  ld <- rowSums(detail)
  tab <- data.frame(Site = as.character(cand[[1]]), x = cx, y = cy, detail,
                    `ld score` = ld, check.names = FALSE)
  tab$Best <- ifelse(abs(ld - min(ld)) < 1e-9, "<< lowest", "")
  # centre of gravity table: l, x, l*x, y, l*y
  g <- floc_gravity(px, py, l)
  if (!is.na(cog_digits)) g <- round(g, cog_digits)
  cog_tab <- data.frame(Point = pn, l = l, x = px, `l*x` = l * px, y = py, `l*y` = l * py,
                        check.names = FALSE)
  cog_tab <- rbind(cog_tab, data.frame(Point = "Total", l = sum(l), x = NA, `l*x` = sum(l * px),
                                       y = NA, `l*y` = sum(l * py), check.names = FALSE))
  d_g <- floc_dist(px, py, g[["x"]], g[["y"]], type)
  cog_ld <- data.frame(Point = pn, l = l, `|x - x*|` = abs(px - g[["x"]]),
                       `|y - y*|` = abs(py - g[["y"]]), d = d_g, `l*d` = l * d_g,
                       check.names = FALSE)
  cog_ld <- rbind(cog_ld, data.frame(Point = "Total", l = NA, `|x - x*|` = NA, `|y - y*|` = NA,
                                     d = NA, `l*d` = sum(l * d_g), check.names = FALSE))
  list(table = tab, gravity = g, cog_table = cog_tab, cog_ld = cog_ld,
       gravity_ld = sum(l * d_g))
}

# ---- 1.4 Single new facility -------------------------------------------
# Weighted median of one coordinate. Returns the sorted table and the optimum.
floc_weighted_median <- function(coord, w, names) {
  o <- order(coord)
  tab <- data.frame(Point = names[o], Coordinate = coord[o], Weight = w[o],
                    `Cumulative weight` = cumsum(w[o]), check.names = FALSE)
  half <- sum(w) / 2
  k <- which(tab$`Cumulative weight` >= half - 1e-9)[1]
  if (abs(tab$`Cumulative weight`[k] - half) < 1e-9 && k < nrow(tab)) {
    # exactly half: every point between two coordinates is optimal
    lo <- tab$Coordinate[k]; hi <- tab$Coordinate[k + 1]
    text <- if (lo == hi) as.character(lo) else paste0("any value in [", lo, ", ", hi, "]")
    opt <- lo
  } else {
    opt <- tab$Coordinate[k]; text <- as.character(opt)
  }
  tab$Optimal <- ""
  tab$Optimal[k] <- "<< optimum"
  list(table = tab, optimum = opt, text = text, half = half)
}

# Total weighted rectilinear distance f(x, y).
floc_rect_cost <- function(x0, y0, x, y, w) sum(w * (abs(x - x0) + abs(y - y0)))

# Table of one Weiszfeld step from (x0, y0): d_i, g_i = w_i / d_i, a_i*g_i, b_i*g_i.
floc_weiszfeld_step <- function(x0, y0, x, y, w, names) {
  d <- sqrt((x - x0)^2 + (y - y0)^2); g <- w / d
  tab <- data.frame(Point = names, a = x, b = y, w = w, d = d, `g = w/d` = g,
                    `a*g` = x * g, `b*g` = y * g, check.names = FALSE)
  rbind(tab, data.frame(Point = "Sum", a = NA, b = NA, w = NA, d = NA, `g = w/d` = sum(g),
                        `a*g` = sum(x * g), `b*g` = sum(y * g), check.names = FALSE))
}

# Weiszfeld iterations for the Euclidean minisum problem.
floc_weiszfeld <- function(x, y, w, tol = 1e-4, max_iter = 100) {
  g <- floc_gravity(x, y, w)
  cx <- g[["x"]]; cy <- g[["y"]]
  cost <- function(a, b) sum(w * sqrt((x - a)^2 + (y - b)^2))
  rows <- list(data.frame(Iteration = 0L, x = cx, y = cy, Cost = cost(cx, cy), Change = NA))
  for (k in 1:max_iter) {
    d <- sqrt((x - cx)^2 + (y - cy)^2)
    if (any(d < 1e-12)) break     # on top of an existing point: formula undefined, stop
    nx <- sum(w * x / d) / sum(w / d)
    ny <- sum(w * y / d) / sum(w / d)
    ch <- sqrt((nx - cx)^2 + (ny - cy)^2)
    cx <- nx; cy <- ny
    rows[[length(rows) + 1]] <- data.frame(Iteration = as.integer(k), x = cx, y = cy,
                                           Cost = cost(cx, cy), Change = ch)
    if (ch < tol) break
  }
  do.call(rbind, rows)
}


# ---------------------------------------------------------------------
# 2) SCREEN (UI)
# ---------------------------------------------------------------------
facility_location_ui <- function(id) {
  ns <- NS(id)
  tagList(
  h2("Facility Location"),
  p("Compare candidate sites and find the best location for a single new facility."),
  tabsetPanel(
    # ---- Factor rating + break-even ----
    tabPanel("Factor rating & break-even",
      sidebarLayout(
        sidebarPanel(
          h4("(i) Weighted factor rating"),
          textAreaInput(ns("fr_table"), "Factor, Weight, then one column per site",
                        "Factor, Weight, The Neighborhood, Sesame Street, Ronald's Playhouse\nMaterial supply, 0.1, 5, 9, 8\nQuality of life, 0.2, 9, 8, 4\nMild climate, 0.3, 10, 6, 8\nLabor skills, 0.4, 3, 4, 7",
                        rows = 6),
          helpText("Weights can add up to 1 or to 100. Example data: cookie factory (Ronald's Playhouse, 6.8)."),
          hr(),
          h4("(ii) Break-even"),
          textAreaInput(ns("be_table"), "Site, Fixed cost, Variable cost per unit",
                        "Site, Fixed, Variable\nAkron, 30000, 75\nBowling Green, 60000, 45\nChicago, 110000, 25",
                        rows = 5),
          numericInput(ns("be_qmax"), "Largest volume on the graph", value = 4000, min = 1),
          numericInput(ns("be_q"), "Expected volume", value = 2000, min = 0),
          numericInput(ns("be_price"), "Price per unit (optional, 0 = skip profit)", value = 120, min = 0),
          helpText("Example data: AC Delco (Bowling Green at 2,000 cases, profit $90,000).")
        ),
        mainPanel(
          h4("Weighted scores (weight x score)"),
          tableOutput(ns("fr_detail")),
          h4("Ranking of the sites"),
          tableOutput(ns("fr_rank")),
          textOutput(ns("fr_note")),
          hr(),
          plotOutput(ns("be_plot"), height = "380px"),
          h4("Crossover volumes"),
          tableOutput(ns("be_cross")),
          h4("Cheapest site by volume range"),
          tableOutput(ns("be_ranges")),
          h4(textOutput(ns("be_best")))
        )
      )
    ),
    # ---- Load-distance + centre of gravity ----
    tabPanel("Load-distance & centre of gravity",
      sidebarLayout(
        sidebarPanel(
          textAreaInput(ns("ld_pts"), "Existing points (Name, x, y, Load)",
                        "Name, x, y, Load\nCincinnati, 11, 6, 15\nDayton, 6, 10, 20\nCleveland, 14, 12, 30\nToledo, 9, 12, 25\nLima, 13, 8, 40",
                        rows = 7),
          checkboxInput(ns("ld_same"), "Use the existing points as the candidate sites", TRUE),
          conditionalPanel(
            condition = "!input.ld_same", ns = ns,
            textAreaInput(ns("ld_cand"), "Candidate sites (Site, x, y)",
                          "Site, x, y\nS1, 10, 8\nS2, 12, 10", rows = 5)
          ),
          radioButtons(ns("ld_type"), "Distance",
                       choices = c("Rectilinear" = "rect", "Euclidean" = "eucl")),
          checkboxInput(ns("ld_round"), "Round the centre of gravity to 1 decimal (as in the slides)", FALSE),
          helpText("Example data: new plant, two suppliers and three markets (Lima, ld = 590).")
        ),
        mainPanel(
          h4("Load-distance score of each candidate site"),
          p("Each cell = load x distance between the candidate and that point."),
          tableOutput(ns("ld_table")),
          h4("Centre of gravity"),
          tableOutput(ns("ld_cog")),
          h4(textOutput(ns("ld_gravity"))),
          h4("Load-distance score at the centre of gravity"),
          tableOutput(ns("ld_cog_ld")),
          plotOutput(ns("ld_plot"), height = "380px")
        )
      )
    ),
    # ---- Single new facility ----
    tabPanel("Single new facility",
      sidebarLayout(
        sidebarPanel(
          textAreaInput(ns("sf_pts"), "Existing facilities (Name, x, y, Weight)",
                        "Name, x, y, Weight\nBusiness, 5, 13, 31\nEducation, 8, 18, 28\nEngineering, 0, 0, 19\nHumanities, 6, 3, 53\nLaw, 14, 20, 32\nScience, 10, 12, 41",
                        rows = 8),
          helpText("Example data: University of the Far West (rectilinear (6, 12), f = 1,781;",
                   "Euclidean converges to (8.621, 11.907))."),
          numericInput(ns("sf_tol"), "Stop Weiszfeld when the move is smaller than", value = 0.0001, min = 0),
          numericInput(ns("sf_iter"), "Maximum number of iterations", value = 100, min = 1, step = 1)
        ),
        mainPanel(
          h3("Rectilinear distance - weighted median"),
          textOutput(ns("sf_half")),
          fluidRow(
            column(6, h4("x coordinates"), tableOutput(ns("sf_x"))),
            column(6, h4("y coordinates"), tableOutput(ns("sf_y")))
          ),
          h4(textOutput(ns("sf_rect"))),
          hr(),
          h3("Euclidean distance - Weiszfeld iterations"),
          p("Starting point: centre of gravity (iteration 0)."),
          h4("First iteration in detail"),
          tableOutput(ns("sf_step1")),
          textOutput(ns("sf_step1_txt")),
          h4("All iterations"),
          tableOutput(ns("sf_weis")),
          h4(textOutput(ns("sf_eucl"))),
          plotOutput(ns("sf_plot"), height = "380px")
        )
      )
    )
  )
  )
}


# ---------------------------------------------------------------------
# 3) CALCULATIONS ON THE SCREEN (SERVER)
# ---------------------------------------------------------------------
facility_location_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    # ---- Weighted factor rating ----
    fr <- reactive({
      df <- floc_parse_table(input$fr_table)
      validate(need(ncol(df) >= 3, "Need: Factor, Weight and at least one site column."))
      floc_factor_rating(df)
    })
    output$fr_detail <- renderTable(fr()$detail, digits = 2)
    output$fr_rank   <- renderTable(fr()$ranking, digits = 2)
    output$fr_note   <- renderText({
      ws <- fr()$weight_sum
      best <- paste0("Preferred site: ", fr()$ranking$Site[1], " (largest weighted score).")
      if (abs(ws - 1) > 1e-6 && abs(ws - 100) > 1e-6)
        paste(best, "Note: the weights add up to", round(ws, 3), "- usually they add up to 1 or 100.")
      else best
    })

    # ---- Break-even ----
    be <- reactive({
      df <- floc_parse_table(input$be_table)
      validate(need(ncol(df) >= 3, "Need: Site, Fixed, Variable"))
      validate(need(nrow(df) >= 2, "Enter at least two sites."))
      df
    })
    output$be_plot <- renderPlot({
      df <- be(); q <- c(0, input$be_qmax)
      Fc <- as.numeric(df[[2]]); v <- as.numeric(df[[3]])
      cols <- seq_len(nrow(df)) + 1
      plot(NA, xlim = q, ylim = c(0, max(Fc + v * input$be_qmax)),
           xlab = "Volume (Q)", ylab = "Total cost", main = "Total cost lines: TC = F + v x Q")
      for (i in seq_len(nrow(df))) abline(a = Fc[i], b = v[i], col = cols[i], lwd = 2)
      cr <- floc_crossovers(df)
      ok <- !is.na(cr$`Crossover volume`) & cr$`Crossover volume` >= 0
      points(cr$`Crossover volume`[ok], cr$`Total cost there`[ok], pch = 19)
      abline(v = input$be_q, lty = 2, col = "grey40")
      legend("topleft", legend = df[[1]], col = cols, lwd = 2, bty = "n")
    })
    output$be_cross  <- renderTable(floc_crossovers(be()), digits = 2)
    output$be_ranges <- renderTable(floc_cheapest_ranges(be(), input$be_qmax), digits = 2)
    output$be_best   <- renderText({
      df <- be(); q <- input$be_q
      tc <- as.numeric(df[[2]]) + as.numeric(df[[3]]) * q
      k <- which.min(tc)
      txt <- paste0("At volume ", q, " the cheapest site is ", df[[1]][k],
                    " (total cost ", format(round(tc[k], 2), big.mark = ","), ").")
      if (isTRUE(input$be_price > 0))
        txt <- paste0(txt, " Profit = ", input$be_price, " x ", q, " - ",
                      format(round(tc[k], 2), big.mark = ","), " = ",
                      format(round(input$be_price * q - tc[k], 2), big.mark = ","), ".")
      txt
    })

    # ---- Load-distance ----
    ld <- reactive({
      pts <- floc_parse_table(input$ld_pts)
      validate(need(ncol(pts) >= 4, "Existing points need: Name, x, y, Load"))
      cand <- if (isTRUE(input$ld_same)) pts[, 1:3] else floc_parse_table(input$ld_cand)
      validate(need(ncol(cand) >= 3, "Candidate sites need: Site, x, y"))
      list(pts = pts, cand = cand,
           res = floc_load_distance(pts, cand, input$ld_type,
                                    cog_digits = if (isTRUE(input$ld_round)) 1 else NA))
    })
    output$ld_table <- renderTable(ld()$res$table, digits = 2)
    output$ld_cog    <- renderTable(ld()$res$cog_table, digits = 2, na = "")
    output$ld_cog_ld <- renderTable(ld()$res$cog_ld, digits = 2, na = "")
    output$ld_gravity <- renderText({
      r <- ld()$res
      paste0("Centre of gravity: (", round(r$gravity["x"], 3), ", ", round(r$gravity["y"], 3),
             ")  -  its load-distance score: ", round(r$gravity_ld, 2))
    })
    output$ld_plot <- renderPlot({
      p <- ld()$pts; c <- ld()$cand; g <- ld()$res$gravity
      xs <- c(p[[2]], c[[2]], g["x"]); ys <- c(p[[3]], c[[3]], g["y"])
      plot(p[[2]], p[[3]], pch = 19, cex = 1 + 2 * p[[4]] / max(p[[4]]), col = "steelblue",
           xlim = range(xs) + c(-1, 1), ylim = range(ys) + c(-1, 1),
           xlab = "x", ylab = "y", main = "Existing points (size = load), candidates and gravity")
      text(p[[2]], p[[3]], p[[1]], pos = 3)
      points(c[[2]], c[[3]], pch = 17, cex = 1.6, col = "darkorange")
      text(c[[2]], c[[3]], c[[1]], pos = 1)
      points(g["x"], g["y"], pch = 4, cex = 2, lwd = 3, col = "red")
      legend("topleft", c("Existing point", "Candidate site", "Centre of gravity"),
             pch = c(19, 17, 4), col = c("steelblue", "darkorange", "red"), bty = "n")
    })

    # ---- Single new facility ----
    sf <- reactive({
      df <- floc_parse_table(input$sf_pts)
      validate(need(ncol(df) >= 4, "Need: Name, x, y, Weight"))
      nm <- as.character(df[[1]]); x <- as.numeric(df[[2]]); y <- as.numeric(df[[3]])
      w <- as.numeric(df[[4]])
      list(df = df,
           mx = floc_weighted_median(x, w, nm),
           my = floc_weighted_median(y, w, nm),
           weis = floc_weiszfeld(x, y, w, tol = input$sf_tol, max_iter = input$sf_iter))
    })
    output$sf_half <- renderText(paste("Half of the total weight:", sf()$mx$half))
    output$sf_x <- renderTable(sf()$mx$table, digits = 2)
    output$sf_y <- renderTable(sf()$my$table, digits = 2)
    output$sf_rect <- renderText({
      r <- sf()
      df <- r$df
      f <- floc_rect_cost(r$mx$optimum, r$my$optimum, as.numeric(df[[2]]), as.numeric(df[[3]]),
                          as.numeric(df[[4]]))
      paste0("Optimal location: x = ", r$mx$text, ",  y = ", r$my$text,
             "   -   total weighted distance f = ", format(round(f, 2), big.mark = ","))
    })
    output$sf_weis <- renderTable(sf()$weis, digits = 4)
    output$sf_step1 <- renderTable({
      r <- sf(); df <- r$df
      floc_weiszfeld_step(r$weis$x[1], r$weis$y[1], as.numeric(df[[2]]), as.numeric(df[[3]]),
                          as.numeric(df[[4]]), as.character(df[[1]]))
    }, digits = 3, na = "")
    output$sf_step1_txt <- renderText({
      w <- sf()$weis
      if (nrow(w) < 2) return("The start point is an existing facility; the formula cannot be used.")
      paste0("Start (x0, y0) = (", round(w$x[1], 3), ", ", round(w$y[1], 3), ").  ",
             "x1 = sum(a*g) / sum(g) = ", round(w$x[2], 3), ",  y1 = sum(b*g) / sum(g) = ", round(w$y[2], 3))
    })
    output$sf_eucl <- renderText({
      w <- sf()$weis; last <- w[nrow(w), ]
      paste0("Euclidean solution after ", last$Iteration, " iterations: (",
             round(last$x, 4), ", ", round(last$y, 4), "),  cost = ", round(last$Cost, 4))
    })
    output$sf_plot <- renderPlot({
      r <- sf(); df <- r$df; w <- r$weis
      plot(df[[2]], df[[3]], pch = 19, col = "steelblue", cex = 1.5,
           xlim = range(df[[2]]) + c(-1, 1), ylim = range(df[[3]]) + c(-1, 2),
           xlab = "x", ylab = "y", main = "Existing facilities and solutions")
      text(df[[2]], df[[3]], df[[1]], pos = 3)
      lines(w$x, w$y, type = "o", col = "red", pch = 20)
      points(r$mx$optimum, r$my$optimum, pch = 15, cex = 2, col = "darkgreen")
      legend("topleft", c("Existing facility", "Weiszfeld path (Euclidean)", "Rectilinear optimum"),
             pch = c(19, 20, 15), col = c("steelblue", "red", "darkgreen"), bty = "n")
    })
  })
}
