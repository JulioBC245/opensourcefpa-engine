# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-runway.R — Cash runway (Trésorerie): months until the floor, DSO lever.
# LAST CHANGE: 2026-12-01
#
# Same arithmetic as the website calculator: 30-day months, amounts to the cent.
# This is not fpa_build_wc(). That function uses the calendar length of the month.

FPA_TRESO_DSO_OFFSET <- -5

fpa_treso_cents <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  if (!length(x) || !is.finite(x[[1]])) return(NA_real_)
  x <- x[[1]]
  s <- if (x < 0) -1 else 1
  s * floor(abs(x) * 100 + 1e-7 + 0.5)
}

fpa_treso_js_round <- function(x) floor(as.numeric(x) + 0.5)

fpa_treso_runway <- function(start_c, flow_c, floor_c) {
  start_c <- as.numeric(start_c)[[1]]
  flow_c <- as.numeric(flow_c)[[1]]
  floor_c <- as.numeric(floor_c)[[1]]
  if (start_c < floor_c) return(0L)
  if (flow_c >= 0) return(NULL)
  as.integer(floor((start_c - floor_c) / -flow_c) + 1)
}

#' Six inputs in euros and days. Same object shape as the website tresoCompute.
fpa_treso_compute <- function(bank, flow, floor, dso_cur, dso_new, sales) {
  bank_c <- fpa_treso_cents(bank)
  flow_c <- fpa_treso_cents(flow)
  floor_c <- fpa_treso_cents(floor)
  sales_n <- suppressWarnings(as.numeric(sales))[[1]]
  dso_cur_n <- suppressWarnings(as.numeric(dso_cur))[[1]]
  dso_new_n <- suppressWarnings(as.numeric(dso_new))[[1]]
  ar_cur <- fpa_treso_cents(sales_n * dso_cur_n / 30)
  ar_new <- fpa_treso_cents(sales_n * dso_new_n / 30)
  release <- ar_cur - ar_new
  start <- bank_c + release
  month <- fpa_treso_runway(start, flow_c, floor_c)
  before <- fpa_treso_runway(bank_c, flow_c, floor_c)
  month_n <- if (is.null(month)) 0L else as.integer(month)
  before_n <- if (is.null(before)) 0L else as.integer(before)
  n <- as.integer(min(120, max(12, month_n + 1L, before_n + 1L)))
  t <- 0:n
  list(
    bank = bank_c / 100,
    flow = flow_c / 100,
    floor = floor_c / 100,
    ar_cur = ar_cur / 100,
    ar_new = ar_new / 100,
    release = release / 100,
    start = start / 100,
    month = month,
    before = before,
    n = n,
    cash = (start + t * flow_c) / 100,
    cash_before = (bank_c + t * flow_c) / 100,
    cash_at_month = if (is.null(month)) NULL else (start + month * flow_c) / 100,
    already = start < floor_c,
    never = start >= floor_c && flow_c >= 0
  )
}

fpa_treso_nice_ceil <- function(v) {
  v <- as.numeric(v)[[1]]
  if (!is.finite(v) || !(v > 0)) return(1000)
  p <- 10 ^ floor(log10(v))
  steps <- c(1, 1.2, 1.5, 2, 2.5, 3, 4, 5, 6, 8, 10)
  for (s in steps) if (v <= s * p + 1e-9) return(s * p)
  10 * p
}

#' Pixel geometry of the website chart. W, H and pad match the page defaults.
fpa_treso_chart_geom <- function(res, w = 360, h = 230, pad = list(l = 42, r = 14, t = 16, b = 40)) {
  burn <- -res$flow
  range <- fpa_treso_nice_ceil(max(2 * abs(burn), 1000))
  y_min <- -range / 4
  y_max <- range
  month_n <- if (is.null(res$month)) 0 else res$month
  before_n <- if (is.null(res$before)) 0 else res$before
  x_max <- fpa_treso_nice_ceil(max(12, 1.5 * max(month_n, before_n)))
  plot_w <- w - pad$l - pad$r
  plot_h <- h - pad$t - pad$b
  x_at <- function(m) pad$l + min(m, x_max) / x_max * plot_w
  y_at <- function(v) pad$t + (1 - (v - y_min) / (y_max - y_min)) * plot_h
  curve <- function(start_eur) {
    y0 <- floor(y_at(0)) - 1
    if (pad$t > y0) return(matrix(numeric(0), ncol = 2))
    pys <- seq.int(as.integer(pad$t), as.integer(y0))
    pts <- lapply(pys, function(py) {
      b <- y_max - (py - pad$t) / plot_h * (y_max - y_min)
      m <- fpa_treso_runway(
        fpa_treso_js_round(start_eur * 100),
        -fpa_treso_js_round(b * 100),
        fpa_treso_js_round(res$floor * 100)
      )
      c(x_at(if (is.null(m)) x_max else m), py)
    })
    do.call(rbind, pts)
  }
  if (isTRUE(res$already)) {
    point <- list(kind = "already", x = x_at(0), y = y_at(max(burn, y_min)), month = 0L, burn = burn)
  } else if (isTRUE(res$never)) {
    point <- list(kind = "never", x = x_at(x_max), y = y_at(max(burn, y_min)), month = NULL, burn = burn)
  } else {
    point <- list(
      kind = "runway", x = x_at(res$month), y = y_at(burn),
      month = res$month, burn = burn, clipped = isTRUE(res$month > x_max)
    )
  }
  point_before <- NULL
  if (res$release != 0 && burn > 0 && !is.null(res$before)) {
    point_before <- list(x = x_at(res$before), y = y_at(burn), month = res$before)
  }
  list(
    x_max = x_max, y_min = y_min, y_max = y_max, range = range,
    zero_y = y_at(0), bottom_y = y_at(y_min), left_x = x_at(0), right_x = x_at(x_max),
    after = curve(res$start),
    before = if (res$release != 0) curve(res$bank) else NULL,
    point = point, point_before = point_before
  )
}

fpa_treso_limits <- function(key) {
  switch(key,
    bank = c(-10000000, 100000000),
    flow = c(-10000000, 10000000),
    floor = c(-10000000, 100000000),
    dso_cur = c(0, 120),
    dso_new = c(0, 120),
    sales = c(0, 100000000),
    c(NA_real_, NA_real_)
  )
}

fpa_treso_clamp <- function(key, value) {
  lim <- fpa_treso_limits(key)
  value <- as.numeric(value)[[1]]
  if (!is.finite(value)) return(NA_real_)
  if (value < lim[[1]]) return(lim[[1]])
  if (value > lim[[2]]) return(lim[[2]])
  value
}

#' Typed amount or day count. NULL when the text is not a number.
fpa_treso_parse <- function(key, raw) {
  if (is.null(raw) || !length(raw)) return(NULL)
  s <- tolower(trimws(as.character(raw[[1]])))
  if (!nzchar(s)) return(NULL)
  s <- gsub("[\u00a0\u202f€[:space:]]", "", s, perl = TRUE)
  s <- sub("(jours?|days?|[jd])$", "", s, perl = TRUE)
  s <- gsub("\u2212", "-", s, fixed = TRUE)
  s <- gsub(",", ".", s, fixed = TRUE)
  mult <- 1
  if (grepl("k$", s)) {
    mult <- 1000
    s <- sub("k$", "", s)
  }
  if (!grepl("^[+-]?(\\d+(\\.\\d+)?|\\.\\d+)$", s, perl = TRUE)) return(NULL)
  v <- as.numeric(s) * mult
  if (key %in% c("dso_cur", "dso_new")) v <- fpa_treso_js_round(v)
  v
}

fpa_treso_format_money <- function(n, lang = "fr", signed = FALSE) {
  n <- suppressWarnings(as.numeric(n))
  if (!length(n) || !is.finite(n[[1]])) return("")
  n <- n[[1]]
  neg <- n < 0
  pos <- n > 0
  n <- abs(n)
  whole <- abs(n - round(n)) < 0.005
  if (whole) {
    txt <- format(round(n), big.mark = if (identical(lang, "en")) "," else "\u202f", scientific = FALSE, trim = TRUE)
  } else {
    txt <- format(
      round(n, 2), nsmall = 2,
      big.mark = if (identical(lang, "en")) "," else "\u202f",
      decimal.mark = if (identical(lang, "en")) "." else ",",
      scientific = FALSE, trim = TRUE
    )
  }
  body <- if (identical(lang, "en")) paste0("€", txt) else paste0(txt, " €")
  if (neg) return(paste0("\u2212", body))
  if (signed && pos) return(paste0("+", body))
  body
}

fpa_treso_opening_cash <- function(opening) {
  if (is.null(opening) || !length(opening)) return(NA_real_)
  nms <- names(opening)
  if (is.null(nms) || !any(toupper(nms) == "CASH")) return(NA_real_)
  fpa_open_num(opening, "CASH", default = NA_real_)
}

fpa_treso_num_at <- function(df, period, col) {
  if (is.null(df) || !nrow(df) || !(col %in% names(df)) || !nzchar(period %||% "")) return(NA_real_)
  hit <- df[as.character(df$periode) == period, , drop = FALSE]
  if (!nrow(hit)) return(NA_real_)
  v <- suppressWarnings(as.numeric(hit[[col]][[1]]))
  if (!is.finite(v)) NA_real_ else v
}

#' Prefill from an fpa_run() result or from the loaded Shiny pack.
#' Missing inputs stay NA. The website example figures are never filled in.
fpa_treso_map <- function(source) {
  source <- source %||% list()
  config <- source$config %||% NULL
  if (!is.null(source$finance)) {
    pnl <- source$finance$pnl
    cash <- source$finance$cash
    status <- source$finance$period_status
    opening <- source$opening
    assum <- source$assumptions
  } else {
    pnl <- source$pnl
    cash <- source$cash
    status <- source$period_status
    opening <- source$opening
    assum <- source$assumptions
  }
  if (is.null(opening) && !is.null(config)) {
    opening <- tryCatch({
      rd <- fpa_read_financial_source(config, "opening_bs")
      if (isTRUE(rd$ok)) fpa_mapped_to_bs_vec(rd$mapped) else NULL
    }, error = function(e) NULL)
  }
  if (is.null(assum) && !is.null(config)) {
    assum <- tryCatch(fpa_read_assumptions(config), error = function(e) NULL)
  }
  opening_cash <- fpa_treso_opening_cash(opening)
  closed <- ""
  if (is.data.frame(status) && nrow(status) && all(c("periode", "status") %in% names(status))) {
    closed <- tryCatch(as.character(fpa_health_closed_month(status) %||% ""), error = function(e) "")
  }
  bank <- NA_real_
  flow <- NA_real_
  sales <- NA_real_
  bank_from <- ""
  if (nzchar(closed)) {
    close_v <- fpa_treso_num_at(cash, closed, "cash_close")
    flow_v <- fpa_treso_num_at(cash, closed, "delta_cash")
    sales_v <- fpa_treso_num_at(pnl, closed, "REV")
    if (is.finite(close_v)) {
      bank <- close_v
      bank_from <- "close"
    }
    if (is.finite(flow_v)) flow <- flow_v
    if (is.finite(sales_v)) sales <- sales_v
  }
  if (!is.finite(bank) && is.finite(opening_cash)) {
    bank <- opening_cash
    bank_from <- "open"
  }
  dso <- NA_real_
  wide <- if (is.list(assum)) assum$wide else NULL
  mech <- !is.null(config) && isTRUE(fpa_mechanism_on(config, "dso_dpo_dio"))
  if (mech && nzchar(closed) && is.data.frame(wide) && "dso" %in% names(wide)) {
    dso <- tryCatch(
      fpa_assumption_num(wide, closed, "dso", default = NA_real_),
      error = function(e) NA_real_
    )
    if (!is.finite(dso)) dso <- NA_real_
  }
  floor <- 0
  if (!is.null(config)) {
    floor <- tryCatch(fpa_cash_floor_read(config), error = function(e) 0)
    if (!is.finite(floor)) floor <- 0
  }
  dso_new <- if (is.finite(dso)) fpa_treso_clamp("dso_new", dso + FPA_TRESO_DSO_OFFSET) else NA_real_
  missing <- character(0)
  if (!is.finite(bank)) missing <- c(missing, "bank")
  if (!is.finite(flow)) missing <- c(missing, "flow")
  if (!is.finite(sales)) missing <- c(missing, "sales")
  if (!is.finite(dso)) missing <- c(missing, "dso_cur")
  list(
    bank = bank, flow = flow, sales = sales, dso_cur = dso, floor = floor, dso_new = dso_new,
    period = closed, bank_from = bank_from, opening_cash = opening_cash, missing = missing
  )
}

fpa_treso_curve <- function(start_eur, floor, y_max, x_max) {
  burns <- seq(y_max, 0, length.out = 48)
  months <- vapply(burns, function(b) {
    m <- fpa_treso_runway(fpa_treso_cents(start_eur), fpa_treso_cents(-b), fpa_treso_cents(floor))
    if (is.null(m)) x_max else min(as.numeric(m), x_max)
  }, numeric(1))
  data.frame(month = months, burn = burns, stringsAsFactors = FALSE)
}

fpa_treso_plotly <- function(res) {
  if (!requireNamespace("plotly", quietly = TRUE)) return(NULL)
  g <- fpa_treso_chart_geom(res)
  after <- fpa_treso_curve(res$start, res$floor, g$y_max, g$x_max)
  p <- plotly::plot_ly()
  if (res$release != 0) {
    before <- fpa_treso_curve(res$bank, res$floor, g$y_max, g$x_max)
    p <- plotly::add_trace(
      p, data = before, x = ~month, y = ~burn, type = "scatter", mode = "lines",
      name = fpa_screen("runway_legend_before"),
      line = list(color = "#8a8175", dash = "dash", width = 2), hoverinfo = "skip"
    )
  }
  p <- plotly::add_trace(
    p, data = after, x = ~month, y = ~burn, type = "scatter", mode = "lines",
    name = fpa_screen("runway_legend_after"),
    line = list(color = "#1f4e5f", width = 2.5), hoverinfo = "skip"
  )
  px <- if (identical(g$point$kind, "never")) g$x_max else if (identical(g$point$kind, "already")) 0 else res$month
  py <- if (identical(g$point$kind, "runway")) -res$flow else max(-res$flow, g$y_min)
  p <- plotly::add_trace(
    p, x = px, y = py, type = "scatter", mode = "markers",
    name = fpa_screen("runway_point_runway", if (is.null(res$month)) "" else res$month),
    marker = list(size = 12, color = if (isTRUE(res$already)) "#8c3a3a" else "#1f4e5f"),
    hoverinfo = "skip", showlegend = FALSE
  )
  plotly::layout(
    p,
    xaxis = list(title = fpa_screen("runway_axis_time"), range = c(0, g$x_max), zeroline = FALSE),
    yaxis = list(title = fpa_screen("runway_axis_burn"), range = c(g$y_min, g$y_max), zeroline = TRUE, zerolinecolor = "#d6e1e5"),
    margin = list(l = 56, r = 12, t = 8, b = 44),
    legend = list(orientation = "h", x = 0, y = 1.12),
    paper_bgcolor = "#fff", plot_bgcolor = "#fff",
    shapes = list(list(
      type = "rect", xref = "x", yref = "y", x0 = 0, x1 = g$x_max, y0 = g$y_min, y1 = 0,
      fillcolor = "#f4f1ea", line = list(width = 0), layer = "below"
    ))
  )
}

fpa_treso_base_draw <- function(res) {
  g <- fpa_treso_chart_geom(res)
  after <- fpa_treso_curve(res$start, res$floor, g$y_max, g$x_max)
  op <- graphics::par(mar = c(4.2, 4.4, 0.6, 0.6))
  on.exit(graphics::par(op), add = TRUE)
  graphics::plot(
    NA, xlim = c(0, g$x_max), ylim = c(g$y_min, g$y_max),
    xlab = fpa_screen("runway_axis_time"), ylab = fpa_screen("runway_axis_burn"),
    bty = "n"
  )
  graphics::rect(0, g$y_min, g$x_max, 0, col = "#f4f1ea", border = NA)
  graphics::abline(h = 0, col = "#d6e1e5")
  if (res$release != 0) {
    before <- fpa_treso_curve(res$bank, res$floor, g$y_max, g$x_max)
    graphics::lines(before$month, before$burn, col = "#8a8175", lty = 2, lwd = 2)
  }
  graphics::lines(after$month, after$burn, col = "#1f4e5f", lwd = 2.5)
  px <- if (identical(g$point$kind, "never")) g$x_max else if (identical(g$point$kind, "already")) 0 else res$month
  py <- if (identical(g$point$kind, "runway")) -res$flow else max(-res$flow, g$y_min)
  graphics::points(px, py, pch = 16, cex = 1.6, col = if (isTRUE(res$already)) "#8c3a3a" else "#1f4e5f")
  invisible(g)
}
