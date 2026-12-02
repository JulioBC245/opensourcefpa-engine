# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-embauche.R — Hiring (Compte de résultat): employer cost and break-even month.
# LAST CHANGE: 2026-12-01
#
# Same arithmetic as the website calculator. Amounts are kept in cents inside
# the loops and returned in euros. Vectors are 1-based: index 1 is month 0.

FPA_EMBAUCHE_HORIZON <- 24L
FPA_EMBAUCHE_START_CUTOFF_DAY <- 15L

fpa_embauche_cents <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  if (!length(x) || !is.finite(x[[1]])) return(NA_real_)
  x <- x[[1]]
  s <- if (x < 0) -1 else 1
  s * floor(abs(x) * 100 + 1e-7 + 0.5)
}

fpa_embauche_js_round <- function(x) floor(as.numeric(x) + 0.5)

fpa_embauche_value_of <- function(kind, revenue_margin, savings) {
  if (identical(kind, "rev")) return(as.numeric(revenue_margin))
  if (identical(kind, "cost")) return(as.numeric(savings))
  0
}

fpa_embauche_compute <- function(gross, rate, ramp, margin, horizon = FPA_EMBAUCHE_HORIZON) {
  H <- as.integer(horizon)
  R <- max(1L, as.integer(fpa_embauche_js_round(ramp)))
  bp <- fpa_embauche_js_round(as.numeric(rate) * 100)
  annual_c <- fpa_embauche_cents(gross * (10000 + bp) / 10000)
  monthly_c <- fpa_embauche_cents(gross * (10000 + bp) / 10000 / 12)
  salary_m <- fpa_embauche_cents(gross / 12)
  salary_y <- fpa_embauche_cents(gross)
  margin_e <- numeric(H + 1L)
  contribution <- numeric(H + 1L)
  cum_cost <- numeric(H + 1L)
  cum_margin <- numeric(H + 1L)
  cum <- numeric(H + 1L)
  payback <- NULL
  cc <- 0
  cmg <- 0
  for (m in seq_len(H)) {
    mg <- fpa_embauche_cents(margin * min(1, m / R))
    cc <- cc + monthly_c
    cmg <- cmg + mg
    margin_e[[m + 1L]] <- mg / 100
    contribution[[m + 1L]] <- (mg - monthly_c) / 100
    cum_cost[[m + 1L]] <- cc / 100
    cum_margin[[m + 1L]] <- cmg / 100
    cum[[m + 1L]] <- (cmg - cc) / 100
    if (is.null(payback) && cmg - cc >= 0) payback <- m
  }
  list(
    horizon = H,
    ramp_months = R,
    annual_cost = annual_c / 100,
    monthly_cost = monthly_c / 100,
    salary_month = salary_m / 100,
    charges_month = (monthly_c - salary_m) / 100,
    salary_year = salary_y / 100,
    charges_year = (annual_c - salary_y) / 100,
    margin = margin_e,
    contribution = contribution,
    cum_cost = cum_cost,
    cum_margin = cum_margin,
    cum = cum,
    payback = payback,
    end_balance = cum[[H + 1L]]
  )
}

fpa_embauche_month_add <- function(ym, add) {
  p <- as.integer(strsplit(as.character(ym), "-", fixed = TRUE)[[1]])
  y <- p[[1]]
  mo <- p[[2]] - 1L + as.integer(add)
  y <- y + mo %/% 12L
  mo <- mo %% 12L
  sprintf("%04d-%02d", y, mo + 1L)
}

fpa_embauche_month_diff <- function(from, to) {
  a <- as.integer(strsplit(as.character(from), "-", fixed = TRUE)[[1]])
  b <- as.integer(strsplit(as.character(to), "-", fixed = TRUE)[[1]])
  (b[[1]] - a[[1]]) * 12L + (b[[2]] - a[[2]])
}

fpa_embauche_default_start <- function(now = Sys.time()) {
  lt <- as.POSIXlt(as.POSIXct(now), tz = "Europe/Paris")
  y <- lt$year + 1900L
  m <- lt$mon + 1L
  ym <- sprintf("%04d-%02d", y, m)
  if (lt$mday > FPA_EMBAUCHE_START_CUTOFF_DAY) fpa_embauche_month_add(ym, 1L) else ym
}

fpa_embauche_slider_months <- function(today_ym, n = 18L) {
  vapply(seq_len(as.integer(n)) - 1L, function(i) fpa_embauche_month_add(today_ym, i), character(1))
}

fpa_embauche_fy_impact <- function(res, start_ym) {
  p <- as.integer(strsplit(as.character(start_ym), "-", fixed = TRUE)[[1]])
  y0 <- p[[1]]
  n1 <- 13L - p[[2]]
  cost <- fpa_embauche_js_round(res$monthly_cost * 100)
  part <- function(year, from, to) {
    c <- 0
    g <- 0
    n <- 0L
    if (from <= to) {
      for (m in from:min(to, res$horizon)) {
        c <- c + cost
        g <- g + fpa_embauche_js_round(res$margin[[m + 1L]] * 100)
        n <- n + 1L
      }
    }
    list(year = year, months = n, cost = c / 100, margin = g / 100, net = (g - c) / 100)
  }
  list(
    cur = part(y0, 1L, n1),
    `next` = part(y0 + 1L, n1 + 1L, n1 + 12L),
    rest = part(y0 + 2L, n1 + 13L, res$horizon)
  )
}

fpa_embauche_window_outflow <- function(gross, rate, ramp, margin, start, from_ym, to_ym) {
  R <- max(1L, as.integer(fpa_embauche_js_round(ramp)))
  bp <- fpa_embauche_js_round(as.numeric(rate) * 100)
  cost <- fpa_embauche_cents(gross * (10000 + bp) / 10000 / 12)
  out <- 0
  ym <- from_ym
  guard <- 0L
  while (ym <= to_ym && guard < 48L) {
    k <- fpa_embauche_month_diff(start, ym) + 1L
    if (k >= 1L) out <- out + cost - fpa_embauche_cents(margin * min(1, k / R))
    ym <- fpa_embauche_month_add(ym, 1L)
    guard <- guard + 1L
  }
  out
}

fpa_embauche_suggest <- function(gross, rate, ramp, margin, today_ym) {
  ticks <- fpa_embauche_slider_months(today_ym, 18L)
  from <- ticks[[1]]
  to <- fpa_embauche_month_add(from, 11L)
  best <- ticks[[1]]
  best_out <- Inf
  outs <- numeric(length(ticks))
  for (i in seq_along(ticks)) {
    out <- fpa_embauche_window_outflow(gross, rate, ramp, margin, ticks[[i]], from, to)
    outs[[i]] <- out / 100
    if (out < best_out) {
      best_out <- out
      best <- ticks[[i]]
    }
  }
  list(month = best, from = from, to = to, win_out = best_out / 100, now_out = outs[[1]], ticks = ticks, outs = outs)
}

fpa_embauche_nice_ceil <- function(v) {
  if (!is.finite(v) || v <= 0) return(1000)
  p <- 10^floor(log10(v))
  steps <- c(1, 1.2, 1.5, 2, 2.5, 3, 4, 5, 6, 8, 10)
  for (s in steps) if (v <= s * p + 1e-9) return(s * p)
  10 * p
}

#' Hints from the user's files. Gross, rate and margin stay empty.
fpa_embauche_map <- function(source) {
  source <- source %||% list()
  config <- source$config %||% NULL
  if (!is.null(source$finance)) {
    pnl <- source$finance$pnl
    status <- source$finance$period_status
  } else {
    pnl <- source$pnl
    status <- source$period_status
  }
  empty <- list(
    gross = NA_real_, rate = NA_real_, margin = NA_real_, savings = NA_real_, kind = "",
    hint_payroll = NA_real_, hint_margin_rate = NA_real_, hint_year = "",
    headcount = NA_real_, missing = c("gross", "rate")
  )
  if (!is.data.frame(pnl) || !nrow(pnl) || !("periode" %in% names(pnl))) return(empty)
  closed <- pnl$periode
  if (is.data.frame(status) && all(c("periode", "status") %in% names(status))) {
    keep <- status$periode[status$status != "forecast"]
    closed <- intersect(as.character(pnl$periode), as.character(keep))
  }
  if (!length(closed)) return(empty)
  years <- substr(closed, 1L, 4L)
  full <- NULL
  for (y in unique(years)) {
    months <- closed[years == y]
    if (length(months) >= 12L) full <- y
  }
  if (!is.null(full)) {
    months <- closed[years == full]
    hint_year <- full
  } else {
    months <- tail(closed, 12L)
    hint_year <- paste(unique(substr(months, 1L, 4L)), collapse = "-")
  }
  sum_line <- function(id) {
    if (!(id %in% names(pnl))) return(NA_real_)
    rows <- pnl[as.character(pnl$periode) %in% months, id]
    vals <- suppressWarnings(as.numeric(rows))
    if (!any(is.finite(vals))) return(NA_real_)
    sum(vals, na.rm = TRUE)
  }
  pay <- sum_line("PAYROLL")
  rev <- sum_line("REV")
  cogs <- sum_line("COGS")
  heads <- NA_real_
  if (!is.null(config)) {
    path <- tryCatch(fpa_resolve_path(config, "ops_other", fpa_paths(config)), error = function(e) "")
    if (is.character(path) && length(path) == 1L && nzchar(path) && file.exists(path)) {
      vol <- tryCatch(utils::read.csv(path, stringsAsFactors = FALSE, fileEncoding = "UTF-8"), error = function(e) NULL)
      if (is.data.frame(vol) && all(c("periode", "effectif") %in% names(vol))) {
        hit <- suppressWarnings(as.numeric(vol$effectif[as.character(vol$periode) %in% months]))
        if (any(is.finite(hit))) heads <- mean(hit[is.finite(hit)])
      }
    }
  }
  hint_pay <- if (is.finite(pay) && is.finite(heads) && heads > 0) pay / heads else NA_real_
  hint_rate <- if (is.finite(rev) && rev > 0 && is.finite(cogs)) (rev - cogs) / rev else NA_real_
  empty$hint_payroll <- hint_pay
  empty$hint_margin_rate <- hint_rate
  empty$hint_year <- hint_year
  empty$headcount <- heads
  empty
}

fpa_embauche_plotly <- function(res) {
  if (!requireNamespace("plotly", quietly = TRUE) || is.null(res) || isTRUE(res$suppress_curve)) return(NULL)
  months <- 0:res$horizon
  df <- data.frame(month = months, cost = res$cum_cost, margin = res$cum_margin, stringsAsFactors = FALSE)
  pal <- fpa_plotly_colors()
  p <- plotly::plot_ly(df, height = 230)
  p <- plotly::add_trace(p, x = ~month, y = ~cost, type = "scatter", mode = "lines",
    name = fpa_screen("hire_legend_cost"),
    line = list(color = pal$outflow, width = 2), hoverinfo = "skip")
  p <- plotly::add_trace(p, x = ~month, y = ~margin, type = "scatter", mode = "lines",
    name = fpa_screen("hire_legend_margin"),
    line = list(color = pal$inflow, width = 2.4), hoverinfo = "skip")
  mk <- if (is.null(res$payback)) res$horizon else as.integer(res$payback)
  p <- plotly::add_trace(p, x = mk, y = res$cum[[mk + 1L]], type = "scatter", mode = "markers",
    marker = list(size = 11, color = if (is.null(res$payback)) pal$outflow else pal$inflow),
    showlegend = FALSE, hoverinfo = "skip")
  ticks <- fpa_treso_axis_ticks(0, max(df$cost, df$margin))
  fpa_plotly_layout(
    p,
    xaxis = list(title = fpa_screen("hire_axis_month"), range = c(0, res$horizon), dtick = 6),
    yaxis = list(title = "", range = c(0, max(ticks$vals)), tickmode = "array", tickvals = ticks$vals, ticktext = ticks$text),
    legend = list(orientation = "h", x = 0, y = -0.25),
    margin = list(l = 56, r = 8, t = 8, b = 48),
    paper_bgcolor = "#fff", plot_bgcolor = "#fff"
  )
}

fpa_embauche_chart_geom <- function(res) {
  top <- max(res$cum_cost[[res$horizon + 1L]], res$cum_margin[[res$horizon + 1L]])
  y_max <- fpa_embauche_nice_ceil(top)
  if (is.null(res$payback)) {
    marker <- list(month = res$horizon, crossed = FALSE, value = res$cum_margin[[res$horizon + 1L]])
  } else {
    marker <- list(month = as.integer(res$payback), crossed = TRUE, value = res$cum_margin[[res$payback + 1L]])
  }
  list(y_max = y_max, marker = marker)
}
