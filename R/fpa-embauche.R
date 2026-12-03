# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-embauche.R — Hiring (Compte de résultat): employer cost and break-even month.
# LAST CHANGE: 2026-12-02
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

#' The website embaucheChartGeom: points for both curves, the marker and the zero line, in SVG units.
fpa_embauche_chart_geom <- function(res, W = 360, Hpx = 220, pad = list(l = 48, r = 14, t = 28, b = 26)) {
  H <- res$horizon
  top <- max(res$cum_cost[[H + 1L]], res$cum_margin[[H + 1L]])
  y_max <- fpa_embauche_nice_ceil(top)
  plot_w <- W - pad$l - pad$r
  plot_h <- Hpx - pad$t - pad$b
  x_at <- function(m) pad$l + m / H * plot_w
  y_at <- function(v) pad$t + (1 - v / y_max) * plot_h
  m <- 0:H
  if (is.null(res$payback)) {
    marker <- list(
      month = H, x = x_at(H), y = y_at(res$cum_margin[[H + 1L]]), y_cost = y_at(res$cum_cost[[H + 1L]]),
      value = res$cum_margin[[H + 1L]], crossed = FALSE
    )
  } else {
    p <- as.integer(res$payback)
    marker <- list(month = p, x = x_at(p), y = y_at(res$cum_margin[[p + 1L]]), value = res$cum_margin[[p + 1L]], crossed = TRUE)
  }
  list(
    y_max = y_max, cost = cbind(x_at(m), y_at(res$cum_cost)), margin = cbind(x_at(m), y_at(res$cum_margin)),
    marker = marker, base_y = y_at(0), x_at0 = x_at(0), x_at_end = x_at(H)
  )
}

#' The website embaucheWindow: 24 calendar months from January of the current year, with two fiscal years.
#' inp: list(gross, rate, ramp, margin). Amounts in euros.
fpa_embauche_window <- function(inp, start, today_ym) {
  year <- as.integer(substr(as.character(today_ym), 1L, 4L))
  R <- max(1L, as.integer(fpa_embauche_js_round(inp$ramp)))
  bp <- fpa_embauche_js_round(as.numeric(inp$rate) * 100)
  cost <- fpa_embauche_cents(inp$gross * (10000 + bp) / 10000 / 12)
  salary <- fpa_embauche_cents(inp$gross / 12)
  fy <- lapply(c(year, year + 1L), function(y) list(year = y, salary = 0, charges = 0, cost = 0, margin = 0, net = 0, worst_hit = 0))
  months <- vector("list", 24L)
  for (w in 0:23) {
    ym <- fpa_embauche_month_add(sprintf("%04d-01", year), w)
    k <- fpa_embauche_month_diff(start, ym) + 1L
    row <- list(ym = ym, since_start = k, salary = 0, charges = 0, cost = 0, margin = 0, net = 0)
    if (k >= 1L) {
      row$salary <- salary
      row$charges <- cost - salary
      row$cost <- cost
      row$margin <- fpa_embauche_cents(inp$margin * min(1, k / R))
      row$net <- row$margin - row$cost
    }
    i <- if (w < 12L) 1L else 2L
    for (f in c("salary", "charges", "cost", "margin", "net")) fy[[i]][[f]] <- fy[[i]][[f]] + row[[f]]
    if (row$cost - row$margin > fy[[i]]$worst_hit) fy[[i]]$worst_hit <- row$cost - row$margin
    months[[w + 1L]] <- row
  }
  eur <- function(o) {
    for (key in names(o)) if (!key %in% c("ym", "since_start", "year")) o[[key]] <- o[[key]] / 100
    o
  }
  list(months = lapply(months, eur), fy = lapply(fy, eur))
}

#' Website example (EMBAUCHE_DEFAULTS). One hire stays one hire: never scaled to the company size.
FPA_EMBAUCHE_EXAMPLE <- list(gross = 42000, rate = 41, ramp = 4, margin = 12000, savings = 6000, kind = "rev")
FPA_EMBAUCHE_LIMITS <- list(gross = c(1000, 500000), rate = c(0, 80), margin = c(0, 1000000), savings = c(0, 1000000))

# ---- Screen pieces, built like the website page (same order, same sentences) ----

fpa_emw <- function(key, ...) fpa_screen(paste0("emw_", key), ...)

#' The website tk(): Sav for cost savings, Other for "neither", Unset then Other when nothing is chosen.
fpa_emw_tk <- function(key, kind, ...) {
  sfx <- switch(as.character(kind %||% "unset"), cost = "Sav", none = "Other", rev = character(0), c("Unset", "Other"))
  for (s in sfx) if (!is.null(fpa_copy[[paste0("emw_", key, s)]])) return(fpa_emw(paste0(key, s), ...))
  fpa_emw(key, ...)
}

fpa_emw_has_value <- function(kind) as.character(kind %||% "") %in% c("rev", "cost")

fpa_emw_months_txt <- function(n) fpa_emw(if (isTRUE(n == 1)) "monthOne" else "monthMany", n)

#' Cumulative cost and cumulative margin over 24 months, the website SVG.
fpa_emw_chart <- function(res, start_ym, kind, lang = fpa_lang_current()) {
  W <- FPA_EQW_W
  Hpx <- FPA_EQW_H
  pad <- FPA_EQW_PAD
  H <- res$horizon
  g <- fpa_embauche_chart_geom(res, W, Hpx, pad)
  h <- character(0)
  for (v in c(0, g$y_max / 2, g$y_max)) {
    y <- pad$t + (1 - v / g$y_max) * (Hpx - pad$t - pad$b)
    h <- c(h,
      fpa_eqw_sprintf('<line x1="%s" x2="%s" y1="%.1f" y2="%.1f" style="stroke:var(--eq-line)" stroke-width="1"/>', pad$l, W - pad$r, y, y),
      fpa_eqw_txt(pad$l - 6, y + 3.5, fpa_eqw_k(v, lang), anchor = "end"))
  }
  for (m in c(0L, 6L, 12L, 18L, 24L)) {
    x <- pad$l + m / H * (W - pad$l - pad$r)
    last <- m == H
    anchor <- if (last) "end" else "middle"
    h <- c(h,
      fpa_eqw_txt(x, pad$t - 9, if (last) paste(m, fpa_emw("chartMonths")) else as.character(m), anchor = anchor, size = 9),
      fpa_eqw_txt(x, Hpx - 8, fpa_eqw_month(fpa_embauche_month_add(start_ym, m), TRUE, lang), anchor = anchor))
  }
  h <- c(h, sprintf('<path d="%s" fill="none" style="stroke:var(--eq-out)" stroke-width="2"/>', fpa_eqw_path(g$cost)))
  if (!fpa_emw_has_value(kind)) {
    return(fpa_eqw_svg(paste(h, collapse = ""), fpa_emw("ariaChartCost", fpa_eqw_money(res$cum_cost[[H + 1L]], lang))))
  }
  h <- c(h, sprintf('<path d="%s" fill="none" style="stroke:var(--eq-in)" stroke-width="2.6"/>', fpa_eqw_path(g$margin)))
  mk <- g$marker
  if (isTRUE(mk$crossed)) {
    label <- fpa_emw("chartPayback", mk$month, fpa_eqw_month(fpa_embauche_month_add(start_ym, mk$month - 1L), TRUE, lang))
    right <- mk$x > W * 0.58
    h <- c(h,
      fpa_eqw_sprintf('<line x1="%.1f" x2="%.1f" y1="%.1f" y2="%.1f" style="stroke:var(--eq-in)" stroke-width="1" stroke-dasharray="3 3"/>', mk$x, mk$x, mk$y, g$base_y),
      fpa_eqw_sprintf('<circle cx="%.1f" cy="%.1f" r="5" style="fill:var(--eq-in)" stroke="#fff" stroke-width="2"/>', mk$x, mk$y),
      fpa_eqw_txt(if (right) mk$x - 8 else mk$x + 8, max(pad$t + 10, mk$y - 12), label,
        anchor = if (right) "end" else "start", size = 12, weight = 700, fill = "var(--eq-in)", halo = TRUE, id = "hirePayLab"))
    aria <- fpa_emw_tk("ariaPayback", kind, mk$month, fpa_eqw_money(mk$value, lang))
  } else {
    y1 <- min(mk$y, mk$y_cost)
    y2 <- max(mk$y, mk$y_cost)
    h <- c(h,
      fpa_eqw_sprintf('<line x1="%.1f" x2="%.1f" y1="%.1f" y2="%.1f" style="stroke:var(--eq-neg)" stroke-width="2"/>', mk$x, mk$x, y1, y2),
      fpa_eqw_sprintf('<circle cx="%.1f" cy="%.1f" r="4.5" fill="#fff" style="stroke:var(--eq-in)" stroke-width="2"/>', mk$x, mk$y),
      fpa_eqw_sprintf('<circle cx="%.1f" cy="%.1f" r="4.5" fill="#fff" style="stroke:var(--eq-out)" stroke-width="2"/>', mk$x, mk$y_cost),
      fpa_eqw_txt(mk$x - 10, max(pad$t + 10, y1 - 10), fpa_emw("chartNever"), anchor = "end", size = 12, weight = 700, fill = "var(--eq-neg)", halo = TRUE, id = "hirePayLab"))
    aria <- fpa_emw("ariaNever")
  }
  fpa_eqw_svg(paste(h, collapse = ""), fpa_emw_tk("ariaChart", kind, fpa_eqw_money(res$cum_cost[[H + 1L]], lang), fpa_eqw_money(res$cum_margin[[H + 1L]], lang), aria))
}

#' Net cash effect month by month (24 bars) and the fiscal-year table under it.
fpa_emw_strip <- function(win, start_ym, kind, lang = fpa_lang_current()) {
  W <- 360
  Hs <- 112
  padL <- 4
  padR <- 4
  padT <- 16
  padB <- 16
  nets <- vapply(win$months, function(m) m$net, 0)
  n <- length(nets)
  max_abs <- max(abs(nets))
  if (max_abs == 0) max_abs <- 1
  plot_h <- Hs - padT - padB
  zero_y <- padT + plot_h / 2
  slot <- (W - padL - padR) / n
  bw <- max(2, slot - 3)
  mid_x <- padL + slot * 12
  h <- c(
    sprintf('<line x1="%s" x2="%s" y1="%s" y2="%s" style="stroke:var(--eq-line)" stroke-width="1"/>', padL, W - padR, zero_y, zero_y),
    fpa_eqw_sprintf('<line x1="%.1f" x2="%.1f" y1="4" y2="%s" style="stroke:var(--eq-muted)" stroke-width="1" stroke-dasharray="3 3"/>', mid_x, mid_x, Hs - 4),
    fpa_eqw_txt(padL + 2, 11, as.character(win$fy[[1]]$year), weight = 700),
    fpa_eqw_txt(mid_x + 4, 11, as.character(win$fy[[2]]$year), weight = 700)
  )
  for (i in seq_len(n)) {
    m <- win$months[[i]]
    x <- padL + slot * (i - 1L) + (slot - bw) / 2
    hgt <- abs(m$net) / max_abs * (plot_h / 2)
    y <- if (m$net >= 0) zero_y - hgt else zero_y
    if (hgt > 0) {
      h <- c(h, fpa_eqw_sprintf('<rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" rx="1" style="fill:%s"/>', x, y, bw, max(0.5, hgt), if (m$net >= 0) "var(--eq-in)" else "var(--eq-neg)"))
    }
    if (identical(m$ym, start_ym)) {
      cx <- x + bw / 2
      h <- c(h, fpa_eqw_sprintf('<path d="M%.1f,%s L%.1f,%s L%.1f,%s Z" style="fill:var(--eq-in)"/>', cx - 4, Hs - 2, cx + 4, Hs - 2, cx, Hs - 9))
    }
  }
  fy <- win$fy
  aria <- fpa_emw("stripAria", fy[[1]]$year, fy[[2]]$year, fy[[1]]$year, fpa_eqw_signed(fy[[1]]$net, lang), fy[[2]]$year, fpa_eqw_signed(fy[[2]]$net, lang))
  svg <- sprintf('<svg class="fpa-eq-strip" role="img" aria-label="%s" viewBox="0 0 360 112" width="100%%">%s</svg>', fpa_eqw_esc(aria), paste(h, collapse = ""))
  val <- fpa_emw_has_value(kind)
  th <- function(k) paste0("<th>", fpa_eqw_esc(fpa_emw_tk(k, kind)), "</th>")
  head <- paste0("<tr>", th("colFy"), th("colFyCost"), if (val) th("colFyMargin") else "", th("colFyNet"), "</tr>")
  rows <- paste(vapply(fy, function(f) paste0(
    "<tr><td>", f$year, "</td><td>", fpa_eqw_esc(fpa_eqw_money(f$cost, lang)), "</td>",
    if (val) paste0("<td>", fpa_eqw_esc(fpa_eqw_money(f$margin, lang)), "</td>") else "",
    '<td class="', if (f$net < 0) "neg" else "", '">', fpa_eqw_esc(fpa_eqw_signed(f$net, lang)), "</td></tr>"
  ), character(1)), collapse = "")
  list(svg = svg, table = paste0('<table class="fpa-eq-fy"><thead>', head, "</thead><tbody>", rows, "</tbody></table>"), note = fpa_emw("fyNote"))
}

#' Suggested start month sentence, the website renderStart().
fpa_emw_suggest_line <- function(sug, start_ym, kind, lang = fpa_lang_current()) {
  sm <- fpa_eqw_month(sug$month, FALSE, lang)
  nm <- fpa_eqw_month(sug$ticks[[1]], FALSE, lang)
  why <- if (sug$month > sug$to) {
    fpa_emw("suggestWhyLater", sm, fpa_eqw_money(sug$now_out, lang), nm)
  } else if (identical(sug$month, sug$ticks[[1]]) && sug$win_out <= 0) {
    fpa_emw_tk("suggestWhyNow", kind, sm, fpa_eqw_money(abs(sug$win_out), lang))
  } else {
    fpa_emw("suggestWhyOther", fpa_eqw_money(sug$win_out, lang), sm, fpa_eqw_money(sug$now_out, lang), nm)
  }
  chosen <- identical(sug$month, start_ym)
  list(
    text = paste0(fpa_emw_tk("suggestLine", kind, sm, fpa_eqw_month(sug$from, FALSE, lang), fpa_eqw_month(sug$to, FALSE, lang)), " ", why,
      if (chosen) paste0(" ", fpa_emw("suggestIsChosen")) else ""),
    chosen = chosen
  )
}

#' "Dans le compte de résultat": 641, 645 and the total, per month and per year.
fpa_emw_pnl <- function(res, start_ym, lang = fpa_lang_current()) {
  rows <- list(
    list(fpa_emw("row641"), res$salary_month, res$salary_year, ""),
    list(fpa_emw("row645"), res$charges_month, res$charges_year, ""),
    list(fpa_emw("rowTotal"), res$monthly_cost, res$annual_cost, "total")
  )
  body <- paste(vapply(rows, function(r) paste0(
    '<tr class="', r[[4]], '"><td>', fpa_eqw_esc(r[[1]]), "</td><td>", fpa_eqw_esc(fpa_eqw_money(r[[2]], lang)), "</td><td>", fpa_eqw_esc(fpa_eqw_money(r[[3]], lang)), "</td></tr>"
  ), character(1)), collapse = "")
  head <- paste0("<tr><th>", fpa_eqw_esc(fpa_emw("colAccount")), "</th><th>", fpa_eqw_esc(fpa_emw("colMonth")), "</th><th>", fpa_eqw_esc(fpa_emw("colYear")), "</th></tr>")
  list(
    from = fpa_emw("pnlFrom", fpa_eqw_month(start_ym, FALSE, lang)),
    table = paste0('<table class="fpa-eq-pnl"><thead>', head, "</thead><tbody>", body, "</tbody></table>")
  )
}

#' Effect on operating result by fiscal year: the start year (from the start month) and the next one.
fpa_emw_fy_impact <- function(res, start_ym, kind, lang = fpa_lang_current()) {
  fy <- fpa_embauche_fy_impact(res, start_ym)
  val <- fpa_emw_has_value(kind)
  th <- function(k) paste0("<th>", fpa_eqw_esc(fpa_emw_tk(k, kind)), "</th>")
  head <- paste0("<tr>", th("colFy"), th("colFyCost"), if (val) th("colFyMargin") else "", th("colImpNet"), "</tr>")
  rows <- paste(vapply(list(fy$cur, fy[["next"]]), function(f) paste0(
    "<tr><td>", f$year, " (", fpa_eqw_esc(fpa_emw_months_txt(f$months)), ")</td><td>", fpa_eqw_esc(fpa_eqw_money(f$cost, lang)), "</td>",
    if (val) paste0("<td>", fpa_eqw_esc(fpa_eqw_money(f$margin, lang)), "</td>") else "",
    '<td class="', if (f$net < 0) "neg" else "", '">', fpa_eqw_esc(fpa_eqw_signed(f$net, lang)), "</td></tr>"
  ), character(1)), collapse = "")
  paste0('<table class="fpa-eq-fy"><thead>', head, "</thead><tbody>", rows, "</tbody></table>")
}

#' Month-by-month detail: cumulative cost, cumulative margin when there is one, cumulative balance.
fpa_emw_detail <- function(res, start_ym, kind, lang = fpa_lang_current()) {
  val <- fpa_emw_has_value(kind)
  rows <- vapply(seq_len(res$horizon), function(m) {
    bal <- res$cum[[m + 1L]]
    paste0(
      "<tr", if (identical(m, res$payback)) ' class="hit"' else "", "><td>", m, " \u00b7 ",
      fpa_eqw_esc(fpa_eqw_month(fpa_embauche_month_add(start_ym, m - 1L), TRUE, lang)), "</td>",
      "<td>", fpa_eqw_esc(fpa_eqw_money(res$cum_cost[[m + 1L]], lang)), "</td>",
      if (val) paste0("<td>", fpa_eqw_esc(fpa_eqw_money(res$cum_margin[[m + 1L]], lang)), "</td>") else "",
      '<td class="', if (bal < 0) "neg" else "", '">', fpa_eqw_esc(fpa_eqw_signed(bal, lang)), "</td></tr>"
    )
  }, character(1))
  keys <- c("colM", "colCumCost", if (val) "colCumMargin", "colCum")
  head <- paste0("<tr>", paste0("<th>", vapply(keys, function(k) fpa_eqw_esc(fpa_emw_tk(k, kind)), character(1)), "</th>", collapse = ""), "</tr>")
  paste0('<table class="fpa-eq-detail"><thead>', head, "</thead><tbody>", paste(rows, collapse = ""), "</tbody></table>")
}

#' Fiscal-year line under the banner, the website sticky fyLine. The banner shows whole euros.
fpa_emw_fy_line <- function(res, start_ym, lang = fpa_lang_current()) {
  fy <- fpa_embauche_fy_impact(res, start_ym)
  eur <- function(v) fpa_treso_format_money(v, lang, signed = TRUE)
  fpa_emw("fyLine", fy$cur$year, eur(fy$cur$net), fy[["next"]]$year, eur(fy[["next"]]$net))
}
