# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-equipement.R — Equipment on a loan: instalment, depreciation, result, break-even, purchase month.
# LAST CHANGE: 2026-12-22 — example price, loan, margin and savings carry one more zero
#
# Line-by-line port of the website formula (fpa-web lib/events/equipementCalc.ts).
# Amounts stay in cents inside the loops and come back in euros. Vectors are
# 1-based: index 1 is month 0, so month m sits at [m + 1].
# tests/check-equipement-parity.R compares every output with the website on frozen cases.

FPA_EQUIP_SLIDER_MONTHS <- 18L
FPA_EQUIP_DEFAULTS <- list(
  price = 1200000, loan = 1040000, rate = 4.5, term = 5, life = 7,
  margin = 35000, savings = 30000, delay = 8, method = "lin"
)
FPA_EQUIP_LIMITS <- list(
  price = c(1000, 5000000, 1000), loan = c(0, 5000000, 1000), rate = c(0, 12, 0.05),
  term = c(1, 10, 1), life = c(1, 20, 1), margin = c(0, 10000000, 500),
  savings = c(0, 10000000, 500), delay = c(0, 52, 1)
)
#' Annual revenue of the website example company (fpa-web lib/events/registry.ts, smeScaleTurnoverEur).
FPA_EQUIP_WEB_TURNOVER <- 8000000

#' The website example scaled to the dossier: factor = annual revenue / 8 000 000 €.
#' Euro amounts scale (price, loan, monthly margin, monthly savings) and round to whole euros.
#' Rate, loan term, life, method and time until operational do not scale.
#' Without a positive revenue the factor is 1 and scaled is FALSE.
fpa_equipement_scaled_example <- function(annual_revenue) {
  d <- FPA_EQUIP_DEFAULTS
  ca <- suppressWarnings(as.numeric(annual_revenue %||% NA_real_))
  ok <- length(ca) == 1L && is.finite(ca) && ca > 0
  f <- if (ok) ca / FPA_EQUIP_WEB_TURNOVER else 1
  fit <- function(key, x) {
    lim <- FPA_EQUIP_LIMITS[[key]]
    v <- round(x)
    list(v = min(lim[[2]], max(lim[[1]], v)), capped = v > lim[[2]] || v < lim[[1]])
  }
  price <- fit("price", d$price * f)
  loan <- fit("loan", d$loan * f)
  margin <- fit("margin", d$margin * f)
  savings <- fit("savings", d$savings * f)
  capped <- c(price = price$capped, loan = loan$capped, margin = margin$capped, savings = savings$capped)
  list(
    price = price$v, loan = min(loan$v, price$v), rate = d$rate, term = d$term, life = d$life,
    margin = margin$v, savings = savings$v, delay = d$delay, method = d$method,
    factor = f, revenue = if (ok) ca else NA_real_, scaled = ok,
    capped = names(capped)[capped]
  )
}

#' The label under the example button: the factor and both revenues, or why it is not scaled.
fpa_equipement_example_note <- function(ex, lang = fpa_lang_current()) {
  if (!isTRUE(ex$scaled)) return(fpa_screen("eqw_shiny_example_plain"))
  txt <- fpa_screen(
    "eqw_shiny_example_scaled",
    fpa_eqw_num(ex$factor, 2L, 2L, lang),
    fpa_treso_format_money(ex$revenue, lang),
    fpa_treso_format_money(FPA_EQUIP_WEB_TURNOVER, lang)
  )
  if (length(ex$capped)) txt <- paste(txt, fpa_screen("eqw_shiny_example_capped"))
  txt
}

fpa_equipement_deg_coef <- function(life_years) {
  if (life_years < 3) return(0)
  if (life_years <= 4) return(1.25)
  if (life_years <= 6) return(1.75)
  2.25
}

fpa_equipement_delay_months <- function(weeks) {
  w <- suppressWarnings(as.numeric(weeks))
  if (!length(w) || !is.finite(w[[1]])) w <- 0
  max(0, w[[1]]) * 12 / 52
}

fpa_equipement_ym_part <- function(ym, i) as.integer(strsplit(as.character(ym), "-", fixed = TRUE)[[1]][[i]])

#' Depreciation plan in cents. da[1] is month 0, da[2] month 1 (always 0).
fpa_equipement_da_plan <- function(price_c, life_years, method, start_ym, delay_weeks) {
  Ly <- max(1L, as.integer(fpa_embauche_js_round(life_years)))
  L <- Ly * 12L
  coef <- fpa_equipement_deg_coef(Ly)
  start <- as.character(start_ym %||% "")
  if (!grepl("^[0-9]{4}-[0-9]{2}$", start)) start <- fpa_embauche_default_start()
  m <- if (identical(method, "deg") && coef > 0) "deg" else if (identical(method, "none")) "none" else "lin"
  lead <- if (identical(m, "lin")) as.integer(floor(fpa_equipement_delay_months(delay_weeks))) else 0L
  dep_start <- fpa_embauche_month_add(start, 1L + lead)
  m1 <- 13L - fpa_equipement_ym_part(dep_start, 2L)
  plan <- list(
    method = m, deg_allowed = coef > 0, coef = coef, rate_pct = coef * 100 / Ly, switch_year = NULL,
    monthly = 0, da = c(0, 0), fy = list(), end_ym = NULL, dep_start = dep_start, first_months = m1,
    first_month = if (identical(m, "none")) NULL else 2L + lead
  )
  if (identical(m, "none")) {
    plan$da <- 0
    return(plan)
  }
  da <- plan$da
  if (identical(m, "lin")) {
    mon <- fpa_embauche_cents(price_c / 100 / L)
    plan$monthly <- mon
    if (lead > 0L) da <- c(da, rep(0, lead))
    da <- c(da, rep(mon, L - 1L), price_c - (L - 1L) * mon)
  } else {
    y0 <- fpa_equipement_ym_part(dep_start, 1L)
    vnc <- price_c
    switched <- FALSE
    for (j in seq_len(Ly)) {
      months <- if (j == 1L) m1 else 12L
      if (j == 1L) {
        a <- fpa_embauche_js_round(price_c * coef * m1 / (Ly * 12))
      } else if (j == Ly) {
        a <- vnc
      } else {
        dg <- fpa_embauche_js_round(vnc * coef / Ly)
        lq <- fpa_embauche_js_round(vnc / (Ly - j + 1L))
        if (switched || lq > dg) {
          a <- lq
          if (!switched) {
            switched <- TRUE
            plan$switch_year <- y0 + j - 1L
          }
        } else {
          a <- dg
        }
      }
      vnc <- vnc - a
      base <- fpa_embauche_js_round(a / months)
      da <- c(da, if (months > 1L) rep(base, months - 1L), a - (months - 1L) * base)
    }
  }
  plan$da <- da
  years <- integer(0)
  amounts <- numeric(0)
  for (i in seq_along(da)[-1]) {
    if (!da[[i]]) next
    ym <- fpa_embauche_month_add(start, i - 2L)
    yr <- fpa_equipement_ym_part(ym, 1L)
    if (!length(years) || years[[length(years)]] != yr) {
      years <- c(years, yr)
      amounts <- c(amounts, 0)
    }
    amounts[[length(amounts)]] <- amounts[[length(amounts)]] + da[[i]]
    plan$end_ym <- ym
  }
  plan$fy <- lapply(seq_along(years), function(k) list(year = years[[k]], amount = amounts[[k]]))
  plan
}

#' The website equipementCompute(). inp: price, loan, rate, term, life, method, margin, savings, delay, start_ym.
fpa_equipement_calc <- function(inp) {
  num <- function(x, d = 0) {
    v <- suppressWarnings(as.numeric(x))
    if (!length(v) || !is.finite(v[[1]])) d else v[[1]]
  }
  price <- fpa_embauche_cents(num(inp$price))
  loan <- max(0, min(fpa_embauche_cents(num(inp$loan)), price))
  n <- max(1L, as.integer(fpa_embauche_js_round(num(inp$term, 1) * 12)))
  L <- max(1L, as.integer(fpa_embauche_js_round(num(inp$life, 1) * 12)))
  r <- num(inp$rate) / 100 / 12
  if (loan == 0) {
    A <- 0
  } else if (r > 0) {
    f <- (1 + r)^n
    A <- fpa_embauche_cents(loan / 100 * r * f / (f - 1))
  } else {
    A <- fpa_embauche_cents(loan / 100 / n)
  }
  down <- price - loan
  inst <- numeric(n + 1L)
  interest <- numeric(n + 1L)
  principal <- numeric(n + 1L)
  outstanding <- numeric(n + 1L)
  outstanding[[1]] <- loan
  O <- loan
  tot_int <- 0
  for (t in seq_len(n)) {
    it <- fpa_embauche_cents(O / 100 * r)
    p <- if (t == n) O else min(O, A - it)
    inst[[t + 1L]] <- it + p
    interest[[t + 1L]] <- it
    principal[[t + 1L]] <- p
    O <- O - p
    tot_int <- tot_int + it
    outstanding[[t + 1L]] <- O
  }
  plan <- fpa_equipement_da_plan(price, num(inp$life, 1), as.character(inp$method %||% "lin"), inp$start_ym, num(inp$delay))
  da_arr <- plan$da
  benefit <- fpa_embauche_cents(num(inp$margin)) + fpa_embauche_cents(num(inp$savings))
  H <- as.integer(min(120L, max(24L, 2L * n)))
  dly <- fpa_equipement_delay_months(num(inp$delay))
  margin_m <- numeric(H + 1L)
  for (s in seq_len(H)) margin_m[[s + 1L]] <- fpa_embauche_js_round(benefit * min(1, max(0, s - dly)))
  cum_res <- numeric(H + 1L)
  cr <- 0
  for (q in seq_len(H)) {
    cr <- cr + margin_m[[q + 1L]] - (if (q <= n) interest[[q + 1L]] else 0) - (if (q < length(da_arr)) da_arr[[q + 1L]] else 0)
    cum_res[[q + 1L]] <- cr
  }
  cum_out <- numeric(H + 1L)
  cum_in <- numeric(H + 1L)
  cum <- numeric(H + 1L)
  cash <- numeric(H + 1L)
  cum_out[[1]] <- down
  cum[[1]] <- -down
  co <- down
  ci <- 0
  cross <- NULL
  cash_cross <- NULL
  for (m in seq_len(H)) {
    out <- if (m <= n) inst[[m + 1L]] else 0
    co <- co + out
    ci <- ci + margin_m[[m + 1L]]
    cash[[m + 1L]] <- margin_m[[m + 1L]] - out - (if (m == 1L) down else 0)
    cum_out[[m + 1L]] <- co
    cum_in[[m + 1L]] <- ci
    cum[[m + 1L]] <- ci - co
    if (is.null(cross) && ci >= co) cross <- as.integer(m)
    if (is.null(cash_cross) && ci >= price) cash_cross <- as.integer(m)
  }
  list(
    price = price / 100, loan = loan / 100, down = down / 100,
    n = n, L = L, H = H,
    instalment = A / 100,
    inst = inst / 100, interest = interest / 100, principal = principal / 100, outstanding = outstanding / 100,
    total_interest = tot_int / 100,
    monthly_da = plan$monthly / 100, da = da_arr / 100,
    da_method = plan$method, deg_allowed = plan$deg_allowed, da_coef = plan$coef, da_rate_pct = plan$rate_pct,
    da_switch_year = plan$switch_year, da_end_ym = plan$end_ym, da_start_ym = plan$dep_start,
    da_first_months = plan$first_months, da_first_month = plan$first_month,
    da_fy = lapply(plan$fy, function(f) list(year = f$year, amount = f$amount / 100)),
    cum_result = cum_res / 100,
    margin = benefit / 100, margin_m = margin_m / 100,
    delay_months = dly, op_month = as.integer(floor(dly)) + 1L, full_month = as.integer(ceiling(dly)) + 1L,
    cash = cash / 100, cum_out = cum_out / 100, cum_in = cum_in / 100, cum = cum / 100,
    cross = cross, cash_cross = cash_cross,
    payback = if (!is.null(cross) && cross <= 24L) cross else NULL,
    end_balance = cum[[25L]] / 100
  )
}

#' One calendar month of a case, in cents. The website equipementRow().
fpa_equipement_row <- function(res, start, ym) {
  k <- fpa_embauche_month_diff(start, ym) + 1L
  row <- list(ym = ym, since_start = k, down = 0, instalment = 0, interest = 0, cash_out = 0, margin = 0, net = 0, da = 0, result = 0)
  if (k < 1L) return(row)
  cc <- function(v) fpa_embauche_js_round(v * 100)
  row$down <- if (k == 1L) cc(res$down) else 0
  row$instalment <- if (k <= res$n) cc(res$inst[[k + 1L]]) else 0
  row$interest <- if (k <= res$n) cc(res$interest[[k + 1L]]) else 0
  row$da <- if (k < length(res$da)) cc(res$da[[k + 1L]]) else 0
  row$margin <- if (k <= res$H) cc(res$margin_m[[k + 1L]]) else cc(res$margin)
  row$cash_out <- row$down + row$instalment
  row$net <- row$margin - row$cash_out
  row$result <- row$margin - row$da - row$interest
  row
}

#' January of this year to December of next year, by month and by fiscal year, in euros.
fpa_equipement_window <- function(inp, start, today_ym) {
  inp$start_ym <- start
  res <- fpa_equipement_calc(inp)
  year <- fpa_equipement_ym_part(today_ym, 1L)
  keys <- c("down", "instalment", "interest", "cash_out", "margin", "net", "da", "result")
  fy <- lapply(c(year, year + 1L), function(y) c(list(year = y, worst_hit = 0), stats::setNames(as.list(rep(0, length(keys))), keys)))
  months <- vector("list", 24L)
  for (w in 0:23) {
    row <- fpa_equipement_row(res, start, fpa_embauche_month_add(sprintf("%04d-01", year), w))
    b <- if (w < 12L) 1L else 2L
    for (key in keys) fy[[b]][[key]] <- fy[[b]][[key]] + row[[key]]
    if (-row$net > fy[[b]]$worst_hit) fy[[b]]$worst_hit <- -row$net
    months[[w + 1L]] <- row
  }
  eur <- function(o) {
    for (key in names(o)) if (!(key %in% c("ym", "since_start", "year"))) o[[key]] <- o[[key]] / 100
    o
  }
  list(months = lapply(months, eur), fy = lapply(fy, eur))
}

fpa_equipement_window_outflow <- function(res, start, from_ym, to_ym) {
  out <- 0
  ym <- from_ym
  while (ym <= to_ym) {
    out <- out - fpa_equipement_row(res, start, ym)$net
    ym <- fpa_embauche_month_add(ym, 1L)
  }
  out
}

#' Suggested purchase month: least net outflow over the first 12 months of the slider; earliest on a tie.
fpa_equipement_suggest <- function(inp, today_ym) {
  res <- fpa_equipement_calc(inp)
  ticks <- fpa_embauche_slider_months(today_ym, FPA_EQUIP_SLIDER_MONTHS)
  from <- ticks[[1]]
  to <- fpa_embauche_month_add(from, 11L)
  best <- NULL
  best_out <- Inf
  outs <- numeric(length(ticks))
  for (i in seq_along(ticks)) {
    out <- fpa_equipement_window_outflow(res, ticks[[i]], from, to)
    outs[[i]] <- out / 100
    if (out < best_out) {
      best_out <- out
      best <- ticks[[i]]
    }
  }
  list(month = best, from = from, to = to, win_out = best_out / 100, now_out = outs[[1]], ticks = ticks, outs = outs)
}

fpa_equipement_month_ticks <- function(H) {
  step <- if (H <= 24L) 6L else if (H <= 48L) 12L else 24L
  ticks <- seq(0L, H, by = step)
  if (ticks[[length(ticks)]] != H) ticks <- c(ticks, H)
  ticks
}

fpa_equipement_axis_months <- function(H, start_ym) {
  lapply(fpa_equipement_month_ticks(H), function(m) list(m = m, ym = fpa_embauche_month_add(start_ym, m)))
}

#' Cash view geometry. The website equipementChartGeom().
fpa_equipement_chart_geom <- function(res, W = 360, Hpx = 220, pad = list(l = 48, r = 14, t = 28, b = 26)) {
  H <- res$H
  y_max <- fpa_embauche_nice_ceil(1.2 * max(res$cum_out[[H + 1L]], res$price, 1))
  low_res <- min(0, res$cum_result)
  y_min <- if (low_res < 0) -min(y_max, fpa_embauche_nice_ceil(-1.15 * low_res)) else 0
  if (y_min < 0 && -y_min < y_max / 10) y_min <- -y_max / 10
  plot_w <- W - pad$l - pad$r
  plot_h <- Hpx - pad$t - pad$b
  x_at <- function(m) pad$l + m / H * plot_w
  y_at <- function(v) pad$t + (1 - (v - y_min) / (y_max - y_min)) * plot_h
  mm <- 0:H
  out <- rbind(c(x_at(0), y_at(0)), cbind(x_at(mm), y_at(res$cum_out)))
  inn <- cbind(x_at(mm), y_at(res$cum_in))
  res_line <- cbind(x_at(mm), y_at(res$cum_result))
  cash_line <- rbind(c(x_at(0), y_at(0)), c(x_at(0), y_at(res$price)), c(x_at(H), y_at(res$price)))
  tick_v <- c(if (y_min < 0) y_min, 0, y_max / 2, y_max)
  ticks <- lapply(tick_v, function(v) list(v = v, y = y_at(v)))
  marker <- if (!is.null(res$cross)) {
    k <- res$cross
    list(crossed = TRUE, month = k, x = x_at(k), y = y_at(res$cum_out[[k + 1L]]), out = res$cum_out[[k + 1L]], inn = res$cum_in[[k + 1L]])
  } else {
    list(crossed = FALSE, month = H, x = x_at(H), y = y_at(res$cum_out[[H + 1L]]), out = res$cum_out[[H + 1L]], inn = res$cum_in[[H + 1L]])
  }
  cash_marker <- if (!is.null(res$cash_cross)) list(month = res$cash_cross, x = x_at(res$cash_cross), y = y_at(res$price)) else NULL
  list(
    y_max = y_max, y_min = y_min, ticks = ticks, out = out, inn = inn, res_line = res_line, cash_line = cash_line,
    marker = marker, cash_marker = cash_marker, base_y = y_at(0),
    plot = list(x = pad$l, y = pad$t, w = plot_w, h = plot_h)
  )
}

#' Result view geometry for several cumulative result series. The website equipementResultGeom().
fpa_equipement_result_geom <- function(series, H, W = 360, Hpx = 220, pad = list(l = 48, r = 14, t = 28, b = 26)) {
  lo <- min(0, unlist(lapply(series, function(s) s[seq_len(H + 1L)])))
  hi <- max(0, unlist(lapply(series, function(s) s[seq_len(H + 1L)])))
  y_max <- if (hi > 0) fpa_embauche_nice_ceil(1.08 * hi) else 0
  y_min <- if (lo < 0) -fpa_embauche_nice_ceil(-1.08 * lo) else 0
  if (y_max == y_min) y_max <- y_min + 1000
  if (y_min < 0 && y_max > 0) {
    if (-y_min < y_max / 10) y_min <- -y_max / 10
    else if (y_max < -y_min / 10) y_max <- -y_min / 10
  }
  plot_w <- W - pad$l - pad$r
  plot_h <- Hpx - pad$t - pad$b
  x_at <- function(m) pad$l + m / H * plot_w
  y_at <- function(v) pad$t + (1 - (v - y_min) / (y_max - y_min)) * plot_h
  lines <- lapply(series, function(s) cbind(x_at(0:H), y_at(s[seq_len(H + 1L)])))
  vals <- if (y_min < 0 && y_max > 0) c(y_min, 0, y_max) else c(y_min, (y_min + y_max) / 2, y_max)
  list(
    y_min = y_min, y_max = y_max, lines = lines,
    ticks = lapply(vals, function(v) list(v = v, y = y_at(v))),
    base_y = y_at(0), plot = list(x = pad$l, y = pad$t, w = plot_w, h = plot_h)
  )
}

#' Revenue and cost can both be on. Neither clears the other two.
#' Ticking a benefit clears neither. prev is list(rev, cost, none).
fpa_equipement_ticks <- function(prev, which, on) {
  rev <- isTRUE(prev$rev)
  cost <- isTRUE(prev$cost)
  none <- isTRUE(prev$none)
  on <- isTRUE(on)
  if (identical(which, "none")) {
    if (on) return(list(rev = FALSE, cost = FALSE, none = TRUE))
    return(list(rev = rev, cost = cost, none = FALSE))
  }
  if (identical(which, "rev")) return(list(rev = on, cost = cost, none = if (on) FALSE else none))
  if (identical(which, "cost")) return(list(rev = rev, cost = on, none = if (on) FALSE else none))
  list(rev = rev, cost = cost, none = none)
}

#' Shiny entry point. Keeps the fields that the banner, the saved cards and Impact read.
#' `loan` is the amount borrowed. life and method default to the website opening values.
fpa_equipement_compute <- function(price, loan, rate_pct, term_years, delay_weeks, margin_month, savings_month = 0,
                                   no_benefit = FALSE, life_years = 7, method = "lin", start_ym = NULL) {
  margin <- if (isTRUE(no_benefit)) 0 else suppressWarnings(as.numeric(margin_month))
  savings <- if (isTRUE(no_benefit)) 0 else suppressWarnings(as.numeric(savings_month))
  if (!length(margin) || !is.finite(margin[[1]])) margin <- 0
  if (!length(savings) || !is.finite(savings[[1]])) savings <- 0
  loan_v <- suppressWarnings(as.numeric(loan))
  if (!length(loan_v) || !is.finite(loan_v[[1]])) loan_v <- price
  res <- fpa_equipement_calc(list(
    price = price, loan = loan_v, rate = rate_pct, term = term_years, life = life_years, method = method,
    margin = margin, savings = savings, delay = delay_weeks,
    start_ym = start_ym %||% fpa_embauche_default_start()
  ))
  res$no_benefit <- isTRUE(no_benefit)
  res$first_out <- res$down + (if (res$loan > 0) res$inst[[2]] else 0)
  res$start_ym <- start_ym %||% fpa_embauche_default_start()
  res
}

#' Hints only. Price, rate, margin and savings stay empty. A tax rate is not a debt rate.
fpa_equipement_map <- function(source) {
  source <- source %||% list()
  config <- source$config %||% NULL
  empty <- list(
    price = NA_real_, down = NA_real_, rate = NA_real_, margin = NA_real_, savings = NA_real_,
    hint_rate = NA_real_, missing = c("price", "rate", "margin", "savings")
  )
  if (is.null(config)) return(empty)
  path <- tryCatch(fpa_resolve_path(config, "decisions", fpa_paths(config)), error = function(e) "")
  if (!is.character(path) || !length(path) || !nzchar(path[[1]]) || !file.exists(path[[1]])) return(empty)
  raw <- tryCatch(utils::read.csv(path[[1]], stringsAsFactors = FALSE, fileEncoding = "UTF-8"), error = function(e) NULL)
  if (!is.data.frame(raw) || !("interest_rate" %in% names(raw))) return(empty)
  rates <- suppressWarnings(as.numeric(raw$interest_rate))
  rates <- rates[is.finite(rates)]
  if (length(rates)) empty$hint_rate <- rates[[length(rates)]] * if (rates[[length(rates)]] <= 1) 100 else 1
  empty
}

# ---- Screen: the website sections, rendered from the same results ---------
# Every sentence comes from R/fpa-copy.R (eqw_*), copied from the website page.

FPA_EQW_W <- 360
FPA_EQW_H <- 220
FPA_EQW_PAD <- list(l = 48, r = 14, t = 28, b = 26)
FPA_EQW_SHORT <- list(
  fr = c("janv.", "f\u00e9vr.", "mars", "avr.", "mai", "juin", "juil.", "ao\u00fbt", "sept.", "oct.", "nov.", "d\u00e9c."),
  en = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sept", "Oct", "Nov", "Dec")
)

#' sprintf with JavaScript toFixed(1) rounding for numbers: an exact half goes up, as on the website.
fpa_eqw_sprintf <- function(fmt, ...) {
  args <- lapply(list(...), function(a) if (is.numeric(a)) floor(a * 10 + 0.5) / 10 else a)
  do.call(sprintf, c(list(fmt), args))
}

fpa_eqw <- function(key, ...) fpa_screen(paste0("eqw_", key), ...)

#' "rev" (margin only), "sav" (savings only), "both", or "other" (neither, or nothing ticked).
fpa_eqw_kind <- function(rev, cost, none) {
  if (isTRUE(none) || (!isTRUE(rev) && !isTRUE(cost))) return("other")
  if (isTRUE(rev) && isTRUE(cost)) return("both")
  if (isTRUE(cost)) return("sav")
  "rev"
}

#' The website tk(): the Both, Sav or Other variant of a sentence when it exists.
fpa_eqw_tk <- function(key, kind, ...) {
  sfx <- switch(kind, both = "Both", sav = "Sav", other = "Other", "")
  k <- if (nzchar(sfx) && !is.null(fpa_copy[[paste0("eqw_", key, sfx)]])) paste0(key, sfx) else key
  fpa_eqw(k, ...)
}

fpa_eqw_esc <- function(x) htmltools::htmlEscape(as.character(x))

#' Number with up to max_dec decimals, trailing zeros dropped down to min_dec.
fpa_eqw_num <- function(x, max_dec = 0L, min_dec = 0L, lang = fpa_lang_current()) {
  x <- as.numeric(x)
  if (!is.finite(x)) return("")
  scale <- 10^max_dec
  r <- floor(abs(x) * scale + 0.5 + 1e-9)
  int <- r %/% scale
  frac <- r - int * scale
  sep <- if (identical(lang, "en")) "," else "\u202f"
  body <- fpa_treso_group_digits(int, sep)
  if (max_dec > 0L) {
    digits <- formatC(frac, width = max_dec, flag = "0", format = "d")
    digits <- sub(paste0("0{0,", max_dec - min_dec, "}$"), "", digits)
    if (nzchar(digits)) body <- paste0(body, if (identical(lang, "en")) "." else ",", digits)
  }
  if (x < 0 && r > 0) paste0("\u2212", body) else body
}

#' The website money(): whole euros when the amount is whole, cents otherwise.
fpa_eqw_money <- function(n, lang = fpa_lang_current()) {
  n <- as.numeric(n)
  if (!length(n) || !is.finite(n[[1]])) return("")
  n <- n[[1]]
  whole <- abs(n - fpa_embauche_js_round(n)) < 0.005
  s <- fpa_eqw_num(n, if (whole) 0L else 2L, if (whole) 0L else 2L, lang)
  neg <- startsWith(s, "\u2212")
  core <- sub("^\u2212", "", s)
  out <- if (identical(lang, "en")) paste0("\u20ac", core) else paste0(core, "\u00a0\u20ac")
  if (neg) paste0("\u2212", out) else out
}

fpa_eqw_signed <- function(n, lang = fpa_lang_current()) paste0(if (isTRUE(n > 0)) "+" else "", fpa_eqw_money(n, lang))

fpa_eqw_k <- function(v, lang = fpa_lang_current()) {
  if (v == 0) return(if (identical(lang, "en")) "\u20ac0" else "0\u00a0\u20ac")
  k <- v / 1000
  s <- fpa_eqw_num(k, if (k < 10) 1L else 0L, 0L, lang)
  s <- sub("\u2212", "-", s, fixed = TRUE)
  if (identical(lang, "en")) paste0("\u20ac", s, "k") else paste0(s, "\u00a0k\u20ac")
}

fpa_eqw_pct <- function(n, lang = fpa_lang_current()) {
  s <- fpa_eqw_num(n, 2L, 0L, lang)
  if (identical(lang, "en")) paste0(s, "%") else paste0(s, "\u00a0%")
}

fpa_eqw_years <- function(n) fpa_eqw(if (isTRUE(n == 1)) "yearOne" else "yearMany", n)

fpa_eqw_month <- function(ym, short = FALSE, lang = fpa_lang_current()) {
  y <- fpa_equipement_ym_part(ym, 1L)
  m <- fpa_equipement_ym_part(ym, 2L)
  name <- if (isTRUE(short)) FPA_EQW_SHORT[[if (identical(lang, "en")) "en" else "fr"]][[m]] else fpa_screen(paste0("month_", m))
  paste(name, y)
}

fpa_eqw_path <- function(pts) {
  paste0(ifelse(seq_len(nrow(pts)) == 1L, "M", "L"), fpa_eqw_sprintf("%.1f,%.1f", pts[, 1], pts[, 2]), collapse = "")
}

fpa_eqw_txt <- function(x, y, s, size = 10, anchor = "start", weight = NULL, fill = "var(--eq-muted)", halo = FALSE, id = NULL) {
  fpa_eqw_sprintf(
    '<text%s x="%.1f" y="%.1f" font-size="%s" text-anchor="%s" font-family="Source Sans 3,Segoe UI,system-ui,sans-serif"%s%s style="fill:%s">%s</text>',
    if (is.null(id)) "" else sprintf(' id="%s"', id), x, y, size, anchor,
    if (is.null(weight)) "" else sprintf(' font-weight="%s"', weight),
    if (halo) ' stroke="#fff" stroke-width="4" paint-order="stroke" stroke-linejoin="round"' else "",
    fill, fpa_eqw_esc(s)
  )
}

fpa_eqw_axes <- function(H, start_ym, lang) {
  W <- FPA_EQW_W
  pad <- FPA_EQW_PAD
  h <- character(0)
  for (a in fpa_equipement_axis_months(H, start_ym)) {
    x <- pad$l + a$m / H * (W - pad$l - pad$r)
    last <- a$m == H
    anchor <- if (last) "end" else "middle"
    h <- c(h, fpa_eqw_txt(x, pad$t - 9, if (last) paste(a$m, fpa_eqw("chartMonths")) else as.character(a$m), size = 9, anchor = anchor))
    year_only <- H > 48L && a$m > 0L
    h <- c(h, fpa_eqw_txt(x, FPA_EQW_H - 8, if (year_only) substr(a$ym, 1L, 4L) else fpa_eqw_month(a$ym, TRUE, lang), anchor = anchor))
  }
  paste(h, collapse = "")
}

fpa_eqw_band <- function(res, plot) {
  d <- res$delay_months
  if (!(d > 0)) return("")
  w <- d / res$H * plot$w
  inside <- w >= 64
  paste0(
    fpa_eqw_sprintf('<rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" style="fill:#fbe3d4"/>', plot$x, plot$y, max(1.5, w), plot$h),
    fpa_eqw_txt(if (inside) plot$x + 4 else plot$x + w + 3, plot$y + 10, fpa_eqw("chartInstall"), size = 10, weight = 600, fill = "#8a3a12", halo = !inside)
  )
}

fpa_eqw_frame <- function(g) {
  pad <- FPA_EQW_PAD
  h <- sprintf('<defs><clipPath id="eqPlotClip"><rect x="%s" y="%s" width="%s" height="%s"/></clipPath></defs>', g$plot$x, g$plot$y - 2, g$plot$w + 2, g$plot$h + 4)
  h
}

fpa_eqw_ticks <- function(ticks, lang) {
  pad <- FPA_EQW_PAD
  paste(vapply(ticks, function(tk) paste0(
    fpa_eqw_sprintf('<line x1="%s" x2="%s" y1="%.1f" y2="%.1f" style="stroke:var(--eq-line)" stroke-width="1"/>', pad$l, FPA_EQW_W - pad$r, tk$y, tk$y),
    fpa_eqw_txt(pad$l - 6, tk$y + 3.5, fpa_eqw_k(tk$v, lang), anchor = "end")
  ), character(1)), collapse = "")
}

fpa_eqw_svg <- function(body, aria) {
  sprintf('<svg class="fpa-eq-svg" role="img" aria-label="%s" viewBox="0 0 %s %s" width="100%%">%s</svg>', fpa_eqw_esc(aria), FPA_EQW_W, FPA_EQW_H, body)
}

#' Cash view: out, in, paid in cash, cumulative result, break-even and cash markers.
fpa_eqw_chart_cash <- function(res, start_ym, val, lang = fpa_lang_current()) {
  g <- fpa_equipement_chart_geom(res, FPA_EQW_W, FPA_EQW_H, FPA_EQW_PAD)
  H <- res$H
  cal <- function(m) fpa_eqw_month(fpa_embauche_month_add(start_ym, m - 1L), TRUE, lang)
  h <- paste0(
    fpa_eqw_frame(g), fpa_eqw_band(res, g$plot), fpa_eqw_ticks(g$ticks, lang), fpa_eqw_axes(H, start_ym, lang),
    '<g clip-path="url(#eqPlotClip)">',
    sprintf('<path d="%s" fill="none" style="stroke:var(--eq-out)" stroke-width="1.5" stroke-dasharray="5 4" opacity="0.8"/>', fpa_eqw_path(g$cash_line)),
    sprintf('<path d="%s" fill="none" style="stroke:var(--eq-out)" stroke-width="2"/>', fpa_eqw_path(g$out)),
    if (val) sprintf('<path d="%s" fill="none" style="stroke:var(--eq-in)" stroke-width="2.6"/>', fpa_eqw_path(g$inn)) else "",
    sprintf('<path d="%s" fill="none" style="stroke:var(--eq-ink)" stroke-width="1.8" stroke-dasharray="1.5 3" stroke-linecap="round"/>', fpa_eqw_path(g$res_line)),
    "</g>"
  )
  aria_res <- fpa_eqw("ariaRes", H, fpa_eqw_money(res$cum_result[[H + 1L]], lang))
  if (!val) {
    aria <- paste(fpa_eqw("ariaChart", H, H, fpa_eqw_money(res$cum_out[[H + 1L]], lang), fpa_eqw_money(0, lang), fpa_eqw_money(res$price, lang), ""), aria_res)
    return(fpa_eqw_svg(h, aria))
  }
  mk <- g$marker
  cm <- g$cash_marker
  if (!is.null(cm)) {
    h <- paste0(h,
      fpa_eqw_sprintf('<circle cx="%.1f" cy="%.1f" r="4" fill="#fff" style="stroke:var(--eq-out)" stroke-width="1.5"/>', cm$x, cm$y),
      fpa_eqw_txt(cm$x + 7, cm$y - 7, fpa_eqw("chartCashPayback", cm$month, cal(cm$month)), size = 10, fill = "var(--eq-out)", halo = TRUE, id = "eqCashLab"))
  }
  if (isTRUE(mk$crossed)) {
    right <- mk$x > FPA_EQW_W * 0.58
    below <- mk$y + 16 < g$base_y - 2
    ly <- if (below) mk$y + 15 else max(FPA_EQW_PAD$t + 10, mk$y - 10)
    h <- paste0(h,
      fpa_eqw_sprintf('<line x1="%.1f" x2="%.1f" y1="%.1f" y2="%.1f" style="stroke:var(--eq-in)" stroke-width="1" stroke-dasharray="3 3"/>', mk$x, mk$x, mk$y, g$base_y),
      fpa_eqw_sprintf('<circle cx="%.1f" cy="%.1f" r="5" style="fill:var(--eq-in)" stroke="#fff" stroke-width="2"/>', mk$x, mk$y),
      fpa_eqw_txt(if (right) mk$x - 8 else mk$x + 8, ly, fpa_eqw("chartPayback", mk$month, cal(mk$month)),
        anchor = if (right) "end" else "start", size = 12, weight = 700, fill = "var(--eq-in)", halo = TRUE, id = "eqPayLab"))
    aria_mk <- fpa_eqw("ariaPayback", mk$month, fpa_eqw_money(mk$out, lang))
  } else {
    h <- paste0(h,
      fpa_eqw_sprintf('<circle cx="%.1f" cy="%.1f" r="4.5" fill="#fff" style="stroke:var(--eq-out)" stroke-width="2"/>', mk$x, mk$y),
      fpa_eqw_txt(mk$x - 10, max(FPA_EQW_PAD$t + 10, mk$y - 10), fpa_eqw("chartNever", H), anchor = "end", size = 12, weight = 700, fill = "var(--eq-neg)", halo = TRUE, id = "eqPayLab"))
    aria_mk <- fpa_eqw("ariaNever", H)
  }
  aria <- paste(fpa_eqw("ariaChart", H, H, fpa_eqw_money(res$cum_out[[H + 1L]], lang), fpa_eqw_money(res$cum_in[[H + 1L]], lang), fpa_eqw_money(res$price, lang), aria_mk), aria_res)
  fpa_eqw_svg(h, aria)
}

FPA_EQW_RES_COLORS <- c(lin = "var(--eq-in)", deg = "var(--eq-out)", none = "var(--eq-muted)")

#' Result view: cumulative result before tax for each depreciation method; the chosen one is solid.
fpa_eqw_chart_result <- function(res, inp, start_ym, lang = fpa_lang_current()) {
  H <- res$H
  methods <- c("lin", if (isTRUE(res$deg_allowed)) "deg", "none")
  runs <- lapply(methods, function(m) {
    if (identical(m, res$da_method)) return(res)
    one <- inp
    one$method <- m
    fpa_equipement_calc(one)
  })
  g <- fpa_equipement_result_geom(lapply(runs, function(r) r$cum_result), H, FPA_EQW_W, FPA_EQW_H, FPA_EQW_PAD)
  h <- paste0(fpa_eqw_frame(g), fpa_eqw_band(res, g$plot), fpa_eqw_ticks(g$ticks, lang), fpa_eqw_axes(H, start_ym, lang), '<g clip-path="url(#eqPlotClip)">')
  chosen <- methods == res$da_method
  for (i in c(which(!chosen), which(chosen))) {
    h <- paste0(h, sprintf('<path d="%s" fill="none" style="stroke:%s" stroke-width="%s"%s/>',
      fpa_eqw_path(g$lines[[i]]), FPA_EQW_RES_COLORS[[methods[[i]]]], if (chosen[[i]]) "2.8" else "1.6",
      if (chosen[[i]]) "" else ' stroke-dasharray="5 4" opacity="0.85"'))
  }
  h <- paste0(h, "</g>")
  label <- c(lin = fpa_eqw("optLin"), deg = fpa_eqw("optDeg"), none = fpa_eqw("optNone"))
  aria <- fpa_eqw("ariaResView", H, H, paste(vapply(seq_along(methods), function(i) paste(label[[methods[[i]]]], fpa_eqw_money(runs[[i]]$cum_result[[H + 1L]], lang)), character(1)), collapse = ", "))
  legend <- paste(vapply(methods, function(m) {
    on <- identical(m, res$da_method)
    sw <- if (on) sprintf("background:%s;height:3px", FPA_EQW_RES_COLORS[[m]]) else sprintf("background:repeating-linear-gradient(90deg,%s 0 4px,transparent 4px 7px);height:2px", FPA_EQW_RES_COLORS[[m]])
    sprintf('<li><span class="sw" style="%s"></span><span>%s</span></li>', sw, fpa_eqw_esc(if (on) fpa_eqw("resChosen", label[[m]]) else label[[m]]))
  }, character(1)), collapse = "")
  list(svg = fpa_eqw_svg(h, aria), legend = legend)
}

#' 24 monthly bars, January this year to December next year, plus the fiscal-year table.
fpa_eqw_strip <- function(win, start_ym, val, kind, lang = fpa_lang_current()) {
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
  aria <- fpa_eqw("stripAria", fy[[1]]$year, fy[[2]]$year, fy[[1]]$year, fpa_eqw_signed(fy[[1]]$net, lang), fy[[2]]$year, fpa_eqw_signed(fy[[2]]$net, lang))
  svg <- sprintf('<svg class="fpa-eq-strip" role="img" aria-label="%s" viewBox="0 0 360 112" width="100%%">%s</svg>', fpa_eqw_esc(aria), paste(h, collapse = ""))
  cell <- function(v) sprintf('<td class="%s">%s</td>', if (v < 0) "neg" else "", fpa_eqw_esc(fpa_eqw_signed(v, lang)))
  head <- paste0("<tr><th>", fpa_eqw_esc(fpa_eqw("colFy")), "</th><th>", fpa_eqw_esc(fpa_eqw("colFyNet")), "</th>",
    if (val) paste0("<th>", fpa_eqw_esc(fpa_eqw("colFyEbitda")), "</th>") else "", "<th>", fpa_eqw_esc(fpa_eqw("colFyResult")), "</th></tr>")
  rows <- paste(vapply(fy, function(f) paste0("<tr><td>", f$year, "</td>", cell(f$net), if (val) cell(f$margin) else "", cell(f$result), "</tr>"), character(1)), collapse = "")
  table <- paste0('<table class="fpa-eq-fy"><thead>', head, "</thead><tbody>", rows, "</tbody></table>")
  list(svg = svg, table = table, note = fpa_eqw_tk("fyNote", kind))
}

fpa_eqw_da_late <- function(res) identical(res$da_method, "lin") && isTRUE(res$da_first_month > 2L)

fpa_eqw_da_row <- function(res, life, lang) {
  if (identical(res$da_method, "none")) return(c(fpa_eqw("kfDa"), fpa_eqw("kfDaValNone"), fpa_eqw("kfDaDefNone")))
  if (identical(res$da_method, "lin")) {
    def <- if (fpa_eqw_da_late(res)) fpa_eqw("kfDaDefLate", fpa_eqw_years(life), res$da_first_month, fpa_eqw_month(res$da_start_ym, TRUE, lang)) else fpa_eqw("kfDaDef", fpa_eqw_years(life))
    return(c(fpa_eqw("kfDa"), fpa_eqw("kfDaVal", fpa_eqw_money(res$monthly_da, lang)), def))
  }
  first <- res$da_fy[[1]]
  full <- if (length(res$da_fy) >= 2L) res$da_fy[[2]] else first
  last <- res$da_fy[[length(res$da_fy)]]
  def <- fpa_eqw("kfDaDefDeg", fpa_eqw_years(life), fpa_eqw_num(res$da_coef, 2L, 2L, lang), fpa_eqw_money(first$amount, lang), first$year, res$da_first_months, last$year)
  if (!is.null(res$da_switch_year)) def <- paste(def, fpa_eqw("kfDaSwitch", res$da_switch_year))
  c(fpa_eqw("kfDa"), fpa_eqw("kfDaValDeg", fpa_eqw_money(full$amount, lang), full$year), def)
}

#' "Ce que chaque chiffre veut dire" rows: label, value, definition.
fpa_eqw_kf <- function(res, life, val, kind, lang = fpa_lang_current()) {
  has_loan <- res$loan > 0
  after <- fpa_embauche_js_round((res$margin - res$instalment) * 100) / 100
  cash1 <- res$cash[[2]]
  cash_val <- if (val && res$full_month > 2L) {
    fpa_eqw("kfCashValDelay", fpa_eqw_signed(cash1, lang), fpa_eqw_signed(if (has_loan && res$n >= res$full_month) after else res$margin, lang), res$full_month)
  } else if (res$n >= 2L && has_loan) {
    fpa_eqw("kfCashVal", fpa_eqw_signed(cash1, lang), fpa_eqw_signed(after, lang))
  } else {
    fpa_eqw("kfCashVal1", fpa_eqw_signed(cash1, lang), fpa_eqw_signed(if (res$n >= 2L) after else res$margin, lang))
  }
  rows <- list(
    c(fpa_eqw("kfInst"), fpa_eqw_money(res$instalment, lang), if (has_loan) fpa_eqw("kfInstDef", res$n) else fpa_eqw("rateCostNone")),
    c(fpa_eqw("kfInt"), fpa_eqw_money(res$total_interest, lang), fpa_eqw("kfIntDef")),
    fpa_eqw_da_row(res, life, lang),
    c(fpa_eqw("kfCash"), cash_val, fpa_eqw_tk("kfCashDef", kind))
  )
  if (val) rows[[length(rows) + 1L]] <- c(fpa_eqw("kfBe"), if (!is.null(res$cross)) fpa_eqw("kfBeVal", res$cross) else fpa_eqw("kfBeNever", res$H), fpa_eqw_tk("kfBeDef", kind))
  cmp_val <- if (!has_loan) "" else if (!val) fpa_eqw("kfCmpValOther", fpa_eqw_money(res$price, lang)) else if (!is.null(res$cash_cross)) fpa_eqw("kfCmpVal", res$cash_cross) else fpa_eqw("kfCmpNever", res$H)
  rows[[length(rows) + 1L]] <- c(fpa_eqw("kfCmp"), cmp_val, if (has_loan) fpa_eqw("kfCmpDef", fpa_eqw_money(res$total_interest, lang)) else fpa_eqw("kfCmpNone"))
  paste0('<dl class="fpa-eq-kf">', paste(vapply(rows, function(r) sprintf(
    '<div class="kf-row"><dt><span>%s</span><span>%s</span></dt><dd>%s</dd></div>', fpa_eqw_esc(r[[1]]), fpa_eqw_esc(r[[2]]), fpa_eqw_esc(r[[3]])
  ), character(1)), collapse = ""), "</dl>")
}

fpa_eqw_sum_to <- function(arr, from, to) {
  s <- 0
  for (k in from:to) if (k + 1L <= length(arr)) s <- s + fpa_embauche_js_round(arr[[k + 1L]] * 100)
  s / 100
}

#' "Dans le compte de résultat": table, caption and balance-sheet line.
fpa_eqw_pnl <- function(res, start_ym, val, kind, lang = fpa_lang_current()) {
  da1 <- if (length(res$da) >= 2L) res$da[[2]] else 0
  int1 <- if (length(res$interest) >= 2L) res$interest[[2]] else 0
  da12 <- fpa_eqw_sum_to(res$da, 1L, 12L)
  int12 <- fpa_eqw_sum_to(res$interest, 1L, 12L)
  mg12 <- fpa_eqw_sum_to(res$margin_m, 1L, 12L)
  mg1 <- res$margin_m[[2]]
  r2 <- function(v) fpa_embauche_js_round(v * 100) / 100
  rows <- list(
    list(fpa_eqw_tk("rowMargin", kind), mg1, mg12, ""),
    list(fpa_eqw("row6811"), 0 - da1, 0 - da12, ""),
    list(fpa_eqw("row661"), 0 - int1, 0 - int12, ""),
    list(fpa_eqw("rowResult"), r2(mg1 - da1 - int1), r2(mg12 - da12 - int12), "total")
  )
  if (!val) rows <- rows[-1]
  cell <- function(v) sprintf('<td class="%s">%s</td>', if (v < 0) "neg" else "", fpa_eqw_esc(fpa_eqw_signed(v, lang)))
  body <- paste(vapply(rows, function(r) paste0('<tr class="', r[[4]], '"><td>', fpa_eqw_esc(r[[1]]), "</td>", cell(r[[2]]), cell(r[[3]]), "</tr>"), character(1)), collapse = "")
  head <- paste0("<tr><th>", fpa_eqw_esc(fpa_eqw("colAccount")), "</th><th>", fpa_eqw_esc(fpa_eqw("colFirst")), "</th><th>", fpa_eqw_esc(fpa_eqw("colYear")), "</th></tr>")
  dep_m <- fpa_equipement_ym_part(res$da_start_ym, 2L)
  dep_month <- fpa_screen(paste0("month_", dep_m))
  dep_year <- substr(res$da_start_ym, 1L, 4L)
  caption <- if (identical(res$da_method, "deg")) {
    if (res$da_first_months == 1L) fpa_eqw("pnlCaptionDeg1", dep_month, dep_year)
    else fpa_eqw("pnlCaptionDeg", res$da_first_months,
      paste0(if (identical(lang, "en")) "from " else if (grepl("^[aeiou]", dep_month)) "d\u2019" else "de ", dep_month), dep_year)
  } else if (identical(res$da_method, "none")) {
    fpa_eqw("pnlCaptionNone")
  } else if (fpa_eqw_da_late(res)) {
    fpa_eqw("pnlCaptionLate", res$da_first_month, fpa_eqw_month(res$da_start_ym, TRUE, lang))
  } else {
    fpa_eqw("pnlCaption")
  }
  out12 <- res$outstanding[[min(12L, res$n) + 1L]]
  list(
    from = fpa_eqw("pnlFrom", fpa_eqw_month(start_ym, FALSE, lang)),
    table = paste0('<table class="fpa-eq-pnl"><thead>', head, "</thead><tbody>", body, "</tbody></table>"),
    caption = caption,
    bs = fpa_eqw("bsLine", fpa_eqw_money(res$price, lang), fpa_eqw_money(res$loan, lang), fpa_eqw_money(out12, lang))
  )
}

#' Loan table, month by month.
fpa_eqw_detail <- function(res, start_ym, lang = fpa_lang_current()) {
  rows <- vapply(seq_len(res$H), function(m) {
    in_loan <- m <= res$n
    bal <- res$cum[[m + 1L]]
    paste0(
      "<tr", if (identical(m, res$cross)) ' class="hit"' else "", "><td>", m, " \u00b7 ", fpa_eqw_esc(fpa_eqw_month(fpa_embauche_month_add(start_ym, m - 1L), TRUE, lang)), "</td>",
      "<td>", fpa_eqw_esc(fpa_eqw_money(if (in_loan) res$inst[[m + 1L]] else 0, lang)), "</td>",
      "<td>", fpa_eqw_esc(fpa_eqw_money(if (in_loan) res$interest[[m + 1L]] else 0, lang)), "</td>",
      "<td>", fpa_eqw_esc(fpa_eqw_money(if (in_loan) res$outstanding[[m + 1L]] else 0, lang)), "</td>",
      '<td class="', if (bal < 0) "neg" else "", '">', fpa_eqw_esc(fpa_eqw_signed(bal, lang)), "</td></tr>"
    )
  }, character(1))
  head <- paste0("<tr>", paste0("<th>", vapply(c("colM", "colInst", "colInt", "colOut", "colCum"), function(k) fpa_eqw_esc(fpa_eqw(k)), character(1)), "</th>", collapse = ""), "</tr>")
  paste0('<table class="fpa-eq-detail"><thead>', head, "</thead><tbody>", paste(rows, collapse = ""), "</tbody></table>")
}

#' Suggested purchase month sentence. chosen: the suggestion is the month on the slider.
fpa_eqw_suggest_line <- function(sug, start_ym, kind, lang = fpa_lang_current()) {
  sm <- fpa_eqw_month(sug$month, FALSE, lang)
  nm <- fpa_eqw_month(sug$ticks[[1]], FALSE, lang)
  why <- if (sug$month > sug$to) {
    fpa_eqw_tk("suggestWhyLater", kind, sm, fpa_eqw_money(sug$now_out, lang), nm)
  } else if (identical(sug$month, sug$ticks[[1]]) && sug$win_out <= 0) {
    fpa_eqw_tk("suggestWhyNow", kind, sm, fpa_eqw_money(abs(sug$win_out), lang))
  } else {
    fpa_eqw("suggestWhyOther", fpa_eqw_money(sug$win_out, lang), sm, fpa_eqw_money(sug$now_out, lang), nm)
  }
  chosen <- identical(sug$month, start_ym)
  list(
    text = paste(fpa_eqw_tk("suggestLine", kind, sm, fpa_eqw_month(sug$from, FALSE, lang), fpa_eqw_month(sug$to, FALSE, lang)), why, if (chosen) fpa_eqw("suggestIsChosen") else ""),
    chosen = chosen
  )
}

fpa_eqw_delay_line <- function(res, weeks, kind, lang = fpa_lang_current()) {
  if (!isTRUE(weeks > 0)) return(fpa_eqw_tk("delayLine0", kind))
  if (res$op_month == res$full_month) return(fpa_eqw_tk("delayLineFull", kind, res$op_month))
  fpa_eqw_tk("delayLinePart", kind, res$op_month, fpa_eqw_money(res$margin_m[[res$op_month + 1L]], lang), fpa_eqw_money(res$margin, lang))
}

fpa_eqw_delay_value <- function(weeks, delay_months, lang = fpa_lang_current()) {
  w <- as.integer(weeks)
  wk <- fpa_eqw(if ((w <= 1L && !identical(lang, "en")) || w == 1L) "delayVal1" else "delayVal", w)
  months <- fpa_eqw_num(fpa_embauche_js_round(delay_months * 10) / 10, 1L, 0L, lang)
  list(text = wk, chip = if (w > 0L) fpa_eqw("delayChip", months) else "", aria = fpa_eqw("delayAria", wk, months))
}

fpa_eqw_da_hint <- function(res, dropped, lang = fpa_lang_current()) {
  if (isTRUE(dropped)) return(fpa_eqw("hintDaDegOff"))
  if (identical(res$da_method, "deg")) return(fpa_eqw("hintDaDeg", fpa_eqw_num(res$da_coef, 2L, 2L, lang), fpa_eqw_pct(fpa_embauche_js_round(res$da_rate_pct * 100) / 100, lang)))
  if (identical(res$da_method, "none")) return(fpa_eqw("hintDaNone"))
  if (fpa_eqw_da_late(res)) return(fpa_eqw("hintDaLinLate", res$da_first_month, fpa_eqw_month(res$da_start_ym, TRUE, lang)))
  fpa_eqw("hintDaLin")
}

fpa_eqw_rate_cost <- function(res, lang = fpa_lang_current()) {
  if (res$loan > 0) fpa_eqw("rateCost", fpa_eqw_money(res$instalment, lang), fpa_eqw_money(res$total_interest, lang)) else fpa_eqw("rateCostNone")
}
