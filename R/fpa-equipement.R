# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-equipement.R — Equipment on a loan: instalment, credit payback, cash payback.
# LAST CHANGE: 2026-12-01
#
# Same arithmetic as the website calculator. Amounts stay in cents inside the
# loops. Depreciation is not applied to the two payback months.

fpa_equipement_compute <- function(price, loan, rate_pct, term_years, delay_weeks, margin_month, savings_month = 0, no_benefit = FALSE) {
  price_c <- fpa_embauche_cents(price)
  loan_c <- fpa_embauche_cents(loan)
  if (!is.finite(loan_c)) loan_c <- price_c
  loan_c <- max(0, min(loan_c, price_c))
  n <- max(1L, as.integer(fpa_embauche_js_round(as.numeric(term_years) * 12)))
  r <- as.numeric(rate_pct) / 100 / 12
  if (!is.finite(r) || r < 0) r <- 0
  if (loan_c == 0) {
    annuity <- 0
  } else if (r > 0) {
    f <- (1 + r)^n
    annuity <- fpa_embauche_cents(loan_c / 100 * r * f / (f - 1))
  } else {
    annuity <- fpa_embauche_cents(loan_c / 100 / n)
  }
  down <- price_c - loan_c
  H <- max(24L, 2L * n)
  dly <- max(0, as.numeric(delay_weeks %||% 0)) * 12 / 52
  if (isTRUE(no_benefit)) {
    margin_c <- 0
    savings_c <- 0
  } else {
    margin_c <- fpa_embauche_cents(margin_month)
    if (!is.finite(margin_c)) margin_c <- 0
    savings_c <- fpa_embauche_cents(savings_month)
    if (!is.finite(savings_c)) savings_c <- 0
  }
  benefit_c <- margin_c + savings_c
  inst <- numeric(n)
  outstanding <- loan_c
  for (t in seq_len(n)) {
    it <- if (r > 0) fpa_embauche_cents(outstanding / 100 * r) else 0
    principal <- if (t == n) outstanding else min(outstanding, annuity - it)
    inst[[t]] <- it + principal
    outstanding <- outstanding - principal
  }
  margin_m <- numeric(H)
  for (s in seq_len(H)) {
    share <- min(1, max(0, s - dly))
    margin_m[[s]] <- fpa_embauche_js_round(benefit_c * share)
  }
  cum_out <- numeric(H + 1L)
  cum_in <- numeric(H + 1L)
  cum_out[[1]] <- down
  co <- down
  ci <- 0
  cross <- NULL
  cash_cross <- NULL
  for (m in seq_len(H)) {
    out <- if (m <= n) inst[[m]] else 0
    co <- co + out
    ci <- ci + margin_m[[m]]
    cum_out[[m + 1L]] <- co
    cum_in[[m + 1L]] <- ci
    if (is.null(cross) && ci >= co) cross <- as.integer(m)
    if (is.null(cash_cross) && ci >= price_c) cash_cross <- as.integer(m)
  }
  list(
    price = price_c / 100,
    loan = loan_c / 100,
    down = down / 100,
    n = n,
    H = H,
    instalment = annuity / 100,
    delay_months = dly,
    op_month = floor(dly) + 1L,
    cross = cross,
    cash_cross = cash_cross,
    no_benefit = isTRUE(no_benefit),
    first_out = (down + if (loan_c > 0) inst[[1]] else 0) / 100,
    cum_out = cum_out / 100,
    cum_in = cum_in / 100,
    margin_m = c(0, margin_m) / 100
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

fpa_equipement_plotly <- function(res) {
  if (!requireNamespace("plotly", quietly = TRUE) || is.null(res)) return(NULL)
  months <- 0:res$H
  df <- data.frame(month = months, out = res$cum_out, inn = res$cum_in, stringsAsFactors = FALSE)
  pal <- fpa_plotly_colors()
  p <- plotly::plot_ly(df, height = 280)
  p <- plotly::add_trace(p, x = ~month, y = ~out, type = "scatter", mode = "lines",
    name = fpa_screen("equip_legend_out"),
    line = list(color = pal$outflow, width = 2), hoverinfo = "skip")
  p <- plotly::add_trace(p, x = ~month, y = ~inn, type = "scatter", mode = "lines",
    name = fpa_screen("equip_legend_in"),
    line = list(color = pal$inflow, width = 2.4), hoverinfo = "skip")
  if (!is.null(res$cross)) {
    p <- plotly::add_trace(p, x = res$cross, y = res$cum_in[[res$cross + 1L]], type = "scatter", mode = "markers",
      marker = list(size = 11, color = pal$inflow), showlegend = FALSE, hoverinfo = "skip")
  }
  p <- fpa_plotly_layout(
    p,
    autosize = TRUE,
    xaxis = list(title = fpa_screen("equip_axis_month"), range = c(0, res$H)),
    yaxis = list(title = ""),
    legend = list(orientation = "h", x = 0, y = -0.42),
    margin = list(l = 48, r = 8, t = 8, b = 78),
    paper_bgcolor = "#fff", plot_bgcolor = "#fff"
  )
  plotly::config(p, responsive = TRUE, displayModeBar = FALSE)
}
