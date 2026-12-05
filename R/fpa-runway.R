# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-runway.R — Cash runway (Trésorerie): months until the floor, DSO lever.
# LAST CHANGE: 2026-12-05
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

#' Website example inputs (fpa-web lib/events/tresoreriePage.ts, TRESORERIE_DEFAULTS).
FPA_TRESO_DEFAULTS <- list(bank = 50000, flow = -8000, floor = 10000, dso_cur = 45, sales = 100000)
#' Annual revenue of the website example company (fpa-web lib/events/registry.ts, smeScaleTurnoverEur).
FPA_TRESO_WEB_TURNOVER <- 8000000

#' The website example scaled to the dossier: factor = annual revenue / 8 000 000 €.
#' Bank, monthly flow, floor and monthly revenue scale and round to whole euros, inside the field limits.
#' Days do not scale: current DSO 45, the lever starts 5 days lower.
#' Without a positive revenue the factor is 1 and scaled is FALSE.
fpa_treso_scaled_example <- function(annual_revenue) {
  d <- FPA_TRESO_DEFAULTS
  ca <- suppressWarnings(as.numeric(annual_revenue %||% NA_real_))
  ok <- length(ca) == 1L && is.finite(ca) && ca > 0
  f <- if (ok) ca / FPA_TRESO_WEB_TURNOVER else 1
  out <- list()
  capped <- character()
  for (key in c("bank", "flow", "floor", "sales")) {
    v <- fpa_treso_euro_round(d[[key]] * f)
    lim <- fpa_treso_clamp(key, v)
    if (abs(lim - v) > 1e-9) capped <- c(capped, key)
    out[[key]] <- lim
  }
  out$dso_cur <- d$dso_cur
  out$dso_new <- fpa_treso_clamp("dso_new", d$dso_cur + FPA_TRESO_DSO_OFFSET)
  out$factor <- f
  out$revenue <- if (ok) ca else NA_real_
  out$scaled <- ok
  out$capped <- capped
  out
}

#' The label under the example button: the factor and both revenues, or why it is not scaled.
fpa_treso_example_note <- function(ex, lang = fpa_lang_current()) {
  if (!isTRUE(ex$scaled)) return(fpa_screen("runway_example_plain"))
  fac <- formatC(ex$factor, format = "f", digits = 2, big.mark = "", decimal.mark = if (identical(lang, "en")) "." else ",")
  txt <- fpa_screen(
    "runway_example_scaled", fac,
    fpa_treso_format_money(ex$revenue, lang),
    fpa_treso_format_money(FPA_TRESO_WEB_TURNOVER, lang)
  )
  if (length(ex$capped)) txt <- paste(txt, fpa_screen("runway_example_capped"))
  txt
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

#' Whole euros, half away from zero. Display only. Calculations stay in cents.
fpa_treso_euro_round <- function(n) {
  n <- suppressWarnings(as.numeric(n))
  out <- rep(NA_real_, length(n))
  ok <- is.finite(n)
  out[ok] <- sign(n[ok]) * floor(abs(n[ok]) + 0.5 + 1e-9)
  out
}

fpa_treso_group_digits <- function(abs_int, sep) {
  digits <- sprintf("%.0f", abs(abs_int))
  n <- nchar(digits)
  if (n <= 3L) return(digits)
  first <- n %% 3L
  if (first == 0L) first <- 3L
  parts <- substr(digits, 1L, first)
  i <- first + 1L
  while (i <= n) {
    parts <- paste0(parts, sep, substr(digits, i, i + 2L))
    i <- i + 3L
  }
  parts
}

fpa_treso_format_money <- function(n, lang = "fr", signed = FALSE) {
  n <- suppressWarnings(as.numeric(n))
  if (!length(n) || !is.finite(n[[1]])) return("")
  r <- fpa_treso_euro_round(n[[1]])
  sep <- if (identical(lang, "en")) "," else "\u202f"
  txt <- fpa_treso_group_digits(abs(r), sep)
  body <- if (identical(lang, "en")) paste0("€", txt) else paste0(txt, " €")
  if (r < 0) return(paste0("\u2212", body))
  if (signed && r > 0) return(paste0("+", body))
  body
}

#' Axis ticks may use a k abbreviation, and they still carry the euro sign.
fpa_treso_axis_label <- function(v) {
  r <- fpa_treso_euro_round(v)
  if (!is.finite(r)) return("")
  if (r == 0) return("0 €")
  if (abs(r) >= 1000 && abs(r) %% 1000 < 0.5) {
    k <- as.integer(round(abs(r) / 1000))
    body <- paste0(fpa_treso_group_digits(k, "\u202f"), " k€")
    if (r < 0) paste0("\u2212", body) else body
  } else {
    fpa_treso_format_money(v)
  }
}

fpa_treso_axis_ticks <- function(y_min, y_max) {
  raw <- pretty(c(y_min, y_max), n = 4)
  raw <- raw[raw >= y_min - 1e-6 & raw <= y_max + 1e-6]
  if (!length(raw)) raw <- c(y_min, y_max)
  list(vals = raw, text = vapply(raw, fpa_treso_axis_label, character(1)))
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

fpa_treso_closed_rows <- function(cash, status) {
  empty <- data.frame(periode = character(), delta = numeric(), stringsAsFactors = FALSE)
  if (!is.data.frame(status) || !nrow(status) || !all(c("periode", "status") %in% names(status))) return(empty)
  if (!is.data.frame(cash) || !nrow(cash) || !all(c("periode", "delta_cash") %in% names(cash))) return(empty)
  act <- status[as.character(status$status) != "forecast", , drop = FALSE]
  if (!nrow(act)) return(empty)
  rows <- lapply(as.character(act$periode), function(p) {
    v <- fpa_treso_num_at(cash, p, "delta_cash")
    if (!is.finite(v)) return(NULL)
    data.frame(periode = p, delta = v, stringsAsFactors = FALSE)
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) return(empty)
  do.call(rbind, rows)
}

#' Last closed month, and the mean of the last 3 and last 6 closed months.
#' A short window is the months that exist. No month is invented.
fpa_treso_flow_choices <- function(cash, status) {
  rows <- fpa_treso_closed_rows(cash, status)
  take <- function(n) {
    if (!nrow(rows)) return(list(value = NA_real_, months = character(), short = TRUE, n = 0L))
    use <- utils::tail(rows, n)
    list(
      value = mean(use$delta),
      months = as.character(use$periode),
      short = nrow(use) < n,
      n = nrow(use)
    )
  }
  list(last = take(1L), m3 = take(3L), m6 = take(6L))
}

fpa_treso_month_end <- function(period) {
  period <- substr(as.character(period %||% ""), 1L, 7L)
  if (!grepl("^[0-9]{4}-[0-9]{2}$", period)) return(as.Date(NA))
  start <- as.Date(paste0(period, "-01"))
  seq(start, by = "month", length.out = 2L)[[2]] - 1L
}

#' Declared balance wins only when its date is after the closed month.
fpa_treso_bank_choice <- function(close_v, close_period, declared, declared_date, opening_cash) {
  declared <- suppressWarnings(as.numeric(declared))
  if (!length(declared) || !is.finite(declared[[1]])) declared <- NA_real_ else declared <- declared[[1]]
  declared_date <- as.character(declared_date %||% "")
  has_decl <- is.finite(declared)
  decl_wins <- FALSE
  if (has_decl && nzchar(close_period)) {
    end <- fpa_treso_month_end(close_period)
    when <- suppressWarnings(as.Date(declared_date))
    decl_wins <- is.finite(as.numeric(end)) && is.finite(as.numeric(when)) && when > end
  } else if (has_decl && !nzchar(close_period %||% "")) {
    decl_wins <- TRUE
  }
  list(
    close = close_v, close_period = close_period %||% "",
    declared = declared, declared_date = declared_date,
    show_toggle = has_decl, default = if (decl_wins) "declared" else "close",
    opening = opening_cash
  )
}

fpa_treso_dso_path <- function(config) {
  declared <- ""
  if (!is.null(config$paths$assumptions)) declared <- as.character(config$paths$assumptions)
  if (nzchar(declared)) {
    dir <- dirname(declared)
    if (dir.exists(dir)) return(file.path(dir, "dso-history.csv"))
  }
  file.path(fpa_paths(config)$input, "dso-history.csv")
}

fpa_treso_dso_read <- function(path) {
  empty <- data.frame(month = character(), dso = numeric(), note = character(), stringsAsFactors = FALSE)
  if (!nzchar(path %||% "") || !file.exists(path)) return(empty)
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  if (!length(lines)) return(empty)
  if (grepl("^\ufeff", lines[[1]])) lines[[1]] <- sub("^\ufeff", "", lines[[1]])
  if (grepl("^#", lines[[1]])) lines <- lines[-1L]
  df <- tryCatch(
    utils::read.csv(text = paste(lines, collapse = "\n"), stringsAsFactors = FALSE, check.names = FALSE),
    error = function(e) NULL
  )
  if (is.null(df) || !nrow(df)) return(empty)
  names(df) <- tolower(trimws(names(df)))
  if (!all(c("month", "dso") %in% names(df))) return(empty)
  note <- if ("note" %in% names(df)) as.character(df$note) else rep("", nrow(df))
  out <- data.frame(
    month = substr(as.character(df$month), 1L, 7L),
    dso = suppressWarnings(as.numeric(df$dso)),
    note = note,
    stringsAsFactors = FALSE
  )
  out[is.finite(out$dso) & grepl("^[0-9]{4}-[0-9]{2}$", out$month), , drop = FALSE]
}

#' Create, append, or replace one month. Other files are left alone.
fpa_treso_dso_save <- function(path, month, dso, note = "") {
  month <- substr(as.character(month %||% ""), 1L, 7L)
  if (!grepl("^[0-9]{4}-[0-9]{2}$", month)) stop("Mois attendu au format AAAA-MM.", call. = FALSE)
  dso <- fpa_treso_clamp("dso_cur", dso)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  df <- fpa_treso_dso_read(path)
  row <- data.frame(month = month, dso = dso, note = as.character(note %||% ""), stringsAsFactors = FALSE)
  hit <- which(df$month == month)
  if (length(hit)) df[hit[[1]], ] <- row else df <- rbind(df, row)
  df <- df[order(df$month), , drop = FALSE]
  utils::write.csv(df, path, row.names = FALSE, fileEncoding = "UTF-8")
  invisible(df)
}

#' CSV latest month, then the parameters key, then empty. Never an estimate.
fpa_treso_dso_lookup <- function(config, period, wide, mech_on, path = NULL) {
  if (is.null(path)) {
    path <- tryCatch(if (!is.null(config)) fpa_treso_dso_path(config) else "", error = function(e) "")
  }
  csv <- fpa_treso_dso_read(path)
  if (nrow(csv)) {
    csv <- csv[order(csv$month), , drop = FALSE]
    last <- csv[nrow(csv), , drop = FALSE]
    return(list(value = last$dso[[1]], source = "csv", month = last$month[[1]], path = path))
  }
  if (isTRUE(mech_on) && nzchar(period %||% "") && is.data.frame(wide) && "dso" %in% names(wide)) {
    dso <- tryCatch(fpa_assumption_num(wide, period, "dso", default = NA_real_), error = function(e) NA_real_)
    if (is.finite(dso)) return(list(value = dso, source = "param", month = period, path = path))
  }
  list(value = NA_real_, source = "manual", month = "", path = path)
}

#' Labelled suggestion only. Callers must not copy this into the field.
fpa_treso_dso_estimate <- function(ar, sales) {
  ar <- suppressWarnings(as.numeric(ar))
  sales <- suppressWarnings(as.numeric(sales))
  if (!length(ar) || !length(sales) || !is.finite(ar[[1]]) || !is.finite(sales[[1]]) || sales[[1]] <= 0) return(NA_real_)
  fpa_treso_clamp("dso_cur", fpa_treso_js_round(ar[[1]] * 30 / sales[[1]]))
}

#' Screen range. A large cash balance otherwise leaves the curve on the far right.
fpa_treso_plot_span <- function(res) {
  g <- fpa_treso_chart_geom(res)
  gap <- max(0, res$start - res$floor)
  y_max <- fpa_treso_nice_ceil(max(g$y_max, if (gap > 0) gap / 4 else 0))
  if (!is.finite(y_max) || y_max <= 0) y_max <- g$y_max
  list(y_max = y_max, y_min = -y_max / 4, x_max = max(as.numeric(g$x_max), 12))
}

#' Prefill from an fpa_run() result or from the loaded Shiny pack.
#' Missing inputs stay NA. The website example figures are never filled in.
#' Sum the statement lines the user's map sends to these ids, for one month.
#' This is the file amount, before the engine folds other rules into the same column.
#' A workbook is not a CSV. read.csv on it warns and returns no rows.
.fpa_treso_book <- new.env(parent = emptyenv())

fpa_treso_line_sum_book <- function(config, path, period, ids) {
  map <- config$line_map
  wanted <- tryCatch(
    names(map)[vapply(map, function(v) as.character(v) %in% ids, logical(1))],
    error = function(e) character()
  )
  if (!length(wanted)) return(NA_real_)
  info <- tryCatch(file.info(path), error = function(e) NULL)
  key <- paste(
    normalizePath(path, winslash = "/", mustWork = FALSE),
    if (is.null(info)) "" else paste(info$mtime, info$size),
    sep = "|"
  )
  long <- NULL
  if (identical(get0("key", envir = .fpa_treso_book, inherits = FALSE), key)) {
    long <- get0("long", envir = .fpa_treso_book, inherits = FALSE)
  } else {
    rd <- tryCatch(fpa_read_financial_source(config, "pnl_actuals"), error = function(e) NULL)
    long <- if (is.list(rd) && isTRUE(rd$ok)) rd$long else NULL
    assign("key", key, envir = .fpa_treso_book)
    assign("long", long, envir = .fpa_treso_book)
  }
  if (!is.data.frame(long) || !all(c("libelle", "period_end", "montant") %in% names(long))) return(NA_real_)
  pe <- as.character(long$period_end)
  parsed <- suppressWarnings(as.Date(pe))
  month <- ifelse(is.na(parsed), NA_character_, format(parsed, "%Y-%m"))
  grain <- if ("grain" %in% names(long)) as.character(long$grain) else rep("", nrow(long))
  hit <- as.character(long$libelle) %in% wanted & (pe == period | (month == period & grain != "year"))
  vals <- suppressWarnings(as.numeric(long$montant[hit]))
  if (!any(is.finite(vals))) return(NA_real_)
  sum(vals[is.finite(vals)])
}

fpa_treso_line_sum <- function(config, period, ids) {
  if (is.null(config) || is.null(config$line_map) || !nzchar(period %||% "")) return(NA_real_)
  path <- as.character(config$paths$pnl_actuals %||% "")
  if (!nzchar(path) || !file.exists(path)) return(NA_real_)
  if (identical(tryCatch(fpa_sniff_kind(path), error = function(e) "csv"), "excel")) {
    return(fpa_treso_line_sum_book(config, path, period, ids))
  }
  raw <- tryCatch(utils::read.csv(path, stringsAsFactors = FALSE, fileEncoding = "UTF-8"), error = function(e) NULL)
  if (!is.data.frame(raw)) return(NA_real_)
  src <- NULL
  sources <- config$sources
  if (is.list(sources)) {
    for (s in sources) {
      if (is.list(s) && identical(as.character(s$file_role %||% ""), "pnl_actuals")) src <- s
    }
  }
  cmap <- if (is.list(src)) src$column_map else NULL
  col_lab <- as.character(if (is.list(cmap)) cmap$libelle %||% "libelle" else "libelle")
  col_per <- as.character(if (is.list(cmap)) cmap$periode %||% "periode" else "periode")
  col_amt <- as.character(if (is.list(cmap)) cmap$montant %||% "montant" else "montant")
  if (!all(c(col_lab, col_per, col_amt) %in% names(raw))) return(NA_real_)
  map <- config$line_map
  wanted <- names(map)[vapply(map, function(v) as.character(v) %in% ids, logical(1))]
  if (!length(wanted)) return(NA_real_)
  rows <- raw[as.character(raw[[col_per]]) == period & as.character(raw[[col_lab]]) %in% wanted, , drop = FALSE]
  vals <- suppressWarnings(as.numeric(rows[[col_amt]]))
  if (!any(is.finite(vals))) return(NA_real_)
  sum(vals[is.finite(vals)])
}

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
  wide <- if (is.list(assum)) assum$wide else NULL
  mech <- !is.null(config) && isTRUE(fpa_mechanism_on(config, "dso_dpo_dio"))
  dso_hit <- tryCatch(
    fpa_treso_dso_lookup(config, closed, wide, mech),
    error = function(e) list(value = NA_real_, source = "manual", month = "", path = "")
  )
  dso <- dso_hit$value
  if (!is.finite(dso)) dso <- NA_real_
  ar <- NA_real_
  if (!is.null(opening) && !is.null(names(opening)) && any(toupper(names(opening)) == "AR")) {
    ar <- fpa_open_num(opening, "AR", default = NA_real_)
  }
  if (!is.finite(ar) && nzchar(closed)) ar <- fpa_treso_num_at(source$bs %||% source$finance$bs, closed, "AR")
  estimate <- fpa_treso_dso_estimate(ar, sales)
  flows <- fpa_treso_flow_choices(cash, status)
  declared <- source$declared_balance %||% NA_real_
  declared_date <- source$declared_date %||% ""
  banks <- fpa_treso_bank_choice(if (identical(bank_from, "close")) bank else NA_real_, closed, declared, declared_date, opening_cash)
  stored <- list(set = FALSE, value = NA_real_)
  if (!is.null(config)) {
    stored <- tryCatch(fpa_cash_floor_stored(config), error = function(e) list(set = FALSE, value = NA_real_))
  }
  hint <- fpa_treso_line_sum(config, closed, c("PAYROLL", "OPEX_OTHER"))
  if (isTRUE(stored$set)) {
    floor <- stored$value
    floor_from <- "stored"
  } else if (is.finite(hint)) {
    floor <- hint
    floor_from <- "suggestion"
  } else {
    floor <- NA_real_
    floor_from <- "missing"
  }
  dso_new <- if (is.finite(dso)) fpa_treso_clamp("dso_new", dso + FPA_TRESO_DSO_OFFSET) else NA_real_
  missing <- character(0)
  if (!is.finite(bank)) missing <- c(missing, "bank")
  if (!is.finite(flow)) missing <- c(missing, "flow")
  if (!is.finite(sales)) missing <- c(missing, "sales")
  if (!is.finite(dso)) missing <- c(missing, "dso_cur")
  if (!is.finite(floor)) missing <- c(missing, "floor")
  list(
    bank = bank, flow = flow, sales = sales, dso_cur = dso, floor = floor, floor_from = floor_from,
    floor_hint = hint, dso_new = dso_new,
    period = closed, bank_from = bank_from, opening_cash = opening_cash, missing = missing,
    flows = flows, banks = banks, dso_source = dso_hit$source, dso_month = dso_hit$month,
    dso_path = dso_hit$path, estimate = estimate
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

#' Marker label side: right of the point in the left half of the axis, left of it in the right half,
#' so « mois 8 · août 2027 » stays inside a narrow panel.
fpa_treso_point_textpos <- function(px, x_max) {
  px <- suppressWarnings(as.numeric(px))
  x_max <- suppressWarnings(as.numeric(x_max))
  if (!length(px) || !is.finite(px[[1]]) || !length(x_max) || !is.finite(x_max[[1]]) || x_max[[1]] <= 0) return("top right")
  if (px[[1]] > x_max[[1]] / 2) "top left" else "top right"
}

fpa_treso_plotly <- function(res) {
  if (!requireNamespace("plotly", quietly = TRUE)) return(NULL)
  g <- fpa_treso_chart_geom(res)
  after <- fpa_treso_curve(res$start, res$floor, g$y_max, g$x_max)
  y_ticks <- c(0, g$range / 2, g$range)
  x_ticks <- c(0, g$x_max / 2, g$x_max)
  x_text <- c("0", sprintf("%.0f", x_ticks[[2]]), paste(sprintf("%.0f", x_ticks[[3]]), fpa_screen("runway_axis_months")))
  money_text <- function(v) vapply(v, fpa_treso_format_money, character(1))
  pal <- fpa_plotly_colors()
  p <- plotly::plot_ly(height = 230)
  if (res$release != 0) {
    before <- fpa_treso_curve(res$bank, res$floor, g$y_max, g$x_max)
    p <- plotly::add_trace(
      p, data = before, x = ~month, y = ~burn, type = "scatter", mode = "lines",
      name = fpa_screen("runway_legend_before"),
      text = money_text(before$burn),
      line = list(color = pal$muted, dash = "dash", width = 1.5),
      hovertemplate = "%{text}<extra></extra>"
    )
  }
  p <- plotly::add_trace(
    p, data = after, x = ~month, y = ~burn, type = "scatter", mode = "lines",
    name = fpa_screen("runway_legend_after"),
    text = money_text(after$burn),
    line = list(color = pal$inflow, width = 2.4),
    hovertemplate = "%{text}<extra></extra>"
  )
  px <- if (identical(g$point$kind, "never")) g$x_max else if (identical(g$point$kind, "already")) 0 else res$month
  py <- if (identical(g$point$kind, "runway")) -res$flow else max(-res$flow, g$y_min)
  point_lab <- if (identical(g$point$kind, "already")) {
    fpa_screen("banner_runway_slot_already")
  } else if (identical(g$point$kind, "never")) {
    fpa_screen("banner_runway_slot_never")
  } else {
    fpa_banner_when(res$as_of, res$month)
  }
  p <- plotly::add_trace(
    p, x = px, y = py, type = "scatter", mode = "markers+text",
    name = point_lab, text = point_lab, textposition = fpa_treso_point_textpos(px, g$x_max), cliponaxis = FALSE,
    marker = list(size = 11, color = if (isTRUE(res$already)) pal$outflow else pal$inflow),
    hoverinfo = "skip", showlegend = FALSE
  )
  fpa_plotly_layout(
    p,
    xaxis = list(
      title = fpa_screen("runway_axis_time"), range = c(0, g$x_max), zeroline = FALSE,
      tickmode = "array", tickvals = x_ticks, ticktext = x_text
    ),
    yaxis = list(
      title = "", range = c(g$y_min, g$y_max),
      zeroline = TRUE,
      tickmode = "array", tickvals = y_ticks, ticktext = vapply(y_ticks, fpa_treso_axis_label, character(1))
    ),
    margin = list(l = 52, r = 12, t = 28, b = 64),
    legend = list(orientation = "h", x = 0, y = -0.35),
    paper_bgcolor = "#fff", plot_bgcolor = "#fff",
    annotations = list(list(
      x = 0, y = g$y_max, xref = "x", yref = "y",
      text = fpa_screen("runway_axis_burn"), showarrow = FALSE,
      xanchor = "left", yanchor = "bottom", font = fpa_plotly_font(11)
    ), list(
      x = g$x_max / 2, y = g$y_min / 2, xref = "x", yref = "y",
      text = fpa_screen("runway_zone"), showarrow = FALSE,
      font = fpa_plotly_font(11, pal$muted)
    )),
    shapes = list(
      list(
        type = "rect", xref = "x", yref = "y", x0 = 0, x1 = g$x_max, y0 = g$y_min, y1 = 0,
        fillcolor = "#ece6da", line = list(width = 0), layer = "below"
      ),
      list(
        type = "line", xref = "x", yref = "y", x0 = px, x1 = px, y0 = py, y1 = g$y_min,
        line = list(color = if (isTRUE(res$already)) pal$outflow else pal$inflow, width = 1, dash = "dot")
      )
    )
  )
}

fpa_treso_base_draw <- function(res) {
  g <- fpa_treso_chart_geom(res)
  after <- fpa_treso_curve(res$start, res$floor, g$y_max, g$x_max)
  op <- graphics::par(mar = c(4.2, 4.6, 1.4, 0.6))
  on.exit(graphics::par(op), add = TRUE)
  y_ticks <- c(0, g$range / 2, g$range)
  graphics::plot(
    NA, xlim = c(0, g$x_max), ylim = c(g$y_min, g$y_max),
    xlab = fpa_screen("runway_axis_time"), ylab = "",
    yaxt = "n", xaxt = "n", bty = "n"
  )
  graphics::title(main = fpa_screen("runway_axis_burn"), cex.main = 0.8, font.main = 1, adj = 0)
  graphics::axis(2, at = y_ticks, labels = vapply(y_ticks, fpa_treso_axis_label, character(1)), las = 1)
  graphics::axis(1, at = c(0, g$x_max / 2, g$x_max), labels = c("0", sprintf("%.0f", g$x_max / 2), paste(sprintf("%.0f", g$x_max), fpa_screen("runway_axis_months"))))
  graphics::rect(0, g$y_min, g$x_max, 0, col = "#ece6da", border = NA)
  graphics::text(g$x_max / 2, g$y_min / 2, fpa_screen("runway_zone"), cex = 0.7, col = "#5c6b72")
  graphics::abline(h = 0, col = "#8a8175")
  if (res$release != 0) {
    before <- fpa_treso_curve(res$bank, res$floor, g$y_max, g$x_max)
    graphics::lines(before$month, before$burn, col = "#8a8175", lty = 2, lwd = 1.5)
  }
  graphics::lines(after$month, after$burn, col = "#1f4e5f", lwd = 2.4)
  px <- if (identical(g$point$kind, "never")) g$x_max else if (identical(g$point$kind, "already")) 0 else res$month
  py <- if (identical(g$point$kind, "runway")) -res$flow else max(-res$flow, g$y_min)
  graphics::segments(px, py, px, g$y_min, col = if (isTRUE(res$already)) "#8c3a3a" else "#1f4e5f", lty = 3)
  graphics::points(px, py, pch = 16, cex = 1.4, col = if (isTRUE(res$already)) "#8c3a3a" else "#1f4e5f")
  point_lab <- if (identical(g$point$kind, "already")) {
    fpa_screen("banner_runway_slot_already")
  } else if (identical(g$point$kind, "never")) {
    fpa_screen("banner_runway_slot_never")
  } else {
    fpa_banner_when(res$as_of, res$month)
  }
  graphics::text(px, py, point_lab, pos = 3, cex = 0.7, col = "#0f2f3a")
  legs <- fpa_screen("runway_legend_after")
  cols <- "#1f4e5f"
  ltys <- 1
  lwds <- 2.4
  if (res$release != 0) {
    legs <- c(fpa_screen("runway_legend_before"), legs)
    cols <- c("#8a8175", cols)
    ltys <- c(2, ltys)
    lwds <- c(1.5, lwds)
  }
  graphics::legend("bottom", legend = legs, col = cols, lty = ltys, lwd = lwds, horiz = TRUE, bty = "n", cex = 0.7)
  invisible(g)
}
