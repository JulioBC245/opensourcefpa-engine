# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-copper.R — Copper price move on the user's own accounts.
# LAST CHANGE: 2026-12-03
# The calculation price and the history are the website snapshot of 2026-11-24, kept in this file.
# The only connection is fpa_copper_comex_fetch: one GET to the website endpoint for the indicative COMEX line.

#' Whole euros, half away from zero. Same step as the website roundEuro.
fpa_copper_round_euro <- function(n) {
  n <- suppressWarnings(as.numeric(n))
  if (!length(n) || !is.finite(n[[1]])) return(0)
  sign(n[[1]]) * floor(abs(n[[1]]) + 0.5 + 1e-9)
}

fpa_copper_pct_num <- function(n, digits = 2L) {
  n <- suppressWarnings(as.numeric(n))
  if (!length(n) || !is.finite(n[[1]])) return(NA_real_)
  scale <- 10^as.integer(digits)
  sign(n[[1]]) * floor(abs(n[[1]]) * scale + 0.5 + 1e-9) / scale
}

fpa_copper_format_pct <- function(n, lang = "fr") {
  r <- fpa_copper_pct_num(n, 2L)
  if (!is.finite(r)) return("")
  body <- formatC(abs(r), format = "f", digits = 2)
  if (!identical(lang, "en")) body <- gsub(".", ",", body, fixed = TRUE)
  unit <- if (identical(lang, "en")) "%" else "\u00a0%"
  paste0(if (r < 0) "\u2212" else "", body, unit)
}

#' Margin gap in points, with no percent sign. Plural when the raw gap reaches 2.
fpa_copper_point_text <- function(delta, lang = "fr") {
  delta <- suppressWarnings(as.numeric(delta))
  if (!length(delta) || !is.finite(delta[[1]])) return("")
  r <- fpa_copper_pct_num(delta[[1]], 2L)
  body <- formatC(abs(r), format = "f", digits = 2)
  if (!identical(lang, "en")) body <- gsub(".", ",", body, fixed = TRUE)
  word <- if (identical(lang, "en")) {
    if (abs(delta[[1]]) < 2) "pt" else "pts"
  } else {
    if (abs(delta[[1]]) < 2) "point" else "points"
  }
  sign <- if (r > 0) "+" else if (r < 0) "\u2212" else ""
  paste0(sign, body, " ", word)
}

#' Website copperCompute. Intermediates stay unrounded until roundEuro.
fpa_copper_compute <- function(ca, mat_pct, tonnes, other_pct, opex_pct, d_price_pct, pass_pct, eur_per_tonne) {
  ca <- suppressWarnings(as.numeric(ca))
  mat_pct <- suppressWarnings(as.numeric(mat_pct))
  tonnes <- suppressWarnings(as.numeric(tonnes))
  other_pct <- suppressWarnings(as.numeric(other_pct))
  opex_pct <- suppressWarnings(as.numeric(opex_pct))
  d_price_pct <- suppressWarnings(as.numeric(d_price_pct))
  pass_pct <- suppressWarnings(as.numeric(pass_pct))
  eur_per_tonne <- suppressWarnings(as.numeric(eur_per_tonne))
  if (!is.finite(other_pct)) other_pct <- 0
  if (!is.finite(opex_pct)) opex_pct <- 0
  if (!is.finite(d_price_pct)) d_price_pct <- 0
  if (!is.finite(pass_pct)) pass_pct <- 0
  mat <- ca * mat_pct / 100
  cu <- tonnes * eur_per_tonne
  other <- ca * other_pct / 100
  opex <- ca * opex_pct / 100
  gm <- ca - mat - other
  ebitda <- gm - opex
  d_cost <- cu * d_price_pct / 100
  d_rev <- d_cost * pass_pct / 100
  ca2 <- ca + d_rev
  mat2 <- mat + d_cost
  cu2 <- cu + d_cost
  gm2 <- ca2 - mat2 - other
  ebitda2 <- gm2 - opex
  d_ebitda <- ebitda2 - ebitda
  list(
    CA = fpa_copper_round_euro(ca), mat = fpa_copper_round_euro(mat), cu = fpa_copper_round_euro(cu),
    other = fpa_copper_round_euro(other), gm = fpa_copper_round_euro(gm), opex = fpa_copper_round_euro(opex),
    ebitda = fpa_copper_round_euro(ebitda),
    CA2 = fpa_copper_round_euro(ca2), mat2 = fpa_copper_round_euro(mat2), cu2 = fpa_copper_round_euro(cu2),
    other2 = fpa_copper_round_euro(other), gm2 = fpa_copper_round_euro(gm2), opex2 = fpa_copper_round_euro(opex),
    ebitda2 = fpa_copper_round_euro(ebitda2),
    dCost = fpa_copper_round_euro(d_cost), dRev = fpa_copper_round_euro(d_rev),
    dEbitda = fpa_copper_round_euro(d_ebitda), dMonth = fpa_copper_round_euro(d_ebitda / 12),
    m1 = if (is.finite(ca) && ca != 0) ebitda / ca * 100 else NA_real_,
    m2 = if (is.finite(ca2) && ca2 != 0) ebitda2 / ca2 * 100 else NA_real_,
    lift = if (is.finite(ca) && ca != 0) (d_cost * (1 - pass_pct / 100)) / ca * 100 else NA_real_,
    cuShare = if (is.finite(mat) && mat > 0) cu / mat * 100 else 0,
    shocked = fpa_copper_round_euro(eur_per_tonne * (1 + d_price_pct / 100)),
    d_price_pct = d_price_pct,
    warn = is.finite(mat) && mat > 0 && is.finite(cu) && cu > mat
  )
}

fpa_copper_csv_path <- function(config) {
  pnl <- ""
  if (is.list(config) && is.list(config$paths)) pnl <- as.character(config$paths$pnl_actuals %||% "")
  if (!nzchar(pnl)) return("")
  file.path(dirname(pnl), "matieres.csv")
}

fpa_copper_csv_read <- function(path, material = "copper") {
  empty <- list(tonnes = NA_real_, price = NA_real_, period = "")
  path <- as.character(path %||% "")
  if (!nzchar(path) || !file.exists(path)) return(empty)
  raw <- tryCatch(utils::read.csv(path, stringsAsFactors = FALSE, fileEncoding = "UTF-8"), error = function(e) NULL)
  if (!is.data.frame(raw) || !all(c("material", "tonnes", "price") %in% names(raw))) return(empty)
  hit <- raw[tolower(as.character(raw$material)) == tolower(material), , drop = FALSE]
  if (!nrow(hit)) return(empty)
  last <- hit[nrow(hit), , drop = FALSE]
  list(
    tonnes = suppressWarnings(as.numeric(last$tonnes[[1]])),
    price = suppressWarnings(as.numeric(last$price[[1]])),
    period = if ("period" %in% names(last)) as.character(last$period[[1]]) else ""
  )
}

fpa_copper_csv_write <- function(path, period, material, tonnes, price) {
  path <- as.character(path %||% "")
  if (!nzchar(path)) return(FALSE)
  tonnes <- suppressWarnings(as.numeric(tonnes))
  price <- suppressWarnings(as.numeric(price))
  if (!is.finite(tonnes) || !is.finite(price)) return(FALSE)
  raw <- if (file.exists(path)) {
    tryCatch(utils::read.csv(path, stringsAsFactors = FALSE, fileEncoding = "UTF-8"), error = function(e) NULL)
  } else {
    NULL
  }
  if (!is.data.frame(raw) || !all(c("period", "material", "tonnes", "price") %in% names(raw))) {
    raw <- data.frame(period = character(), material = character(), tonnes = numeric(), price = numeric(), stringsAsFactors = FALSE)
  }
  row <- data.frame(period = as.character(period %||% ""), material = as.character(material), tonnes = tonnes, price = price, stringsAsFactors = FALSE)
  same <- tolower(as.character(raw$material)) == tolower(material) & as.character(raw$period) == as.character(period)
  if (any(same)) raw[max(which(same)), ] <- row else raw <- rbind(raw, row)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(raw, path, row.names = FALSE, fileEncoding = "UTF-8")
  TRUE
}

#' csv and manual work. cloud is a stub: no connection, no token, no address.
fpa_raw_material_price <- function(material = "copper", source = "csv", path = "", manual_tonnes = NA_real_, manual_price = NA_real_) {
  source <- tolower(trimws(as.character(source %||% "csv")))
  if (identical(source, "cloud")) {
    return(list(ok = FALSE, source = "cloud", tonnes = NA_real_, price = NA_real_, period = "", reason = "stub"))
  }
  if (identical(source, "manual")) {
    tonnes <- suppressWarnings(as.numeric(manual_tonnes))
    price <- suppressWarnings(as.numeric(manual_price))
    return(list(
      ok = is.finite(tonnes) && is.finite(price), source = "manual",
      tonnes = tonnes, price = price, period = "", reason = ""
    ))
  }
  hit <- fpa_copper_csv_read(path, material)
  list(
    ok = is.finite(hit$tonnes) && is.finite(hit$price), source = "csv",
    tonnes = hit$tonnes, price = hit$price, period = hit$period,
    reason = if (is.finite(hit$tonnes) && is.finite(hit$price)) "" else "missing"
  )
}

#' Website example company (fpa-web lib/events/registry.ts, pnlDefaults): 58 t of copper a year on 8 000 000 € of revenue.
FPA_COPPER_WEB_TONNES <- 58
FPA_COPPER_WEB_TURNOVER <- 8000000

#' The website tonnage scaled to the dossier: 58 t × annual revenue / 8 000 000 €, whole tonnes.
#' Copper must stay under the materials line: when tonnes × price reaches materials purchases,
#' the tonnage drops to the largest whole number below it and capped is TRUE.
#' Only the Exemple SAS sample dossier receives it, and the screen labels it.
fpa_copper_scaled_tonnes <- function(ca, mat_pct, price) {
  ca <- suppressWarnings(as.numeric(ca %||% NA_real_))
  mat_pct <- suppressWarnings(as.numeric(mat_pct %||% NA_real_))
  price <- suppressWarnings(as.numeric(price %||% NA_real_))
  if (!length(ca) || !is.finite(ca[[1]]) || ca[[1]] <= 0) {
    return(list(tonnes = NA_real_, factor = NA_real_, capped = FALSE, scaled = NA_real_))
  }
  f <- ca[[1]] / FPA_COPPER_WEB_TURNOVER
  t <- max(0, fpa_copper_round_euro(FPA_COPPER_WEB_TONNES * f))
  scaled <- t
  mat <- if (length(mat_pct) && is.finite(mat_pct[[1]])) ca[[1]] * mat_pct[[1]] / 100 else NA_real_
  capped <- FALSE
  if (is.finite(mat) && length(price) && is.finite(price[[1]]) && price[[1]] > 0 && t * price[[1]] >= mat) {
    t <- max(0, ceiling(mat / price[[1]]) - 1)
    capped <- TRUE
  }
  list(tonnes = t, factor = f, capped = capped, scaled = scaled)
}

fpa_copper_is_example <- function(config) {
  name <- if (is.list(config) && is.list(config$company)) as.character(config$company$name %||% "") else ""
  identical(trimws(name), "Exemple SAS")
}

#' Prefill from the last closed year. Tonnes and the price stay empty unless the CSV has them.
fpa_copper_map <- function(source) {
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
    ca = NA_real_, mat_pct = NA_real_, opex_pct = NA_real_, other_pct = NA_real_,
    tonnes = NA_real_, tonnes_src = "", price = fpa_copper_snapshot_raw$latest$cash_eur_t, price_src = "snapshot",
    year = "", kind = "",
    path = fpa_copper_csv_path(config),
    missing = c("ca", "mat", "tonnes")
  )
  if (!is.data.frame(pnl) || !nrow(pnl) || !("periode" %in% names(pnl))) return(empty)
  closed <- as.character(pnl$periode)
  if (is.data.frame(status) && all(c("periode", "status") %in% names(status))) {
    keep <- status$periode[as.character(status$status) != "forecast"]
    closed <- intersect(closed, as.character(keep))
  }
  if (!length(closed)) return(empty)
  years <- substr(closed, 1L, 4L)
  full <- NULL
  for (y in unique(years)) {
    if (length(closed[years == y]) >= 12L) full <- y
  }
  if (!is.null(full)) {
    months <- closed[years == full]
    year <- full
    kind <- "year"
  } else {
    months <- tail(closed, 12L)
    year <- paste(months[[1]], months[[length(months)]], sep = " \u2013 ")
    kind <- "span"
  }
  sum_line <- function(id) {
    if (!(id %in% names(pnl))) return(NA_real_)
    vals <- suppressWarnings(as.numeric(pnl[as.character(pnl$periode) %in% months, id]))
    if (!any(is.finite(vals))) return(NA_real_)
    sum(vals, na.rm = TRUE)
  }
  rev <- sum_line("REV")
  cogs <- sum_line("COGS")
  pay <- sum_line("PAYROLL")
  oth <- sum_line("OPEX_OTHER")
  mat_pct <- if (is.finite(rev) && rev > 0 && is.finite(cogs)) cogs / rev * 100 else NA_real_
  opex_pct <- if (is.finite(rev) && rev > 0 && (is.finite(pay) || is.finite(oth))) {
    (if (is.finite(pay)) pay else 0) + (if (is.finite(oth)) oth else 0)
  } else {
    NA_real_
  }
  if (is.finite(opex_pct)) opex_pct <- opex_pct / rev * 100
  hit <- fpa_raw_material_price("copper", "csv", empty$path)
  missing <- character()
  if (!is.finite(rev) || rev == 0) missing <- c(missing, "ca")
  if (!is.finite(mat_pct)) missing <- c(missing, "mat")
  price <- hit$price
  price_src <- "csv"
  if (!is.finite(price)) {
    price <- fpa_copper_snapshot_raw$latest$cash_eur_t
    price_src <- "snapshot"
  }
  tonnes <- hit$tonnes
  tonnes_src <- if (is.finite(tonnes)) "csv" else ""
  example <- NULL
  if (!is.finite(tonnes) && fpa_copper_is_example(config)) {
    example <- fpa_copper_scaled_tonnes(rev, mat_pct, price)
    tonnes <- example$tonnes
    tonnes_src <- if (is.finite(tonnes)) "example" else ""
  }
  if (!is.finite(tonnes)) missing <- c(missing, "tonnes")
  list(
    ca = rev, mat_pct = mat_pct, opex_pct = opex_pct, other_pct = NA_real_,
    tonnes = tonnes, tonnes_src = tonnes_src, price = price, price_src = price_src, year = year, kind = kind,
    path = empty$path, missing = missing,
    tonnes_factor = if (is.null(example)) NA_real_ else example$factor,
    tonnes_capped = isTRUE(example$capped),
    tonnes_scaled = if (is.null(example)) NA_real_ else example$scaled
  )
}

fpa_copper_lb_per_tonne <- 2204.62262185
fpa_copper_comex_url <- "https://opensourcefpa.com/api/market/copper"

#' Parsed snapshot: latest prices and one data frame per range (date, usd_t, eur_t).
fpa_copper_snapshot <- function() {
  raw <- fpa_copper_snapshot_raw
  series <- lapply(raw$series, function(txt) {
    parts <- strsplit(strsplit(txt, "|", fixed = TRUE)[[1]], " ", fixed = TRUE)
    data.frame(
      date = vapply(parts, `[[`, "", 1L),
      usd_t = as.numeric(vapply(parts, `[[`, "", 2L)),
      eur_t = as.numeric(vapply(parts, `[[`, "", 3L)),
      stringsAsFactors = FALSE
    )
  })
  list(as_of = raw$as_of, latest = raw$latest, series = series)
}

#' "24 novembre 2026" / "24 November 2026".
fpa_copper_date_long <- function(iso, lang = "fr") {
  d <- suppressWarnings(as.Date(as.character(iso %||% "")))
  if (!length(d) || is.na(d)) return("")
  m <- as.integer(format(d, "%m"))
  key <- paste0("month_", m)
  name <- if (exists("fpa_copy") && !is.null(fpa_copy[[key]])) unname(fpa_copy[[key]][[if (identical(lang, "en")) "en" else "fr"]]) else format(d, "%B")
  paste(as.integer(format(d, "%d")), name, format(d, "%Y"))
}

fpa_copper_fmt_dec <- function(n, digits, lang = "fr") {
  n <- suppressWarnings(as.numeric(n))
  if (!length(n) || !is.finite(n[[1]])) return("")
  txt <- formatC(abs(n[[1]]), format = "f", digits = digits, big.mark = if (identical(lang, "en")) "," else "\u202f")
  if (!identical(lang, "en")) {
    txt <- gsub(".", "#", txt, fixed = TRUE)
    txt <- gsub("#", ",", txt, fixed = TRUE)
  }
  paste0(if (n[[1]] < 0) "\u2212" else "", txt)
}

#' Website fmtIntPct: no decimals when the value is whole, up to two otherwise.
fpa_copper_int_pct <- function(n, lang = "fr") {
  r <- fpa_copper_pct_num(n, 2L)
  if (!is.finite(r)) return("")
  d <- if (abs(r - round(r)) < 1e-9) 0L else if (abs(r * 10 - round(r * 10)) < 1e-9) 1L else 2L
  paste0(fpa_copper_fmt_dec(r, d, lang), if (identical(lang, "en")) "%" else "\u00a0%")
}

#' Chart value in the chosen unit: "10 978 €/t" or "5,459 USD/lb".
fpa_copper_chart_value <- function(v, unit = "eur", lang = "fr") {
  if (identical(unit, "lb")) {
    s <- fpa_copper_fmt_dec(v, 3L, lang)
    return(if (identical(lang, "en")) paste0("USD ", s, "/lb") else paste0(s, " USD/lb"))
  }
  paste0(fpa_treso_format_money(v, lang), "/t")
}

#' Copy text for an explicit language, so the helpers stay testable outside a session.
fpa_copper_txt <- function(key, lang = "fr", ...) {
  item <- fpa_copy[[key]]
  if (is.null(item)) return("")
  txt <- unname(item[[if (identical(lang, "en")) "en" else "fr"]])
  if (!length(list(...))) return(txt)
  sprintf(txt, ...)
}

#' Tonnes as the screen shows them: "9 t".
fpa_copper_tonnes_text <- function(t, lang = "fr") {
  t <- suppressWarnings(as.numeric(t))
  if (!length(t) || !is.finite(t[[1]])) return("")
  paste0(fpa_treso_group_digits(fpa_copper_round_euro(t[[1]]), if (identical(lang, "en")) "," else "\u202f"), "\u00a0t")
}

#' Label and optional « À noter » for the scaled example tonnage. Empty when the tonnage is not the example.
fpa_copper_example_lines <- function(mapped, tonnes, lang = "fr") {
  out <- list(label = "", note = "")
  if (!isTRUE(mapped$tonnes_src == "example") || !is.finite(tonnes) || !isTRUE(abs(tonnes - mapped$tonnes) < 1e-9)) return(out)
  fac <- formatC(mapped$tonnes_factor, format = "f", digits = 2, decimal.mark = if (identical(lang, "en")) "." else ",")
  t_txt <- fpa_treso_group_digits(fpa_copper_round_euro(tonnes), if (identical(lang, "en")) "," else "\u202f")
  out$label <- fpa_copper_txt(
    "copper_tonnes_example", lang, t_txt, fac,
    fpa_treso_format_money(mapped$ca, lang), fpa_treso_format_money(FPA_COPPER_WEB_TURNOVER, lang)
  )
  if (isTRUE(mapped$tonnes_capped)) {
    out$note <- fpa_copper_txt(
      "copper_tonnes_capped", lang, t_txt,
      fpa_treso_group_digits(fpa_copper_round_euro(mapped$tonnes_scaled), if (identical(lang, "en")) "," else "\u202f")
    )
  }
  out
}

#' Price block lines, same wording as the website renderPrice.
fpa_copper_price_lines <- function(snap, comex = NULL, lang = "fr") {
  q <- snap$latest
  pd <- fpa_copper_date_long(q$date, lang)
  usd <- fpa_copper_fmt_dec(q$cash_usd_t, 2L, lang)
  fx <- fpa_copper_fmt_dec(q$eur_per_usd, 5L, lang)
  eur <- paste0(fpa_treso_format_money(q$cash_eur_t, lang), "/t")
  cx <- ""
  if (is.list(comex) && isTRUE(comex$ok) && is.finite(comex$eur_per_tonne)) {
    cx <- fpa_copper_txt("copper_px_comex", lang, paste0(fpa_treso_format_money(comex$eur_per_tonne, lang), "/t"))
  }
  list(
    value = fpa_copper_txt("copper_px_value", lang, eur),
    source = paste0(fpa_copper_txt("copper_px_stale", lang), fpa_copper_txt("copper_px_src", lang, pd, usd, pd, fx)),
    comex = cx
  )
}

#' One GET to the website endpoint. Any failure returns ok = FALSE and the page drops the COMEX line.
fpa_copper_comex_fetch <- function(url = fpa_copper_comex_url, timeout = 5) {
  out <- list(ok = FALSE, eur_per_tonne = NA_real_, usd_per_lb = NA_real_, date = "")
  if (!isTRUE(getOption("fpa.copper_live", TRUE))) return(out)
  old <- options(timeout = timeout)
  on.exit(options(old), add = TRUE)
  txt <- tryCatch(suppressWarnings(readLines(url, warn = FALSE, encoding = "UTF-8")), error = function(e) NULL)
  if (!length(txt)) return(out)
  j <- tryCatch(jsonlite::fromJSON(paste(txt, collapse = "\n"), simplifyVector = FALSE), error = function(e) NULL)
  cx <- if (is.list(j)) j$comex else NULL
  eur <- suppressWarnings(as.numeric(cx$eurPerTonne %||% NA))
  if (!length(eur) || !is.finite(eur) || eur <= 0) return(out)
  list(
    ok = TRUE, eur_per_tonne = eur,
    usd_per_lb = suppressWarnings(as.numeric(cx$usdPerLb %||% NA)),
    date = as.character(cx$priceDate %||% "")
  )
}

#' History chart as inline SVG, plus the change, 3-month and source lines. Same geometry as the website.
fpa_copper_chart <- function(snap, range = "10Y", unit = "eur", lang = "fr", width = 720) {
  if (!(range %in% c("1Y", "5Y", "10Y"))) range <- "10Y"
  if (!(unit %in% c("eur", "lb"))) unit <- "eur"
  src <- fpa_copper_txt("copper_chart_src", lang)
  pts <- snap$series[[range]]
  if (!is.data.frame(pts) || !nrow(pts)) {
    return(list(svg = "", change = fpa_copper_txt("copper_chart_na", lang), three = "", source = src, values = numeric()))
  }
  vals <- if (identical(unit, "lb")) pts$usd_t / fpa_copper_lb_per_tonne else pts$eur_t
  lo <- min(vals)
  hi <- max(vals)
  if (hi == lo) hi <- lo + 1
  W <- max(240, round(width))
  H <- 88; padT <- 8; padB <- 16; padL <- 2; padR <- 36
  plotW <- W - padL - padR
  plotH <- H - padT - padB
  n <- length(vals)
  x_at <- function(i) padL + if (n == 1) 0 else (i - 1) / (n - 1) * plotW
  y_at <- function(v) padT + (1 - (v - lo) / (hi - lo)) * plotH
  xs <- vapply(seq_len(n), x_at, 0)
  ys <- y_at(vals)
  f1 <- function(v) formatC(v, format = "f", digits = 1)
  line <- paste0(ifelse(seq_len(n) == 1, "M", "L"), f1(xs), ",", f1(ys), collapse = "")
  area <- paste0("M", xs[[1]], ",", padT + plotH, paste0("L", f1(xs), ",", f1(ys), collapse = ""), "L", xs[[n]], ",", padT + plotH, "Z")
  first <- vals[[1]]
  last <- vals[[n]]
  chg <- (last - first) / first * 100
  chg_txt <- paste0(if (chg >= 0) "+" else "\u2212", fpa_copper_fmt_dec(abs(chg), 1L, lang), if (identical(lang, "en")) "%" else "\u00a0%")
  change <- fpa_copper_txt("copper_chart_change", lang, chg_txt, fpa_copper_txt(paste0("copper_over_", range), lang))
  yrs <- substr(pts$date, 1L, 4L)
  keep <- seq_len(n) == 1 | seq_len(n) == n | (as.integer(yrs) %% 2L == 0L)
  tick_x <- tapply(xs[keep], yrs[keep], function(v) v[[length(v)]])
  font <- "font-family=\"Segoe UI,system-ui,sans-serif\""
  ticks <- paste0(vapply(names(tick_x), function(y) {
    x <- tick_x[[y]]
    sprintf("<text x=\"%s\" y=\"%s\" fill=\"#3d4c54\" font-size=\"9\" text-anchor=\"%s\" %s>%s</text>", f1(x), H - 2, if (x < 14) "start" else "middle", font, y)
  }, ""), collapse = "")
  three <- if (identical(unit, "lb")) snap$latest$three_usd_lb else snap$latest$three_eur_t
  lx <- xs[[n]]; ly <- ys[[n]]
  tx <- min(W - 4, lx + 18); ty <- y_at(three)
  svg <- paste0(
    sprintf("<svg viewBox=\"0 0 %s %s\" preserveAspectRatio=\"none\" width=\"100%%\" height=\"%s\" role=\"img\">", W, H, H),
    "<defs><linearGradient id=\"cuGrad\" x1=\"0\" y1=\"0\" x2=\"0\" y2=\"1\"><stop offset=\"0%\" stop-color=\"#1f4e5f\" stop-opacity=\"0.28\"/><stop offset=\"100%\" stop-color=\"#1f4e5f\" stop-opacity=\"0.02\"/></linearGradient></defs>",
    sprintf("<path d=\"%s\" fill=\"url(#cuGrad)\"/>", area),
    sprintf("<path d=\"%s\" fill=\"none\" stroke=\"#1f4e5f\" stroke-width=\"1.6\"/>", line),
    sprintf("<circle cx=\"%s\" cy=\"%s\" r=\"3\" fill=\"#1f4e5f\"/>", f1(lx), f1(ly)),
    sprintf("<text x=\"%s\" y=\"%s\" fill=\"#1f4e5f\" font-size=\"10\" text-anchor=\"end\" %s>%s</text>", f1(lx - 2), f1(max(10, ly - 6)), font, fpa_copper_chart_value(last, unit, lang)),
    sprintf("<text x=\"2\" y=\"10\" fill=\"#3d4c54\" font-size=\"9\" %s>%s</text>", font, fpa_copper_chart_value(hi, unit, lang)),
    sprintf("<text x=\"2\" y=\"%s\" fill=\"#3d4c54\" font-size=\"9\" %s>%s</text>", padT + plotH, font, fpa_copper_chart_value(lo, unit, lang)),
    sprintf("<line x1=\"%s\" y1=\"%s\" x2=\"%s\" y2=\"%s\" stroke=\"#5c6774\" stroke-width=\"1\" stroke-dasharray=\"3 2\"/>", f1(lx), f1(ly), f1(tx), f1(ty)),
    sprintf("<circle cx=\"%s\" cy=\"%s\" r=\"2.5\" fill=\"none\" stroke=\"#5c6774\" stroke-width=\"1\"/>", f1(tx), f1(ty)),
    ticks,
    "</svg>"
  )
  three_txt <- fpa_copper_txt("copper_chart_3m", lang, fpa_copper_date_long(snap$latest$date, lang), fpa_copper_chart_value(three, unit, lang))
  list(svg = svg, change = change, three = three_txt, source = src, values = vals)
}

#' Website copper history snapshot of 2026-11-24 (LME cash via Westmetall, ECB conversion).
#' Copied from fpa-web data/copper-history-snapshot-2026-11-24.json. Points are date usd_per_tonne eur_per_tonne.
fpa_copper_snapshot_raw <- list(
  as_of = "2026-11-24",
  latest = list(date = "2026-11-24", cash_usd_t = 12035, three_usd_t = 12055, usd_per_eur = 1.0963, eur_per_usd = 0.91216, cash_eur_t = 10977.83, three_eur_t = 10996.08, three_usd_lb = 5.468056020346963),
  series = c(
    "1Y" = paste0(
      "2025-11-24 10795 9351.18|2025-11-25 10876 9415.64|2025-11-26 10978 9482.59|2025-11-27 10934 9437.25|2025-11-28 11004 9514.09|2025-12-01 11299 9702.04|",
      "2025-12-02 11285 9716.72|2025-12-03 11437 9802.02|2025-12-04 11472 9833.7|2025-12-05 11645 10000|2025-12-08 11695 10034.32|2025-12-09 11563.5 9936.84|",
      "2025-12-10 11645 10009.46|2025-12-11 11740 10022.2|2025-12-12 11816 10072.46|2025-12-15 11774.5 10018.29|2025-12-16 11636 9881.11|2025-12-17 11720 9998.29|",
      "2025-12-18 11721.5 10002.13|2025-12-19 11845 10113.56|2025-12-22 11940 10166.03|2025-12-23 12070 10240.96|2025-12-24 12253 10395.35|2025-12-29 12306 10458.95|",
      "2025-12-30 12512 10642.17|2025-12-31 12504 10641.7|2026-01-02 12571 10725.19|2026-01-05 12884 11045.95|2026-01-06 13269.5 11334.67|2026-01-07 13145 11250.43|",
      "2026-01-08 12885 11036.4|2026-01-09 13060 11218|2026-01-12 13310 11383.85|2026-01-13 13310 11420.97|2026-01-14 13335 11445.37|2026-01-15 13205 11360.12|",
      "2026-01-16 13000 11190.5|2026-01-19 13000 11177.03|2026-01-20 13059 11134.89|2026-01-21 12898 10987.31|2026-01-22 12632 10791.05|2026-01-23 12920.5 11003.66|",
      "2026-01-26 13195 11148.19|2026-01-27 12980 10881.05|2026-01-28 12994 10851.85|2026-01-29 13844 11567.51|2026-01-30 13369.5 11216.96|2026-02-02 12987 10968.75|",
      "2026-02-03 13295 11265.99|2026-02-04 13247 11207.28|2026-02-05 12822 10867.94|2026-02-06 12840 10886.89|2026-02-09 12980 10920.41|2026-02-10 13002 10931.56|",
      "2026-02-11 13327 11199.16|2026-02-12 13172 11093.14|2026-02-13 12719 10722.48|2026-02-16 12757 10760.86|2026-02-17 12561 10621.51|2026-02-18 12603 10639.93|",
      "2026-02-19 12626 10742.79|2026-02-20 12750 10835.39|2026-02-23 12832 10889.34|2026-02-24 13011 11047.81|2026-02-25 13171 11177.02|2026-02-26 13215 11185.88|",
      "2026-02-27 13439.5 11384.58|2026-03-02 13230 11309.63|2026-03-03 12820 11046.01|2026-03-04 12960 11125.42|2026-03-05 12841 11052.68|2026-03-06 12808 11078.63|",
      "2026-03-09 12750.5 11034.62|2026-03-10 12920.5 11099.13|2026-03-11 12850.5 11096.19|2026-03-12 12896.5 11168.7|2026-03-13 12758 11117.11|2026-03-16 12759.5 11116.48|",
      "2026-03-17 12677 10993.84|2026-03-18 12503 10872.17|2026-03-19 11826 10293.32|2026-03-20 12021.5 10403.72|2026-03-23 11891 10254.4|2026-03-24 11878.5 10264.86|",
      "2026-03-25 12135 10468.43|2026-03-26 12108 10493.11|2026-03-27 12046 10459.32|2026-03-30 12137 10568.62|2026-03-31 12160 10575.75|2026-04-01 12270 10573.03|",
      "2026-04-02 12147 10539.7|2026-04-07 12252 10601.37|2026-04-08 12552 10722.71|2026-04-09 12455 10658.96|2026-04-10 12660.5 10810.78|2026-04-13 12820.5 10972.7|",
      "2026-04-14 13095 11104.04|2026-04-15 13155 11167.23|2026-04-16 13180 11186.56|2026-04-17 13149 11146.05|2026-04-20 13163 11193.03|2026-04-21 13200.5 11218.24|",
      "2026-04-22 13198 11248.62|2026-04-23 13190 11279.29|2026-04-24 13230 11296.11|2026-04-27 13212 11245.21|2026-04-28 12890.5 11036.39|2026-04-29 12992 11098.58|",
      "2026-04-30 13015.5 11122.46|2026-05-01 12895 11019.48|2026-05-05 12970 11098.75|2026-05-06 13351.5 11351.39|2026-05-07 13326 11322.01|2026-05-08 13445 11431.85|",
      "2026-05-11 13673 11621.76|2026-05-12 13872 11818.03|2026-05-13 14097 12033.29|2026-05-14 13986 11951.8|2026-05-15 13553.5 11655.92|2026-05-18 13428 11528.16|",
      "2026-05-19 13410 11540.45|2026-05-20 13418 11567.24|2026-05-21 13427 11576|2026-05-22 13545 11681.76|2026-05-26 13570 11664.09|2026-05-27 13540.5 11635.73|",
      "2026-05-28 13513 11632.09|2026-05-29 13615 11692.72|2026-06-01 13819 11865.88|2026-06-02 13966 11989.01|2026-06-03 13920.5 11985.97|2026-06-04 13872 11917.53|",
      "2026-06-05 13731 11796.39|2026-06-08 13661 11837.95|2026-06-09 13716 11851.72|2026-06-10 13370 11586.79|2026-06-11 13420 11632.14|2026-06-12 13603 11760.18|",
      "2026-06-15 13714 11815.28|2026-06-16 13682 11800.93|2026-06-17 13736 11850.57|2026-06-18 13612 11876.8|2026-06-19 13530.5 11799.51|2026-06-22 13642 11908.17|",
      "2026-06-23 13334 11704.71|2026-06-24 13181.5 11623.9|2026-06-25 13194 11632.87|2026-06-26 13287 11654.24|2026-06-29 13302.5 11662.72|2026-06-30 13341 11708.79|",
      "2026-07-01 13170 11569.88|2026-07-02 13202 11581.72|2026-07-03 13298.5 11616.44|2026-07-06 13310 11660.1|2026-07-07 13309 11640.86|2026-07-08 13090 11478.43|",
      "2026-07-09 13356.5 11680.37|2026-07-10 13408.5 11730.97|2026-07-13 13460.5 11782.65|2026-07-14 13541 11872.86|2026-07-15 13537 11868.31|2026-07-16 13565 11829.6|",
      "2026-07-17 13373.5 11695.23|2026-07-20 13629 11928.06|2026-07-21 13856 12135.23|2026-07-22 13895 12180.05|2026-07-23 13745 12065.48|2026-07-24 13617 11968.88|",
      "2026-07-27 13810 12125.74|2026-07-28 13643.5 12002.73|2026-07-29 13633 11979.79|2026-07-30 13795 12020.74|2026-07-31 13834 12045.28|2026-08-03 13945 12089.29|",
      "2026-08-04 14195 12327.4|2026-08-05 14167.5 12261.99|2026-08-06 14455 12523.83|2026-08-07 14240 12345.04|2026-08-10 14290 12366.94|2026-08-11 14424.5 12499.57|",
      "2026-08-12 14376 12452.14|2026-08-13 14285 12385.12|2026-08-14 14545 12574.57|2026-08-17 14850 12809.45|2026-08-18 14335 12383.38|2026-08-19 14180 12218.87|",
      "2026-08-20 14170 12130.81|2026-08-21 14291 12215.57|2026-08-24 14344 12297.67|2026-08-25 14425 12369.23|2026-08-26 14525 12447.51|2026-08-27 14490 12443.11|",
      "2026-08-28 14535 12483.9|2026-09-01 14395.5 12420.62|2026-09-02 14355 12398.51|2026-09-03 14359 12362.46|2026-09-04 14371 12365.34|2026-09-07 14540 12510.76|",
      "2026-09-08 14737 12689|2026-09-09 14672 12591.83|2026-09-10 14390 12388.09|2026-09-11 14238.5 12283.04|2026-09-14 14044 12158.25|2026-09-15 14045 12171.77|",
      "2026-09-16 14227 12331.63|2026-09-17 14400.5 12542.9|2026-09-18 14529 12678.01|2026-09-21 14788 12870.32|2026-09-22 14797 12908.49|2026-09-23 14735 12912.98|",
      "2026-09-24 14765 12989.36|2026-09-25 14740 12926.42|2026-09-28 14544.5 12783|2026-09-29 14474.5 12747.25|2026-09-30 14487 12758.26|2026-10-01 14335 12688.09|",
      "2026-10-02 14355 12788.42|2026-10-05 14430 12879.33|2026-10-06 14505 12871.59|2026-10-07 14510 12982.02|2026-10-08 14526 12985.88|2026-10-09 14689 13108.16|",
      "2026-10-12 14822 13256.42|2026-10-13 14741 13175.72|2026-10-14 14751 13176.42|2026-10-15 14539 12971.98|2026-10-16 14595 12969.87|2026-10-19 14496 12914.03|",
      "2026-10-20 14540 12964.78|2026-10-21 14441 12854.73|2026-10-22 14215 12686.3|2026-10-23 14415 12878.58|2026-10-26 14500 12960.31|2026-10-27 14625 13116.59|",
      "2026-10-28 14675.5 13181.98|2026-10-29 14560 13081.76|2026-10-30 14449 12933.23|2026-11-02 14380 12820.97|2026-11-03 14110.5 12622.33|2026-11-04 14201 12604.06|",
      "2026-11-05 14110 12571.28|2026-11-06 13955 12498.88|2026-11-09 14030 12534.62|2026-11-10 13992 12477.26|2026-11-11 13875.5 12470.12|2026-11-12 13712 12374.33|",
      "2026-11-13 13610 12314.51|2026-11-16 13375 12143.64|2026-11-17 13225.5 12035.22|2026-11-18 12750 11624.73|2026-11-19 12570 11435.59|2026-11-20 12230.5 11128.75|",
      "2026-11-23 12165 11120.76|2026-11-24 12035 10977.83"
    ),
    "5Y" = paste0(
      "2021-11-24 9852 8791.72|2021-11-26 9630 8528.92|2021-12-03 9513 8425.29|2021-12-10 9543 8465.36|2021-12-17 9520 8402.47|2021-12-24 9582 8466.91|",
      "2021-12-31 9692 8557.3|2022-01-07 9615 8510.36|2022-01-14 9900 8648.55|2022-01-21 9970 8785.69|2022-01-28 9678 8689.17|2022-02-04 9875 8613.92|",
      "2022-02-11 10040 8793.9|2022-02-18 10015 8820.68|2022-02-25 9920 8844.51|2022-03-04 10466 9576.36|2022-03-11 10145 9231.12|2022-03-18 10249 9310.5|",
      "2022-03-25 10280 9343.76|2022-04-01 10247 9271.63|2022-04-08 10390 9566.34|2022-04-14 10277 9447.51|2022-04-22 10230.5 9457.8|2022-04-29 9820.5 9317.36|",
      "2022-05-06 9428 8919.58|2022-05-13 9064 8727.97|2022-05-20 9477 8960.01|2022-05-27 9383 8751.17|2022-06-01 9455 8826.55|2022-06-10 9537 9015.88|",
      "2022-06-17 9101 8679.19|2022-06-24 8280.5 7868.21|2022-07-01 7975.5 7650.36|2022-07-08 7790 7665.06|2022-07-15 7000 6958.94|2022-07-22 7372 7234.54|",
      "2022-07-29 7800.5 7649.05|2022-08-05 7830.5 7652.2|2022-08-12 8065 7841.52|2022-08-19 8051 8007.76|2022-08-26 8315 8309.18|2022-09-02 7587 7592.31|",
      "2022-09-09 7985 7946.06|2022-09-16 7792 7828.01|2022-09-23 7446 7633.79|2022-09-30 7647 7844.69|2022-10-07 7575.5 7732.47|2022-10-14 7688 7911.91|",
      "2022-10-21 7545 7754.37|2022-10-28 7663.5 7701.24|2022-11-04 7905 8007.5|2022-11-11 8441 8188.79|2022-11-18 8047 7762.88|2022-11-25 8070 7778.31|",
      "2022-12-02 8342 7916.11|2022-12-09 8490.5 8041.01|2022-12-16 8231.5 7751.67|2022-12-23 8308.5 7821.97|2022-12-30 8387 7863.3|2023-01-06 8362.5 7964.29|",
      "2023-01-13 9107 8421.49|2023-01-20 9232 8527.62|2023-01-27 9345.5 8601.47|2023-02-03 9060 8283.81|2023-02-10 8905 8330.22|2023-02-17 8871 8349.18|",
      "2023-02-24 8807 8332.07|2023-03-03 8945 8426.75|2023-03-10 8755 8270.36|2023-03-17 8621 8115.41|2023-03-24 8927 8308.05|2023-03-31 8935 8216.09|",
      "2023-04-06 8836 8095.28|2023-04-14 9082 8213.8|2023-04-21 8816 8030.61|2023-04-28 8571 7805.3|2023-05-05 8488 7706.56|2023-05-12 8240 7565.19|",
      "2023-05-19 8222 7607.33|2023-05-26 8082 7517.44|2023-06-02 8337 7745.98|2023-06-09 8368 7762.52|2023-06-16 8561 7806.86|2023-06-23 8490 7800.44|",
      "2023-06-30 8210 7555.68|2023-07-07 8299 7622.15|2023-07-14 8651 7709.65|2023-07-21 8422 7571.7|2023-07-28 8592 7803.81|2023-08-04 8450.5 7720.17|",
      "2023-08-11 8242 7490|2023-08-18 8176 7523.7|2023-08-25 8381.5 7754.9|2023-09-01 8515 7852.27|2023-09-08 8225 7684.04|2023-09-15 8376.5 7859.35|",
      "2023-09-22 8188 7690.43|2023-09-29 8230.5 7769.02|2023-10-06 7887 7466.63|2023-10-13 7891 7498.1|2023-10-20 7876 7436.5|2023-10-27 7963.5 7554.79|",
      "2023-11-03 8070.5 7541.11|2023-11-10 8006 7494.15|2023-11-17 8141 7488.04|2023-11-24 8300 7603.52|2023-12-01 8456 7775.63|2023-12-08 8348 7746.13|",
      "2023-12-15 8471 7738.9|2023-12-22 8499 7710.24|2023-12-29 8476 7670.59|2024-01-05 8346.5 7642.62|2024-01-12 8289 7575.4|2024-01-19 8275 7600.81|",
      "2024-01-26 8447 7770.21|2024-02-02 8400 7718.46|2024-02-09 8091.5 7511.6|2024-02-16 8322 7728.45|2024-02-23 8442.5 7792.6|2024-03-01 8394 7762.88|",
      "2024-03-08 8552.5 7823.36|2024-03-15 8906.5 8177.1|2024-03-22 8741 8076.32|2024-03-28 8729 8074.18|2024-04-05 9198 8484.46|2024-04-12 9402 8826.51|",
      "2024-04-19 9749 9151.41|2024-04-26 9869 9211.31|2024-05-03 9737 9062.73|2024-05-10 9942 9223.49|2024-05-17 10398 9588.71|2024-05-24 10256.5 9461.72|",
      "2024-05-31 9985 9201.07|2024-06-07 9840 9029.18|2024-06-14 9650 9030.51|2024-06-21 9563 8947.42|2024-06-28 9476.5 8852.41|2024-07-05 9809 9062.27|",
      "2024-07-12 9673 8882.46|2024-07-19 9214 8460.97|2024-07-26 9018.5 8304.33|2024-08-02 8977 8285.19|2024-08-09 8805 8065.4|2024-08-16 8938 8129.89|",
      "2024-08-23 9072 8157.54|2024-08-30 9215 8311.54|2024-09-06 9013 8117.63|2024-09-13 9080.5 8194.66|2024-09-20 9395 8413.94|2024-09-27 9860 8836.71|",
      "2024-10-04 9784 8871.16|2024-10-11 9596.5 8773.54|2024-10-18 9472.5 8732.83|2024-10-25 9385 8669.75|2024-11-01 9425 8658.7|2024-11-08 9323 8654.85|",
      "2024-11-15 9055 8556.17|2024-11-22 8829 8479.64|2024-11-29 8879 8406.55|2024-12-06 9040 8543.62|2024-12-13 8989 8546.3|2024-12-20 8793 8462.95|",
      "2024-12-27 8843 8474.37|2025-01-03 8701 8448.39|2025-01-10 8995.5 8730.1|2025-01-17 9132 8867.74|2025-01-24 9218 8802.52|2025-01-31 8949.5 8611.08|",
      "2025-02-07 9288 8950.56|2025-02-14 9812 9364.38|2025-02-21 9494 9072.15|2025-02-28 9363.5 8993.85|2025-03-07 9664 8901.17|2025-03-14 9759 8962.26|",
      "2025-03-21 9829 9078.23|2025-03-28 9795 9071.96|2025-04-04 8830.5 7986.34|2025-04-11 9180 8090.96|2025-04-17 9104 8014.08|2025-04-25 9364 8245.14|",
      "2025-05-02 9376 8265.89|2025-05-09 9485.5 8430.06|2025-05-16 9534 8517.06|2025-05-23 9595 8490.4|2025-05-30 9623 8486.64|2025-06-06 9795 8583.82|",
      "2025-06-13 9658 8389.51|2025-06-20 9945 8636.56|2025-06-27 10051 8587.66|2025-07-04 9970.5 8473.27|2025-07-11 9637.5 8249.17|2025-07-18 9667 8297.85|",
      "2025-07-25 9788 8348.69|2025-08-01 9535.5 8361.54|2025-08-08 9627 8264.94|2025-08-15 9621 8231.52|2025-08-22 9643 8307.2|2025-08-29 9805 8410.53|",
      "2025-09-05 9881 8447.47|2025-09-12 10004.5 8537.72|2025-09-19 9904 8438.99|2025-09-26 10125.5 8675.03|2025-10-03 10537.5 8980.31|2025-10-10 10735 9279.91|",
      "2025-10-17 10527.5 9012.5|2025-10-24 10807 9306.75|2025-10-31 10901.5 9435.26|2025-11-07 10720 9272.55|2025-11-14 10851 9315.76|2025-11-21 10685.5 9275.61|",
      "2025-11-28 11004 9514.09|2025-12-05 11645 10000|2025-12-12 11816 10072.46|2025-12-19 11845 10113.56|2025-12-24 12253 10395.35|2026-01-02 12571 10725.19|",
      "2026-01-09 13060 11218|2026-01-16 13000 11190.5|2026-01-23 12920.5 11003.66|2026-01-30 13369.5 11216.96|2026-02-06 12840 10886.89|2026-02-13 12719 10722.48|",
      "2026-02-20 12750 10835.39|2026-02-27 13439.5 11384.58|2026-03-06 12808 11078.63|2026-03-13 12758 11117.11|2026-03-20 12021.5 10403.72|2026-03-27 12046 10459.32|",
      "2026-04-02 12147 10539.7|2026-04-10 12660.5 10810.78|2026-04-17 13149 11146.05|2026-04-24 13230 11296.11|2026-05-01 12895 11019.48|2026-05-08 13445 11431.85|",
      "2026-05-15 13553.5 11655.92|2026-05-22 13545 11681.76|2026-05-29 13615 11692.72|2026-06-05 13731 11796.39|2026-06-12 13603 11760.18|2026-06-19 13530.5 11799.51|",
      "2026-06-26 13287 11654.24|2026-07-03 13298.5 11616.44|2026-07-10 13408.5 11730.97|2026-07-17 13373.5 11695.23|2026-07-24 13617 11968.88|2026-07-31 13834 12045.28|",
      "2026-08-07 14240 12345.04|2026-08-14 14545 12574.57|2026-08-21 14291 12215.57|2026-08-28 14535 12483.9|2026-09-04 14371 12365.34|2026-09-11 14238.5 12283.04|",
      "2026-09-18 14529 12678.01|2026-09-25 14740 12926.42|2026-10-02 14355 12788.42|2026-10-09 14689 13108.16|2026-10-16 14595 12969.87|2026-10-23 14415 12878.58|",
      "2026-10-30 14449 12933.23|2026-11-06 13955 12498.88|2026-11-13 13610 12314.51|2026-11-20 12230.5 11128.75|2026-11-24 12035 10977.83"
    ),
    "10Y" = paste0(
      "2016-11-24 5834.5 5531.38|2016-11-25 5822.5 5497.07|2016-12-02 5736 5389.96|2016-12-09 5824 5515.67|2016-12-16 5649 5411.44|2016-12-23 5482 5247.94|",
      "2016-12-30 5501 5218.67|2017-01-06 5546.5 5237.98|2017-01-13 5797 5437.58|2017-01-20 5706 5366.82|2017-01-27 5847 5474.21|2017-02-03 5836 5433.39|",
      "2017-02-10 5872 5524.51|2017-02-17 5939 5576.53|2017-02-24 5881 5543.41|2017-03-03 5910 5593.94|2017-03-10 5714.5 5387.99|2017-03-17 5889 5484.77|",
      "2017-03-24 5782.5 5351.69|2017-03-31 5849 5470.96|2017-04-07 5770 5428.03|2017-04-13 5655 5319.85|2017-04-21 5601 5235.56|2017-04-28 5688.5 5204.48|",
      "2017-05-05 5530.5 5045.62|2017-05-12 5520 5075.4|2017-05-19 5596 5005.81|2017-05-26 5671 5065.2|2017-06-02 5559.5 4956.32|2017-06-09 5739 5135.11|",
      "2017-06-16 5655.5 5064.48|2017-06-23 5774 5167.82|2017-06-30 5907.5 5176.57|2017-07-07 5809 5090.26|2017-07-14 5858 5131.84|2017-07-21 6001.5 5155.04|",
      "2017-07-28 6283 5356.81|2017-08-04 6330 5333.67|2017-08-11 6353.5 5400.34|2017-08-18 6453 5496.59|2017-08-25 6714 5685.98|2017-09-01 6776 5684.56|",
      "2017-09-08 6780 5621.89|2017-09-15 6457 5397.48|2017-09-22 6405 5354.9|2017-09-29 6485 5492.97|2017-10-06 6639 5670.97|2017-10-13 6858 5806.94|",
      "2017-10-20 7008.5 5930.36|2017-10-27 6831.5 5886.69|2017-11-03 6914.5 5931.63|2017-11-10 6797 5832.33|2017-11-17 6728.5 5704.54|2017-11-24 6967.5 5866.38|",
      "2017-12-01 6734 5665.97|2017-12-08 6538.5 5568.47|2017-12-15 6735.5 5705.15|2017-12-22 7019 5921.71|2017-12-29 7157 5967.65|2018-01-05 7097 5892.07|",
      "2018-01-12 7070.5 5825.57|2018-01-19 7079 5776.42|2018-01-26 7063.5 5679.88|2018-02-02 7066 5656.42|2018-02-09 6755 5503.95|2018-02-16 7159 5743.74|",
      "2018-02-23 7073.5 5751.28|2018-03-02 6883 5590.48|2018-03-09 6808 5539.01|2018-03-16 6923 5628|2018-03-23 6658 5392.84|2018-03-29 6685 5425.7|",
      "2018-04-06 6703 5478.99|2018-04-13 6830 5545.18|2018-04-20 6939 5637.34|2018-04-27 6797 5631.32|2018-05-04 6783 5667.14|2018-05-11 6869 5755.82|",
      "2018-05-18 6783.5 5758|2018-05-25 6886 5898.07|2018-06-01 6814 5839.4|2018-06-08 7262.5 6178.75|2018-06-15 7136 6153.85|2018-06-22 6811 5847.36|",
      "2018-06-29 6646 5700.81|2018-07-06 6326 5395.77|2018-07-13 6166 5295.89|2018-07-20 6073 5203.94|2018-07-27 6251.5 5377.63|2018-08-03 6167 5321.88|",
      "2018-08-10 6120 5342.18|2018-08-17 5844 5130.37|2018-08-24 6001 5178.63|2018-08-31 6019 5166.08|2018-09-07 5883 5065|2018-09-14 5946.5 5087.26|",
      "2018-09-21 6203 5275.11|2018-09-28 6180 5338.63|2018-10-05 6182.5 5373.28|2018-10-12 6325 5464.83|2018-10-19 6191.5 5397.99|2018-10-26 6159 5428.82|",
      "2018-11-02 6255 5478.67|2018-11-09 6088 5365.77|2018-11-16 6181 5447.73|2018-11-23 6210 5470.4|2018-11-30 6238 5491.68|2018-12-07 6173 5428.72|",
      "2018-12-14 6104 5408.95|2018-12-21 5987 5245.31|2018-12-28 6018 5254.06|2019-01-04 5840 5121.46|2019-01-11 5926.5 5138.73|2019-01-18 6022 5281.53|",
      "2019-01-25 5901 5200.95|2019-02-01 6097.5 5315.58|2019-02-08 6207 5470.65|2019-02-15 6190 5497.34|2019-02-22 6489 5729.8|2019-03-01 6572 5773.52|",
      "2019-03-08 6398.5 5701.75|2019-03-15 6410 5668.55|2019-03-22 6375 5640.59|2019-03-29 6485 5772.14|2019-04-05 6419 5714.41|2019-04-12 6490 5732.71|",
      "2019-04-18 6448 5731.56|2019-04-26 6393 5742.39|2019-05-03 6180 5540.12|2019-05-10 6135.5 5463.49|2019-05-17 6025 5392.95|2019-05-24 5919 5290.96|",
      "2019-05-31 5780.5 5183.84|2019-06-07 5770 5118.42|2019-06-14 5805.5 5153.57|2019-06-21 5941 5250.09|2019-06-28 5972 5247.8|2019-07-05 5857 5201.6|",
      "2019-07-12 5950 5287.48|2019-07-19 6066 5403.53|2019-07-26 5945 5337.58|2019-08-02 5769 5194.49|2019-08-09 5744 5129.49|2019-08-16 5710 5155.29|",
      "2019-08-23 5675 5128.78|2019-08-30 5678 5144.98|2019-09-06 5787.5 5248.48|2019-09-13 5870 5290.19|2019-09-20 5777.5 5237.99|2019-09-27 5714 5225.42|",
      "2019-10-04 5599 5099.74|2019-10-11 5763 5218.69|2019-10-18 5751 5160.62|2019-10-25 5867.5 5282.7|2019-11-01 5797 5204.24|2019-11-08 5951.5 5393.78|",
      "2019-11-15 5812 5267.36|2019-11-22 5834 5275.82|2019-11-29 5854 5330.54|2019-12-06 5867.5 5288.89|2019-12-13 6154 5507.43|2019-12-20 6155.5 5546.99|",
      "2019-12-27 6211 5568.91|2020-01-03 6077 5451.69|2020-01-10 6157 5551.35|2020-01-17 6276.5 5650.43|2020-01-24 5968 5408.25|2020-01-31 5570 5039.81|",
      "2020-02-07 5653 5153.61|2020-02-14 5737 5291.46|2020-02-21 5702 5279.14|2020-02-28 5573 5076.98|2020-03-06 5624 4961.19|2020-03-13 5530.5 4980.64|",
      "2020-03-20 4855 4534.42|2020-03-27 4774 4349.09|2020-04-03 4863.5 4509.5|2020-04-09 4963.5 4567.5|2020-04-17 5175.5 4765.65|2020-04-24 5118 4738.89|",
      "2020-05-01 5061 4653.37|2020-05-07 5227.5 4847.91|2020-05-15 5165 4783.29|2020-05-22 5242.5 4807.87|2020-05-29 5332.5 4788.52|2020-06-05 5588 4932.04|",
      "2020-06-12 5785.5 5118.1|2020-06-19 5835.5 5205.62|2020-06-26 5985.5 5338|2020-07-03 6022.5 5365.73|2020-07-10 6322.5 5607.04|2020-07-17 6454.5 5647.97|",
      "2020-07-24 6412.5 5524.21|2020-07-31 6446.5 5441|2020-08-07 6437 5447.24|2020-08-14 6342.5 5369.08|2020-08-21 6564.5 5577.79|2020-08-28 6728 5646.66|",
      "2020-09-04 6678 5639.25|2020-09-11 6757.5 5700.61|2020-09-18 6833.5 5774.95|2020-09-25 6529 5612|2020-10-02 6409.5 5464.19|2020-10-09 6740.5 5714.71|",
      "2020-10-16 6728 5730.35|2020-10-23 6879.5 5802.55|2020-10-30 6694.5 5722.77|2020-11-06 6938.5 5845.41|2020-11-13 6926 5862.04|2020-11-20 7178.5 6051.17|",
      "2020-11-27 7462 6259.02|2020-12-04 7741.5 6366.89|2020-12-11 7741 6383.28|2020-12-18 7964 6496.45|2020-12-24 7793 6391.37|2020-12-31 7741.5 6308.78|",
      "2021-01-08 8146 6649.8|2021-01-15 7979.5 6582.12|2021-01-22 7872 6474.75|2021-01-29 7877 6490.61|2021-02-05 7936.5 6623.13|2021-02-12 8270.5 6830.61|",
      "2021-02-19 8806.5 7254.72|2021-02-26 9172.5 7567.44|2021-03-05 9021.5 7556.96|2021-03-12 9052.5 7586.11|2021-03-19 9036 7599.02|2021-03-26 8929 7578.51|",
      "2021-04-01 8768 7464.67|2021-04-09 8993 7564.77|2021-04-16 9336 7789.09|2021-04-23 9545.5 7911.07|2021-04-30 9949 8234.56|2021-05-07 10361 8591.92|",
      "2021-05-14 10212 8423.66|2021-05-21 10011 8213.82|2021-05-28 10159.5 8367.24|2021-06-04 9852 8130.73|2021-06-11 10029 8271.34|2021-06-18 9206 7737.43|",
      "2021-06-25 9432.5 7893.31|2021-07-02 9296.5 7863.06|2021-07-09 9437.5 7958.76|2021-07-16 9396.5 7961.79|2021-07-23 9433.5 8016.91|2021-07-30 9747.5 8197.38|",
      "2021-08-06 9529.5 8071.06|2021-08-13 9429.5 8014.87|2021-08-20 8922 7644.59|2021-08-27 9352 7951.7|2021-09-03 9361 7884.94|2021-09-10 9515 8035.64|",
      "2021-09-17 9435.5 8009.76|2021-09-24 9275 7914.5|2021-10-01 9113 7856.03|2021-10-08 9246 7992.05|2021-10-15 10555 9097.57|2021-10-22 9992 8591.57|",
      "2021-10-29 9955 8548.73|2021-11-05 9740 8455.6|2021-11-12 9854.5 8608.05|2021-11-19 9620.5 8535.62|2021-11-26 9630 8528.92|2021-12-03 9513 8425.29|",
      "2021-12-10 9543 8465.36|2021-12-17 9520 8402.47|2021-12-24 9582 8466.91|2021-12-31 9692 8557.3|2022-01-07 9615 8510.36|2022-01-14 9900 8648.55|",
      "2022-01-21 9970 8785.69|2022-01-28 9678 8689.17|2022-02-04 9875 8613.92|2022-02-11 10040 8793.9|2022-02-18 10015 8820.68|2022-02-25 9920 8844.51|",
      "2022-03-04 10466 9576.36|2022-03-11 10145 9231.12|2022-03-18 10249 9310.5|2022-03-25 10280 9343.76|2022-04-01 10247 9271.63|2022-04-08 10390 9566.34|",
      "2022-04-14 10277 9447.51|2022-04-22 10230.5 9457.8|2022-04-29 9820.5 9317.36|2022-05-06 9428 8919.58|2022-05-13 9064 8727.97|2022-05-20 9477 8960.01|",
      "2022-05-27 9383 8751.17|2022-06-01 9455 8826.55|2022-06-10 9537 9015.88|2022-06-17 9101 8679.19|2022-06-24 8280.5 7868.21|2022-07-01 7975.5 7650.36|",
      "2022-07-08 7790 7665.06|2022-07-15 7000 6958.94|2022-07-22 7372 7234.54|2022-07-29 7800.5 7649.05|2022-08-05 7830.5 7652.2|2022-08-12 8065 7841.52|",
      "2022-08-19 8051 8007.76|2022-08-26 8315 8309.18|2022-09-02 7587 7592.31|2022-09-09 7985 7946.06|2022-09-16 7792 7828.01|2022-09-23 7446 7633.79|",
      "2022-09-30 7647 7844.69|2022-10-07 7575.5 7732.47|2022-10-14 7688 7911.91|2022-10-21 7545 7754.37|2022-10-28 7663.5 7701.24|2022-11-04 7905 8007.5|",
      "2022-11-11 8441 8188.79|2022-11-18 8047 7762.88|2022-11-25 8070 7778.31|2022-12-02 8342 7916.11|2022-12-09 8490.5 8041.01|2022-12-16 8231.5 7751.67|",
      "2022-12-23 8308.5 7821.97|2022-12-30 8387 7863.3|2023-01-06 8362.5 7964.29|2023-01-13 9107 8421.49|2023-01-20 9232 8527.62|2023-01-27 9345.5 8601.47|",
      "2023-02-03 9060 8283.81|2023-02-10 8905 8330.22|2023-02-17 8871 8349.18|2023-02-24 8807 8332.07|2023-03-03 8945 8426.75|2023-03-10 8755 8270.36|",
      "2023-03-17 8621 8115.41|2023-03-24 8927 8308.05|2023-03-31 8935 8216.09|2023-04-06 8836 8095.28|2023-04-14 9082 8213.8|2023-04-21 8816 8030.61|",
      "2023-04-28 8571 7805.3|2023-05-05 8488 7706.56|2023-05-12 8240 7565.19|2023-05-19 8222 7607.33|2023-05-26 8082 7517.44|2023-06-02 8337 7745.98|",
      "2023-06-09 8368 7762.52|2023-06-16 8561 7806.86|2023-06-23 8490 7800.44|2023-06-30 8210 7555.68|2023-07-07 8299 7622.15|2023-07-14 8651 7709.65|",
      "2023-07-21 8422 7571.7|2023-07-28 8592 7803.81|2023-08-04 8450.5 7720.17|2023-08-11 8242 7490|2023-08-18 8176 7523.7|2023-08-25 8381.5 7754.9|",
      "2023-09-01 8515 7852.27|2023-09-08 8225 7684.04|2023-09-15 8376.5 7859.35|2023-09-22 8188 7690.43|2023-09-29 8230.5 7769.02|2023-10-06 7887 7466.63|",
      "2023-10-13 7891 7498.1|2023-10-20 7876 7436.5|2023-10-27 7963.5 7554.79|2023-11-03 8070.5 7541.11|2023-11-10 8006 7494.15|2023-11-17 8141 7488.04|",
      "2023-11-24 8300 7603.52|2023-12-01 8456 7775.63|2023-12-08 8348 7746.13|2023-12-15 8471 7738.9|2023-12-22 8499 7710.24|2023-12-29 8476 7670.59|",
      "2024-01-05 8346.5 7642.62|2024-01-12 8289 7575.4|2024-01-19 8275 7600.81|2024-01-26 8447 7770.21|2024-02-02 8400 7718.46|2024-02-09 8091.5 7511.6|",
      "2024-02-16 8322 7728.45|2024-02-23 8442.5 7792.6|2024-03-01 8394 7762.88|2024-03-08 8552.5 7823.36|2024-03-15 8906.5 8177.1|2024-03-22 8741 8076.32|",
      "2024-03-28 8729 8074.18|2024-04-05 9198 8484.46|2024-04-12 9402 8826.51|2024-04-19 9749 9151.41|2024-04-26 9869 9211.31|2024-05-03 9737 9062.73|",
      "2024-05-10 9942 9223.49|2024-05-17 10398 9588.71|2024-05-24 10256.5 9461.72|2024-05-31 9985 9201.07|2024-06-07 9840 9029.18|2024-06-14 9650 9030.51|",
      "2024-06-21 9563 8947.42|2024-06-28 9476.5 8852.41|2024-07-05 9809 9062.27|2024-07-12 9673 8882.46|2024-07-19 9214 8460.97|2024-07-26 9018.5 8304.33|",
      "2024-08-02 8977 8285.19|2024-08-09 8805 8065.4|2024-08-16 8938 8129.89|2024-08-23 9072 8157.54|2024-08-30 9215 8311.54|2024-09-06 9013 8117.63|",
      "2024-09-13 9080.5 8194.66|2024-09-20 9395 8413.94|2024-09-27 9860 8836.71|2024-10-04 9784 8871.16|2024-10-11 9596.5 8773.54|2024-10-18 9472.5 8732.83|",
      "2024-10-25 9385 8669.75|2024-11-01 9425 8658.7|2024-11-08 9323 8654.85|2024-11-15 9055 8556.17|2024-11-22 8829 8479.64|2024-11-29 8879 8406.55|",
      "2024-12-06 9040 8543.62|2024-12-13 8989 8546.3|2024-12-20 8793 8462.95|2024-12-27 8843 8474.37|2025-01-03 8701 8448.39|2025-01-10 8995.5 8730.1|",
      "2025-01-17 9132 8867.74|2025-01-24 9218 8802.52|2025-01-31 8949.5 8611.08|2025-02-07 9288 8950.56|2025-02-14 9812 9364.38|2025-02-21 9494 9072.15|",
      "2025-02-28 9363.5 8993.85|2025-03-07 9664 8901.17|2025-03-14 9759 8962.26|2025-03-21 9829 9078.23|2025-03-28 9795 9071.96|2025-04-04 8830.5 7986.34|",
      "2025-04-11 9180 8090.96|2025-04-17 9104 8014.08|2025-04-25 9364 8245.14|2025-05-02 9376 8265.89|2025-05-09 9485.5 8430.06|2025-05-16 9534 8517.06|",
      "2025-05-23 9595 8490.4|2025-05-30 9623 8486.64|2025-06-06 9795 8583.82|2025-06-13 9658 8389.51|2025-06-20 9945 8636.56|2025-06-27 10051 8587.66|",
      "2025-07-04 9970.5 8473.27|2025-07-11 9637.5 8249.17|2025-07-18 9667 8297.85|2025-07-25 9788 8348.69|2025-08-01 9535.5 8361.54|2025-08-08 9627 8264.94|",
      "2025-08-15 9621 8231.52|2025-08-22 9643 8307.2|2025-08-29 9805 8410.53|2025-09-05 9881 8447.47|2025-09-12 10004.5 8537.72|2025-09-19 9904 8438.99|",
      "2025-09-26 10125.5 8675.03|2025-10-03 10537.5 8980.31|2025-10-10 10735 9279.91|2025-10-17 10527.5 9012.5|2025-10-24 10807 9306.75|2025-10-31 10901.5 9435.26|",
      "2025-11-07 10720 9272.55|2025-11-14 10851 9315.76|2025-11-21 10685.5 9275.61|2025-11-28 11004 9514.09|2025-12-05 11645 10000|2025-12-12 11816 10072.46|",
      "2025-12-19 11845 10113.56|2025-12-24 12253 10395.35|2026-01-02 12571 10725.19|2026-01-09 13060 11218|2026-01-16 13000 11190.5|2026-01-23 12920.5 11003.66|",
      "2026-01-30 13369.5 11216.96|2026-02-06 12840 10886.89|2026-02-13 12719 10722.48|2026-02-20 12750 10835.39|2026-02-27 13439.5 11384.58|2026-03-06 12808 11078.63|",
      "2026-03-13 12758 11117.11|2026-03-20 12021.5 10403.72|2026-03-27 12046 10459.32|2026-04-02 12147 10539.7|2026-04-10 12660.5 10810.78|2026-04-17 13149 11146.05|",
      "2026-04-24 13230 11296.11|2026-05-01 12895 11019.48|2026-05-08 13445 11431.85|2026-05-15 13553.5 11655.92|2026-05-22 13545 11681.76|2026-05-29 13615 11692.72|",
      "2026-06-05 13731 11796.39|2026-06-12 13603 11760.18|2026-06-19 13530.5 11799.51|2026-06-26 13287 11654.24|2026-07-03 13298.5 11616.44|2026-07-10 13408.5 11730.97|",
      "2026-07-17 13373.5 11695.23|2026-07-24 13617 11968.88|2026-07-31 13834 12045.28|2026-08-07 14240 12345.04|2026-08-14 14545 12574.57|2026-08-21 14291 12215.57|",
      "2026-08-28 14535 12483.9|2026-09-04 14371 12365.34|2026-09-11 14238.5 12283.04|2026-09-18 14529 12678.01|2026-09-25 14740 12926.42|2026-10-02 14355 12788.42|",
      "2026-10-09 14689 13108.16|2026-10-16 14595 12969.87|2026-10-23 14415 12878.58|2026-10-30 14449 12933.23|2026-11-06 13955 12498.88|2026-11-13 13610 12314.51|",
      "2026-11-20 12230.5 11128.75|2026-11-24 12035 10977.83"
    )
  )
)
