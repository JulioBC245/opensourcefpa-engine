# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-copper.R — Copper price move on the user's own accounts.
# LAST CHANGE: 2026-12-01
# The cloud price source is a stub. It does not open a connection.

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
    tonnes = NA_real_, price = NA_real_, year = "", kind = "",
    path = fpa_copper_csv_path(config),
    missing = c("ca", "mat", "tonnes", "price")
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
  if (!is.finite(hit$tonnes)) missing <- c(missing, "tonnes")
  if (!is.finite(hit$price)) missing <- c(missing, "price")
  list(
    ca = rev, mat_pct = mat_pct, opex_pct = opex_pct, other_pct = NA_real_,
    tonnes = hit$tonnes, price = hit$price, year = year, kind = kind,
    path = empty$path, missing = missing
  )
}
