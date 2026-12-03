# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-saved.R — Up to five saved hires and five saved investments.
# LAST CHANGE: 2026-12-03

FPA_SAVED_CAP <- 5L

fpa_saved_read_overlay <- function(config) {
  fp <- fpa_local_overlay_path(config)
  if (!file.exists(fp)) return(list())
  overlay <- tryCatch(jsonlite::fromJSON(fp, simplifyVector = FALSE), error = function(e) list())
  if (is.null(overlay)) list() else overlay
}

fpa_saved_write_overlay <- function(config, overlay) {
  fp <- fpa_local_overlay_path(config)
  if (is.null(overlay)) overlay <- list()
  jsonlite::write_json(overlay, fp, auto_unbox = TRUE, pretty = TRUE)
  invisible(overlay)
}

#' jsonlite may return one object as a named list. Always a list of items.
fpa_saved_as_items <- function(raw) {
  if (is.null(raw) || !length(raw)) return(list())
  if (!is.null(raw$id) || !is.null(raw$name)) return(list(raw))
  raw
}

fpa_saved_items <- function(config, kind) {
  kind <- if (identical(kind, "investments")) "investments" else "hires"
  raw <- fpa_saved_as_items(fpa_saved_read_overlay(config)[[kind]])
  if (length(raw) > FPA_SAVED_CAP) raw <- raw[seq_len(FPA_SAVED_CAP)]
  raw
}

fpa_saved_new_id <- function(items, prefix) {
  taken <- vapply(items, function(it) as.character(it$id %||% ""), character(1))
  for (i in seq_len(FPA_SAVED_CAP + 2L)) {
    id <- sprintf("%s-%02d", prefix, i)
    if (!id %in% taken) return(id)
  }
  paste0(prefix, "-", as.integer(Sys.time()))
}

#' Insert or replace one card. A sixth new card is refused. Other overlay keys stay.
fpa_saved_put <- function(config, kind, item) {
  kind <- if (identical(kind, "investments")) "investments" else "hires"
  prefix <- if (identical(kind, "investments")) "inv" else "hire"
  item$id <- as.character(item$id %||% "")
  item$name <- as.character(item$name %||% "")
  overlay <- fpa_saved_read_overlay(config)
  items <- fpa_saved_as_items(overlay[[kind]])
  if (!nzchar(item$id)) {
    if (length(items) >= FPA_SAVED_CAP) {
      return(list(ok = FALSE, reason = "full", items = items))
    }
    item$id <- fpa_saved_new_id(items, prefix)
    items[[length(items) + 1L]] <- item
  } else {
    hit <- which(vapply(items, function(it) identical(as.character(it$id), item$id), logical(1)))
    if (length(hit)) items[[hit[[1]]]] <- item else {
      if (length(items) >= FPA_SAVED_CAP) {
        return(list(ok = FALSE, reason = "full", items = items))
      }
      items[[length(items) + 1L]] <- item
    }
  }
  overlay[[kind]] <- items
  fpa_saved_write_overlay(config, overlay)
  list(ok = TRUE, reason = "", id = item$id, items = items)
}

fpa_saved_delete <- function(config, kind, id) {
  kind <- if (identical(kind, "investments")) "investments" else "hires"
  id <- as.character(id %||% "")
  overlay <- fpa_saved_read_overlay(config)
  items <- fpa_saved_as_items(overlay[[kind]])
  items <- Filter(function(it) !identical(as.character(it$id), id), items)
  overlay[[kind]] <- items
  on <- overlay$scenario_on %||% list()
  for (slot in c("hires", "investments")) {
    ids <- as.character(unlist(on[[slot]] %||% list(), use.names = FALSE))
    on[[slot]] <- as.list(ids[ids != id])
  }
  overlay$scenario_on <- on
  fpa_saved_write_overlay(config, overlay)
  items
}

fpa_saved_on_read <- function(config) {
  on <- fpa_saved_read_overlay(config)$scenario_on %||% list()
  list(
    hires = as.character(unlist(on$hires %||% list(), use.names = FALSE)),
    investments = as.character(unlist(on$investments %||% list(), use.names = FALSE))
  )
}

fpa_saved_on_write <- function(config, hires, investments) {
  overlay <- fpa_saved_read_overlay(config)
  overlay$scenario_on <- list(
    hires = as.list(as.character(hires %||% character(0))),
    investments = as.list(as.character(investments %||% character(0)))
  )
  fpa_saved_write_overlay(config, overlay)
  fpa_saved_on_read(config)
}

fpa_saved_num <- function(x, fallback = NA_real_) {
  v <- suppressWarnings(as.numeric(x %||% NA_real_))
  if (!length(v) || !is.finite(v[[1]])) fallback else v[[1]]
}

fpa_saved_month_index <- function(start_ym, periode) {
  start_ym <- as.character(start_ym %||% "")
  periode <- as.character(periode %||% "")
  if (!grepl("^[0-9]{4}-[0-9]{2}$", start_ym) || !grepl("^[0-9]{4}-[0-9]{2}$", periode)) return(NA_integer_)
  sa <- as.integer(strsplit(start_ym, "-", fixed = TRUE)[[1]])
  pb <- as.integer(strsplit(periode, "-", fixed = TRUE)[[1]])
  (pb[[1]] - sa[[1]]) * 12L + (pb[[2]] - sa[[2]]) + 1L
}

fpa_saved_hire_res <- function(item) {
  kind <- as.character(item$kind %||% "unset")
  benefit <- if (identical(kind, "rev")) fpa_saved_num(item$margin, 0) else if (identical(kind, "cost")) fpa_saved_num(item$savings, 0) else 0
  res <- fpa_embauche_compute(
    fpa_saved_num(item$gross), fpa_saved_num(item$rate), fpa_saved_num(item$ramp, 4), benefit
  )
  res$start_ym <- as.character(item$start_ym %||% "")
  res$kind_unset <- identical(kind, "unset")
  if (identical(kind, "unset")) res$payback <- NULL
  res
}

fpa_saved_equip_res <- function(item) {
  price <- fpa_saved_num(item$price)
  down <- fpa_saved_num(item$down, 0)
  if (!is.finite(down)) down <- 0
  down <- min(max(0, down), price)
  none <- isTRUE(item$none) || identical(item$none, "true") || identical(item$none, 1)
  rev <- isTRUE(item$rev) || identical(item$rev, "true") || identical(item$rev, 1)
  cost <- isTRUE(item$cost) || identical(item$cost, "true") || identical(item$cost, 1)
  if (none) {
    rev <- FALSE
    cost <- FALSE
  }
  margin <- if (rev) fpa_saved_num(item$margin, 0) else 0
  savings <- if (cost) fpa_saved_num(item$savings, 0) else 0
  # Items saved before the loan field carry only the down payment.
  loan <- fpa_saved_num(item$loan, NA_real_)
  if (!is.finite(loan)) loan <- price - down
  loan <- min(max(0, loan), price)
  method <- as.character(item$method %||% "lin")
  if (!method %in% c("lin", "deg", "none")) method <- "lin"
  res <- fpa_equipement_compute(
    price, loan, fpa_saved_num(item$rate), fpa_saved_num(item$term, 5),
    fpa_saved_num(item$delay, 8), margin, savings, none,
    life_years = fpa_saved_num(item$life, 7), method = method,
    start_ym = fpa_saved_start(item$start_ym)
  )
  res$start_ym <- as.character(item$start_ym %||% "")
  res
}

#' A saved start month when it reads YYYY-MM, otherwise the card default.
fpa_saved_start <- function(x) {
  s <- as.character(x %||% "")
  if (length(s) && grepl("^[0-9]{4}-[0-9]{2}$", s[[1]])) s[[1]] else NULL
}

#' Monthly cash and operating-income change, in whole euros. Month 1 is the start month.
fpa_saved_series <- function(kind, item) {
  if (identical(kind, "hires")) {
    res <- fpa_saved_hire_res(item)
    H <- as.integer(res$horizon)
    benefit <- res$margin[-1]
    cash <- fpa_treso_euro_round(benefit - res$monthly_cost)
    list(res = res, cash = cash, oi = cash, H = H)
  } else {
    res <- fpa_saved_equip_res(item)
    H <- as.integer(res$H)
    benefit <- res$margin_m[-1]
    out <- numeric(H)
    da <- numeric(H)
    for (m in seq_len(H)) {
      inst <- if (m <= res$n) res$inst[[m + 1L]] else 0
      down_m <- if (m == 1L) res$down else 0
      out[[m]] <- down_m + inst
      da[[m]] <- if (m + 1L <= length(res$da)) res$da[[m + 1L]] else 0
    }
    # Operating income is EBIT, as in the card's « Dans le compte de résultat »: margin less depreciation.
    # Interest is financial and stays below it.
    list(
      res = res, cash = fpa_treso_euro_round(benefit - out),
      oi = fpa_treso_euro_round(benefit - da), ebitda = fpa_treso_euro_round(benefit), da = da, H = H
    )
  }
}

fpa_saved_pick <- function(config, kind, ids) {
  items <- fpa_saved_items(config, kind)
  ids <- as.character(ids %||% character(0))
  Filter(function(it) as.character(it$id) %in% ids, items)
}

#' Add the switched-on cards onto a scenario result. Cash is cumulative. Operating income is the month.
fpa_saved_apply_result <- function(res, hires = list(), investments = list()) {
  if (is.null(res) || is.null(res$cash) || !nrow(res$cash) || !length(c(hires, investments))) return(res)
  periods <- as.character(res$cash$periode)
  d_cash <- numeric(length(periods))
  d_oi <- numeric(length(periods))
  groups <- list(list(kind = "hires", items = hires %||% list()), list(kind = "investments", items = investments %||% list()))
  for (group in groups) {
    for (it in group$items) {
      s <- fpa_saved_series(group$kind, it)
      for (i in seq_along(periods)) {
        m <- fpa_saved_month_index(it$start_ym, periods[[i]])
        if (is.finite(m) && m >= 1L && m <= length(s$cash)) {
          d_cash[[i]] <- d_cash[[i]] + s$cash[[m]]
          d_oi[[i]] <- d_oi[[i]] + s$oi[[m]]
        }
      }
    }
  }
  res$cash$cash_close <- suppressWarnings(as.numeric(res$cash$cash_close)) + cumsum(d_cash)
  if (!is.null(res$pnl) && "periode" %in% names(res$pnl) && "OI" %in% names(res$pnl)) {
    oi <- suppressWarnings(as.numeric(res$pnl$OI))
    per <- as.character(res$pnl$periode)
    for (i in seq_along(periods)) {
      hit <- which(per == periods[[i]])
      if (length(hit)) oi[[hit[[1]]]] <- oi[[hit[[1]]]] + d_oi[[i]]
    }
    res$pnl$OI <- oi
  }
  res$saved_cash <- d_cash
  res$saved_oi <- d_oi
  res
}

#' One « À noter » line per card whose start month falls after the last month of the
#' scenario window. Those cards add nothing to the period, so the reader sees why.
#' Rules only: the start month and the calculation are left as they are.
fpa_saved_window_notes <- function(items, periods, lang = fpa_lang_current()) {
  periods <- as.character(periods %||% character(0))
  periods <- periods[grepl("^[0-9]{4}-[0-9]{2}$", periods)]
  if (!length(items) || !length(periods)) return(character(0))
  last <- max(periods)
  out <- character(0)
  for (it in items) {
    start <- fpa_saved_start(it$start_ym)
    if (is.null(start) || start <= last) next
    out <- c(out, fpa_screen(
      "saved_after_window", as.character(it$name %||% ""),
      fpa_eqw_month(start, TRUE, lang), fpa_eqw_month(last, TRUE, lang)
    ))
  }
  out
}

fpa_saved_line <- function(item, headline, amount) {
  fpa_screen("saved_line", as.character(item$name %||% ""), headline, fpa_treso_format_money(amount))
}

#' One card uses the module banner as it stands. Several cards keep that template and add one line each.
fpa_saved_banner <- function(kind, items) {
  empty <- list(headline = "", subline = "", addon = "", tone = "", template = "")
  items <- items %||% list()
  if (!length(items)) return(empty)
  module <- if (identical(kind, "hires")) "embauche" else "equipement"
  if (length(items) == 1L) return(fpa_banner(module, fpa_saved_series(kind, items[[1]])$res))
  series <- lapply(items, function(it) fpa_saved_series(kind, it))
  starts <- vapply(items, function(it) as.character(it$start_ym %||% ""), character(1))
  anchor <- starts[order(starts)][[1]]
  span <- 0L
  for (i in seq_along(items)) {
    off <- fpa_saved_month_index(anchor, items[[i]]$start_ym)
    if (!is.finite(off) || off < 1L) off <- 1L
    span <- max(span, off - 1L + length(series[[i]]$cash))
  }
  net <- numeric(span)
  benefit <- numeric(span)
  for (i in seq_along(items)) {
    off <- fpa_saved_month_index(anchor, items[[i]]$start_ym)
    if (!is.finite(off) || off < 1L) off <- 1L
    for (m in seq_along(series[[i]]$cash)) {
      net[[off + m - 1L]] <- net[[off + m - 1L]] + series[[i]]$cash[[m]]
      benefit[[off + m - 1L]] <- benefit[[off + m - 1L]] + series[[i]]$oi[[m]]
    }
  }
  cross <- NULL
  running <- 0
  for (m in seq_along(net)) {
    running <- running + net[[m]]
    if (is.null(cross) && running >= 0) cross <- m
  }
  lines <- vapply(seq_along(items), function(i) {
    one <- fpa_banner(module, series[[i]]$res)
    amount <- if (identical(kind, "hires")) series[[i]]$res$monthly_cost else series[[i]]$res$instalment
    fpa_saved_line(items[[i]], one$headline, amount)
  }, character(1))
  if (identical(kind, "hires")) {
    annual <- sum(vapply(series, function(s) s$res$annual_cost, numeric(1)))
    monthly <- sum(vapply(series, function(s) s$res$monthly_cost, numeric(1)))
    synthetic <- series[[1]]$res
    synthetic$start_ym <- anchor
    synthetic$annual_cost <- annual
    synthetic$monthly_cost <- monthly
    synthetic$payback <- cross
    synthetic$kind_unset <- FALSE
    b <- fpa_banner("embauche", synthetic)
  } else {
    synthetic <- series[[1]]$res
    synthetic$start_ym <- anchor
    synthetic$instalment <- sum(vapply(series, function(s) s$res$instalment, numeric(1)))
    synthetic$down <- sum(vapply(series, function(s) s$res$down, numeric(1)))
    synthetic$n <- max(vapply(series, function(s) s$res$n, numeric(1)))
    synthetic$cross <- cross
    synthetic$no_benefit <- all(vapply(series, function(s) isTRUE(s$res$no_benefit), logical(1)))
    synthetic$loan <- sum(vapply(series, function(s) s$res$loan, numeric(1)))
    synthetic$first_out <- sum(vapply(series, function(s) s$res$first_out, numeric(1)))
    b <- fpa_banner("equipement", synthetic)
  }
  b$addon <- paste(lines, collapse = "\n")
  b
}
