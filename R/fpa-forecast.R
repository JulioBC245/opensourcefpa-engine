# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-forecast.R — Extend the engine past the last actual.
# LAST CHANGE: 2026-12-13 — a kept statistical series can drive its line
# fpa_horizon_months: a null spec is 0. "fy" fills the rest of the fiscal year.
# fpa_horizon_resolve: a recalculation uses the 12/18/24 radio (default 18)
# and still reaches fiscal year-end when that is further. "fy" on the config
# does not cancel the radio. An explicit override, including 0, wins.
# A forecast line with neither a mechanism nor an assumption is refused.
# A zero carried forward is not a forecast.

#' Fiscal year-end month. The company block wins. Top-level keys remain.
fpa_horizon_fy_end <- function(config) {
  co <- if (is.list(config) && is.list(config$company)) config$company else NULL
  raw <- if (!is.null(co)) co$fiscal_year_end_month else NULL
  fy <- suppressWarnings(as.integer(if (length(raw)) raw[[1]] else NA_integer_))
  if (!is.finite(fy) && is.list(config)) {
    fy <- suppressWarnings(as.integer(config$fiscal_year_end_month %||% NA_integer_))
  }
  if (!is.finite(fy) && is.list(config)) {
    fy <- suppressWarnings(as.integer(config$fy_end_month %||% NA_integer_))
  }
  if (!is.finite(fy) || fy < 1L || fy > 12L) fy <- 12L
  as.integer(fy)
}

fpa_horizon_months <- function(config, periods, override = NULL) {
  spec <- if (!is.null(override)) override else config$horizon_months
  if (is.null(spec) || (length(spec) == 1L && is.na(spec))) return(0L)
  if (is.numeric(spec)) return(max(0L, as.integer(spec)))
  if (!identical(as.character(spec), "fy") || !length(periods)) return(0L)
  fy_end <- fpa_horizon_fy_end(config)
  last <- as.Date(paste0(max(periods), "-01"))
  month <- as.integer(format(last, "%m"))
  year <- as.integer(format(last, "%Y"))
  end_year <- if (month <= fy_end) year else year + 1L
  end <- as.Date(paste0(end_year, sprintf("-%02d-01", fy_end)))
  n <- length(seq(last, end, by = "month")) - 1L
  max(0L, as.integer(n))
}

#' Months past the last close for a recalculation.
#' The radio is 12, 18 or 24. Fiscal year-end is a floor. A passed override wins.
fpa_horizon_resolve <- function(config, periods, override = NULL) {
  if (!is.null(override)) return(fpa_horizon_months(config, periods, override))
  if (is.null(periods) || !length(periods)) return(0L)
  radio <- fpa_horizon_months_read(config)
  fy_n <- fpa_horizon_months(config, periods, "fy")
  cfg_n <- 0L
  spec <- if (is.list(config)) config$horizon_months else NULL
  if (is.numeric(spec)) cfg_n <- max(0L, as.integer(spec[[1]]))
  max(as.integer(radio), as.integer(fy_n), cfg_n)
}

#' Trailing months whose imported amounts are all ~0 are empty columns, not actuals.
fpa_drop_empty_tail <- function(mapped, tol = 0.5) {
  empty <- list(mapped = mapped, dropped = character())
  if (is.null(mapped) || !nrow(mapped) || !all(c("period_end", "montant") %in% names(mapped))) {
    return(empty)
  }
  pers <- format(as.Date(mapped$period_end), "%Y-%m")
  uniq <- sort(unique(pers))
  alive <- vapply(uniq, function(p) {
    v <- suppressWarnings(as.numeric(mapped$montant[pers == p]))
    any(is.finite(v) & abs(v) >= tol)
  }, logical(1))
  if (!any(alive)) return(empty)
  last <- max(which(alive))
  if (last >= length(uniq)) return(empty)
  drop <- uniq[(last + 1L):length(uniq)]
  kept <- mapped[!pers %in% drop, , drop = FALSE]
  attr(kept, "fpa_controls") <- attr(mapped, "fpa_controls")
  attr(kept, "fpa_sign_flipped") <- attr(mapped, "fpa_sign_flipped")
  list(mapped = kept, dropped = drop)
}

fpa_extend_periods <- function(periods, n) {
  periods <- as.character(periods)
  n <- as.integer(n %||% 0L)
  if (!length(periods) || is.na(n) || n < 1L) return(periods)
  last <- as.Date(paste0(max(periods), "-01"))
  extra <- format(seq(last, by = "month", length.out = n + 1L)[-1], "%Y-%m")
  c(periods, extra)
}

#' Growth on revenue, only on forecast months, only when the mechanism is on.
fpa_pnl_apply_growth <- function(pnl, assum_wide, config, forecast_periods) {
  if (!length(forecast_periods)) return(pnl)
  if (!fpa_mechanism_on(config, "revenue_growth_pct")) return(pnl)
  if (!("REV" %in% names(pnl))) return(pnl)
  for (p in forecast_periods) {
    i <- which(pnl$periode == p)
    if (!length(i) || i[[1]] < 2L) next
    prev <- pnl$REV[[i[[1]] - 1L]]
    g <- fpa_assumption_num(assum_wide, p, "croissance.rev", default = 0)
    pnl$REV[[i[[1]]]] <- prev * (1 + g)
  }
  fpa_pnl_derive(pnl)
}

#' An assumption id prevision.<LINE> is an explicit management assumption.
fpa_pnl_apply_forecast_assumptions <- function(pnl, assum_wide, forecast_periods) {
  if (!length(forecast_periods) || is.null(assum_wide) || !nrow(assum_wide)) return(pnl)
  ids <- fpa_pnl_input_ids()
  for (id in ids) {
    key <- paste0("prevision.", id)
    if (!(key %in% names(assum_wide))) next
    for (p in forecast_periods) {
      i <- which(pnl$periode == p)
      if (!length(i)) next
      pnl[[id]][[i[[1]]]] <- fpa_assumption_num(assum_wide, p, key, default = pnl[[id]][[i[[1]]]])
    }
  }
  fpa_pnl_derive(pnl)
}

#' Material historical lines that are still zero on a forecast month.
#' explained: lines a mechanism already owns, including a real zero (a loss month has no tax).
fpa_forecast_refusals <- function(pnl, actual_periods, imported_ids, explained = character(0)) {
  forecast <- setdiff(pnl$periode, actual_periods)
  if (!length(forecast)) return(character(0))
  msgs <- character(0)
  ids <- setdiff(intersect(as.character(imported_ids), fpa_pnl_input_ids()), as.character(explained))
  for (id in ids) {
    hist <- pnl[[id]][pnl$periode %in% actual_periods]
    if (!any(abs(hist) > 1, na.rm = TRUE)) next
    for (p in forecast) {
      v <- pnl[[id]][pnl$periode == p]
      if (!length(v) || !is.finite(v[[1]]) || abs(v[[1]]) < 1e-6) {
        msgs <- c(msgs, paste0(
          id, " en ", p,
          fpa_txt("loc_no_mech_zero")
        ))
      }
    }
  }
  msgs
}

fpa_period_status <- function(periods, actual_periods) {
  data.frame(
    periode = as.character(periods),
    status = ifelse(as.character(periods) %in% as.character(actual_periods), "actual", "forecast"),
    stringsAsFactors = FALSE
  )
}

#' Year the income-statement cone draws.
#' An open month in a year the statement contains wins.
#' A closed history, or an open month past the last row, uses the last year on the frame.
fpa_pnl_cone_year <- function(base, open = character()) {
  periods <- if (is.null(base) || !nrow(base) || !("periode" %in% names(base))) {
    character()
  } else {
    as.character(base$periode)
  }
  periods <- periods[grepl("^[0-9]{4}-[0-9]{2}", periods)]
  if (!length(periods)) return("")
  years <- sort(unique(substr(periods, 1, 4)))
  if (length(open)) {
    y <- substr(as.character(open[[1]]), 1, 4)
    if (nzchar(y) && y %in% years) return(y)
  }
  years[[length(years)]]
}

#' How one month is drawn on the income-statement cone.
#' A closed month is "bank". The open month that contains today is "split".
#' Every other open month is "fan", including one whose last day is already past.
fpa_cone_month_role <- function(periode, open = character(), today = Sys.Date()) {
  periode <- substr(as.character(periode %||% ""), 1, 7)
  if (!grepl("^[0-9]{4}-[0-9]{2}$", periode)) return("bank")
  today <- as.Date(today)
  if (length(today) != 1L || is.na(today)) return("bank")
  if (!periode %in% substr(as.character(open), 1, 7)) return("bank")
  start <- as.Date(paste0(periode, "-01"))
  end <- seq(start, by = "month", length.out = 2L)[[2]] - 1
  if (today >= start && today <= end) return("split")
  "fan"
}

#' First day of the cone year. An empty or non-year string is a missing date,
#' never a parse error.
fpa_cone_year_start <- function(year) {
  year <- as.character(year %||% "")
  if (length(year) != 1L || !grepl("^[0-9]{4}$", year)) return(as.Date(NA))
  as.Date(paste0(year, "-01-01"))
}

#' Same calendar month last year, only on a forecast month that is still empty.
#' Used when the line's phasing method is a seasonal index.
fpa_pnl_apply_seasonal_forecast <- function(pnl, forecast_periods, line_ids) {
  if (!length(forecast_periods) || !length(line_ids)) return(pnl)
  forecast_periods <- sort(unique(as.character(forecast_periods)))
  for (id in intersect(as.character(line_ids), names(pnl))) {
    for (p in forecast_periods) {
      i <- which(pnl$periode == p)
      if (!length(i)) next
      cur <- pnl[[id]][[i[[1]]]]
      if (is.finite(cur) && abs(cur) > 1e-6) next
      prev_p <- format(seq(as.Date(paste0(p, "-01")), by = "-1 year", length.out = 2)[[2]], "%Y-%m")
      j <- which(pnl$periode == prev_p)
      if (!length(j)) next
      pnl[[id]][[i[[1]]]] <- pnl[[id]][[j[[1]]]]
    }
  }
  fpa_pnl_derive(pnl)
}

#' Long monthly P&L with the most months in input/, mapped with the same plan.
#' The configured sheet is often one year. The seasonal rhythm needs the longer file.
fpa_history_pnl <- function(config, paths = fpa_paths(config)) {
  dir <- paths$input
  if (!dir.exists(dir)) return(NULL)
  files <- list.files(dir, pattern = "pnl.*\\.csv$", full.names = TRUE, ignore.case = TRUE)
  if (!length(files)) return(NULL)
  best <- NULL
  best_n <- 0L
  line_map <- fpa_line_map(config, "pnl")
  for (path in files) {
    df <- tryCatch(
      utils::read.csv(path, stringsAsFactors = FALSE, fileEncoding = "UTF-8", check.names = FALSE),
      error = function(e) NULL
    )
    if (is.null(df) || ncol(df) < 3L) next
    periode <- as.character(df[[2]])
    ok <- grepl("^[0-9]{4}-[0-9]{2}$", periode)
    if (sum(ok) < best_n) next
    long_df <- data.frame(
      libelle = as.character(df[[1]]),
      period_end = as.character(as.Date(paste0(periode, "-01"))),
      grain = "month",
      montant = suppressWarnings(as.numeric(df[[3]])),
      stringsAsFactors = FALSE
    )
    long_df <- long_df[ok & is.finite(long_df$montant), , drop = FALSE]
    mapped <- tryCatch(fpa_map_amounts(long_df, line_map), error = function(e) NULL)
    if (is.null(mapped) || !nrow(mapped)) next
    built <- fpa_build_pnl(mapped)
    n <- nrow(built)
    if (n > best_n) {
      best <- built
      best_n <- n
    }
  }
  best
}

#' Value of one open month from the seasonal ratio of up to 36 closed months.
#' Current year-to-date times the median (that month / same year-to-date) of prior years.
fpa_seasonal_month <- function(pnl, history, line, periode, actual_periods, lookback = 36L) {
  src <- if (!is.null(history) && nrow(history) && line %in% names(history)) history else pnl
  if (is.null(src) || !nrow(src) || !(line %in% names(src))) return(NA_real_)
  month <- as.integer(substr(periode, 6, 7))
  year <- as.integer(substr(periode, 1, 4))
  prev_same <- sprintf("%04d-%02d", year - 1L, month)
  # The statement month wins. A parallel history can disagree with the month on screen.
  copy_prev <- function() {
    if (prev_same %in% pnl$periode) {
      v <- suppressWarnings(as.numeric(pnl[[line]][match(prev_same, pnl$periode)]))
      if (length(v) == 1L && is.finite(v)) return(v)
    }
    if (prev_same %in% src$periode) {
      v <- suppressWarnings(as.numeric(src[[line]][match(prev_same, src$periode)]))
      if (length(v) == 1L && is.finite(v)) return(v)
    }
    NA_real_
  }
  # January has no YTD in the same year. Copy the same month last year.
  if (month < 2L) return(copy_prev())
  ytd <- sprintf("%04d-%02d", year, seq_len(month - 1L))
  ytd <- intersect(ytd, as.character(actual_periods))
  ytd <- ytd[ytd %in% as.character(pnl$periode)]
  if (!length(ytd)) return(copy_prev())
  ytd_m <- as.integer(substr(ytd, 6, 7))
  cut <- as.Date(paste0(periode, "-01"))
  keep <- as.Date(paste0(src$periode, "-01"))
  src <- src[!is.na(keep) & keep < cut & keep >= seq(cut, by = "-36 months", length.out = 2L)[[2]], , drop = FALSE]
  if (!nrow(src)) return(NA_real_)
  years <- sort(unique(as.integer(substr(src$periode, 1, 4))))
  years <- years[years < year]
  ratios <- numeric(0)
  for (y in years) {
    key_m <- sprintf("%04d-%02d", y, month)
    keys <- sprintf("%04d-%02d", y, ytd_m)
    if (!key_m %in% src$periode || !all(keys %in% src$periode)) next
    den <- sum(suppressWarnings(as.numeric(src[[line]][match(keys, src$periode)])), na.rm = TRUE)
    num <- suppressWarnings(as.numeric(src[[line]][match(key_m, src$periode)]))
    if (!is.finite(den) || abs(den) < 1 || !is.finite(num)) next
    ratios <- c(ratios, num / den)
  }
  cur <- sum(suppressWarnings(as.numeric(pnl[[line]][match(ytd, pnl$periode)])), na.rm = TRUE)
  if (!is.finite(cur)) return(NA_real_)
  if (length(ratios)) return(cur * stats::median(ratios))
  copy_prev()
}

#' Share of the year that one calendar month takes in the volume history.
#' Quantity times price when those columns exist, otherwise capacity times use
#' times rate. The two products are not added. The median is taken over earlier
#' years that have the month and every month before it.
fpa_seasonal_volume_ratio <- function(vol, periode) {
  if (is.null(vol) || !nrow(vol) || !("periode" %in% names(vol))) return(NA_real_)
  periode <- as.character(periode %||% "")
  if (!grepl("^[0-9]{4}-[0-9]{2}$", periode)) return(NA_real_)
  vol$periode <- as.character(vol$periode)
  shape <- NULL
  if (all(c("quantite", "prix") %in% names(vol))) {
    shape <- suppressWarnings(as.numeric(vol$quantite) * as.numeric(vol$prix))
  } else if (all(c("capacite", "taux_utilisation", "tarif") %in% names(vol))) {
    shape <- suppressWarnings(as.numeric(vol$capacite) * as.numeric(vol$taux_utilisation) * as.numeric(vol$tarif))
  }
  if (is.null(shape)) return(NA_real_)
  month <- as.integer(substr(periode, 6, 7))
  year <- as.integer(substr(periode, 1, 4))
  if (!is.finite(month) || month < 2L) return(NA_real_)
  by <- tapply(shape, vol$periode, sum, na.rm = TRUE)
  years <- sort(unique(as.integer(substr(names(by), 1, 4))))
  years <- years[is.finite(years) & years < year]
  ratios <- numeric(0)
  for (y in years) {
    key <- sprintf("%04d-%02d", y, month)
    keys <- sprintf("%04d-%02d", y, seq_len(month - 1L))
    if (!key %in% names(by) || !all(keys %in% names(by))) next
    den <- sum(by[keys])
    num <- by[[key]]
    if (!is.finite(den) || abs(den) < 1 || !is.finite(num)) next
    ratios <- c(ratios, unname(num / den))
  }
  if (!length(ratios)) return(NA_real_)
  unname(stats::median(ratios))
}

#' Volume table that can give a month its share of the year.
#' The configured ops file often is not on the path the run reads. The history
#' file in the project is the one with earlier Decembers. A plan file that
#' starts in the open year cannot. The table with the most complete earlier
#' years wins. The frame the run already holds is one candidate.
fpa_volumes_season_table <- function(config, paths = NULL, fallback = NULL) {
  tables <- list()
  add <- function(df) {
    if (is.null(df) || !is.data.frame(df) || !nrow(df)) return()
    names(df) <- tolower(gsub(" ", "_", names(df)))
    if (!("periode" %in% names(df))) return()
    ok <- all(c("quantite", "prix") %in% names(df)) ||
      all(c("capacite", "taux_utilisation", "tarif") %in% names(df))
    if (!ok) return()
    df$periode <- as.character(df$periode)
    tables[[length(tables) + 1L]] <<- df
  }
  add(fallback)
  extras <- if (is.list(config)) config$extra_files else NULL
  if (is.data.frame(extras)) extras <- split(extras, seq_len(nrow(extras)))
  for (ex in extras %||% list()) {
    if (!is.list(ex)) next
    p <- as.character(ex$path %||% "")
    if (!nzchar(p) || !file.exists(p)) next
    if (!grepl("\\.csv$", p, ignore.case = TRUE)) next
    df <- tryCatch(utils::read.csv(p, stringsAsFactors = FALSE, check.names = FALSE), error = function(e) NULL)
    add(df)
  }
  if (!length(tables)) return(NULL)
  score <- function(df) {
    pers <- unique(df$periode)
    years <- unique(substr(pers, 1, 4))
    n <- 0L
    for (y in years) {
      need <- sprintf("%s-%02d", y, 1:12)
      if (all(need %in% pers)) n <- n + 1L
    }
    n
  }
  scores <- vapply(tables, score, integer(1))
  if (!any(scores > 0L)) return(NULL)
  best <- tables[scores == max(scores)]
  start <- vapply(best, function(df) min(as.character(df$periode)), character(1))
  best[[which(start == min(start))[[1]]]]
}

#' A forecast month the seasonal fill left empty, because the statement has no
#' same month a year earlier. Each line that is still empty takes the same share
#' of its own year-to-date that the volume history gives that calendar month.
#' A line the calendar or a driver already filled is left alone.
fpa_pnl_fill_seasonal_gap <- function(pnl, vol, forecast_periods, actual_periods) {
  if (is.null(pnl) || !nrow(pnl) || !length(forecast_periods) || !("periode" %in% names(pnl))) return(pnl)
  lines <- intersect(fpa_pnl_input_ids(), names(pnl))
  if (!"REV" %in% lines) return(pnl)
  changed <- FALSE
  for (p in sort(as.character(forecast_periods))) {
    i <- match(p, as.character(pnl$periode))
    if (is.na(i)) next
    cur <- suppressWarnings(as.numeric(pnl$REV[[i]]))
    if (is.finite(cur) && abs(cur) > 1) next
    ratio <- fpa_seasonal_volume_ratio(vol, p)
    if (!is.finite(ratio)) next
    ytd <- as.character(pnl$periode)
    ytd <- ytd[substr(ytd, 1, 4) == substr(p, 1, 4) & ytd < p]
    if (!length(ytd)) next
    for (id in lines) {
      v <- suppressWarnings(as.numeric(pnl[[id]][[i]]))
      if (is.finite(v) && abs(v) > 1) next
      base <- sum(suppressWarnings(as.numeric(pnl[[id]][match(ytd, as.character(pnl$periode))])), na.rm = TRUE)
      if (!is.finite(base)) next
      pnl[[id]][[i]] <- base * ratio
    }
    changed <- TRUE
  }
  if (!changed) return(pnl)
  tryCatch(fpa_pnl_derive(pnl), error = function(e) pnl)
}

#' Fill forecast months that are still empty. Closed months stay as imported.
#' Months past the first year copy a month already filled on the P&L.
fpa_pnl_apply_seasonal_level <- function(pnl, history, forecast_periods, actual_periods, line_ids) {
  if (is.null(pnl) || !nrow(pnl) || !length(forecast_periods) || !length(line_ids)) return(pnl)
  forecast_periods <- sort(unique(as.character(forecast_periods)))
  for (line in intersect(as.character(line_ids), names(pnl))) {
    for (p in forecast_periods) {
      i <- match(p, pnl$periode)
      if (is.na(i)) next
      cur <- suppressWarnings(as.numeric(pnl[[line]][[i]]))
      if (is.finite(cur) && abs(cur) > 1) next
      est <- fpa_seasonal_month(pnl, history, line, p, actual_periods)
      if (!is.finite(est)) {
        prev_p <- format(seq(as.Date(paste0(p, "-01")), by = "-1 year", length.out = 2)[[2]], "%Y-%m")
        j <- match(prev_p, pnl$periode)
        if (!is.na(j)) est <- suppressWarnings(as.numeric(pnl[[line]][[j]]))
      }
      if (is.finite(est)) pnl[[line]][[i]] <- est
    }
  }
  need <- c("REV", "OTHER_OP_INC", "COGS", "PAYROLL", "OPEX_OTHER", "D_A", "FIN", "EXCEP", "TAX")
  if (all(need %in% names(pnl))) return(fpa_pnl_derive(pnl))
  pnl
}

fpa_history_span <- function(history) {
  if (is.null(history) || !nrow(history)) return(list(n = 0L, from = "", to = ""))
  pers <- sort(unique(as.character(history$periode)))
  list(n = length(pers), from = pers[[1]], to = pers[[length(pers)]])
}

#' The source file often stops at the last close. The forecast already stored in
#' work/pnl-monthly.csv is the plan on screen. Copy a forecast month only when
#' the fresh build left revenue empty and the stored month has revenue.
#' A later year copies the same month of the year before from the P&L, not from disk.
fpa_pnl_restore_stored_forecast <- function(pnl, paths, actual_periods) {
  if (is.null(pnl) || !nrow(pnl) || !("periode" %in% names(pnl))) return(pnl)
  fp <- file.path(paths$work %||% "", "pnl-monthly.csv")
  if (!nzchar(fp) || !file.exists(fp)) return(pnl)
  disk <- tryCatch(
    utils::read.csv(fp, stringsAsFactors = FALSE, check.names = FALSE),
    error = function(e) NULL
  )
  if (is.null(disk) || !nrow(disk) || !("periode" %in% names(disk)) || !("REV" %in% names(disk))) {
    return(pnl)
  }
  ids <- intersect(names(disk), names(pnl))
  ids <- setdiff(ids, "periode")
  actual_periods <- as.character(actual_periods %||% character(0))
  open <- setdiff(as.character(pnl$periode), actual_periods)
  year_before <- function(p) sprintf("%04d-%s", as.integer(substr(p, 1, 4)) - 1L, substr(p, 6, 7))
  empty_rev <- function(i) {
    cur <- if ("REV" %in% names(pnl)) suppressWarnings(as.numeric(pnl$REV[[i]])) else NA_real_
    !(is.finite(cur) && abs(cur) > 1)
  }
  changed <- FALSE
  # Past the first open year, a month repeats the same month of the year before, as the
  # seasonal fill does. A stored book from an older run must not stand in for it.
  for (p in sort(open)) {
    i <- match(p, as.character(pnl$periode))
    if (is.na(i) || !empty_rev(i)) next
    k <- match(year_before(p), as.character(pnl$periode))
    if (!is.na(k) && year_before(p) %in% open) {
      if (empty_rev(k)) next
      for (id in ids) {
        v <- suppressWarnings(as.numeric(pnl[[id]][[k]]))
        if (is.finite(v)) pnl[[id]][[i]] <- v
      }
      changed <- TRUE
      next
    }
    j <- match(p, as.character(disk$periode))
    if (is.na(j)) next
    stored <- suppressWarnings(as.numeric(disk$REV[[j]]))
    if (!is.finite(stored) || abs(stored) < 1) next
    for (id in ids) {
      v <- suppressWarnings(as.numeric(disk[[id]][[j]]))
      if (is.finite(v)) pnl[[id]][[i]] <- v
    }
    changed <- TRUE
  }
  if (!changed) return(pnl)
  tryCatch(fpa_pnl_derive(pnl), error = function(e) pnl)
}

#' Standing lock: closed months keep the locked amounts. A new file cannot rewrite them.
fpa_apply_standing_lock <- function(pnl, paths) {
  lock_path <- file.path(paths$work, "standing-lock.csv")
  if (!file.exists(lock_path)) return(pnl)
  lock <- utils::read.csv(lock_path, stringsAsFactors = FALSE)
  if (!nrow(lock) || !all(c("periode", "line_id", "montant") %in% names(lock))) return(pnl)
  for (i in seq_len(nrow(lock))) {
    p <- as.character(lock$periode[[i]])
    id <- as.character(lock$line_id[[i]])
    if (!(id %in% names(pnl)) || !(p %in% pnl$periode)) next
    pnl[[id]][pnl$periode == p] <- as.numeric(lock$montant[[i]])
  }
  fpa_pnl_derive(pnl)
}

#' Saved driver calls. One object or a list of objects, never a partial read.
fpa_driver_confirmations <- function(config_path) {
  dest <- file.path(dirname(as.character(config_path %||% "")), "config", "driver-confirmations.json")
  if (!nzchar(dest) || !file.exists(dest)) return(list())
  existing <- tryCatch(jsonlite::fromJSON(dest, simplifyVector = FALSE), error = function(e) list())
  if (!is.list(existing)) return(list())
  if (!is.null(existing$series_id)) existing <- list(existing)
  existing
}

fpa_driver_adopt_line_blocked <- function(config, line) {
  on <- function(id) isTRUE(tryCatch(fpa_mechanism_on(config, id), error = function(e) FALSE))
  line <- as.character(line %||% "")
  if (identical(line, "REV") && (on("capacity_x_util_x_rate") || on("qty_x_price") || on("revenue_growth_pct"))) return(TRUE)
  if (identical(line, "COGS") && on("variable_cost_pct_or_unit")) return(TRUE)
  if (identical(line, "PAYROLL") && on("headcount_x_cost")) return(TRUE)
  if (identical(line, "D_A") && on("capex_schedule")) return(TRUE)
  FALSE
}

#' Keep rows that can drive a line: saved Gardé, not a formula column, line not already built by a mechanism.
fpa_driver_adopt_rows <- function(config, grades, saved) {
  empty <- data.frame(series_id = character(), series_name = character(), target_line = character(), stringsAsFactors = FALSE)
  if (is.null(grades) || !nrow(grades) || !length(saved)) return(empty)
  present <- unique(as.character(grades$series_name))
  formula_cols <- tryCatch(fpa_driver_forecast_columns(config, present), error = function(e) character())
  lines_ok <- c("REV", "OTHER_OP_INC", "COGS", "PAYROLL", "OPEX_OTHER", "D_A")
  rows <- list()
  why <- character()
  for (item in saved) {
    if (!is.list(item) || !identical(as.character(item$verdict %||% ""), "Keep")) next
    sid <- as.character(item$series_id %||% "")
    hit <- which(as.character(grades$series_id) == sid)
    if (!length(hit)) next
    g <- grades[hit[[1]], , drop = FALSE]
    name <- as.character(g$series_name[[1]] %||% "")
    line <- as.character(g$target_line[[1]] %||% "")
    if (!nzchar(name) || !nzchar(line)) { why[[sid]] <- "no_line"; next }
    if (name %in% formula_cols) next
    if (!(line %in% lines_ok)) { why[[sid]] <- paste0("line_other:", line); next }
    if (fpa_driver_adopt_line_blocked(config, line)) { why[[sid]] <- paste0("line_built:", line); next }
    rel <- if ("relation" %in% names(g)) as.character(g$relation[[1]] %||% "") else ""
    if (rel %in% c("part_whole", "derived")) { why[[sid]] <- "formula_part"; next }
    rows[[length(rows) + 1L]] <- data.frame(series_id = sid, series_name = name, target_line = line, stringsAsFactors = FALSE)
  }
  out <- if (length(rows)) do.call(rbind, rows) else empty
  attr(out, "why") <- why
  out
}

#' Reason code for a closed-month pair that cannot be fitted.
fpa_driver_adopt_xy_why <- function(aligned, series_id, actual) {
  if (is.null(aligned) || !nrow(aligned)) return("short")
  d <- aligned[as.character(aligned$series_id) == series_id & as.character(aligned$periode) %in% actual, , drop = FALSE]
  x <- suppressWarnings(as.numeric(d$driver))
  y <- suppressWarnings(as.numeric(d$target))
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) < 8L) return("short")
  if (stats::sd(x[ok]) < 1e-8) return("flat")
  ""
}

#' Kept series on the same line that move almost together on the closed months.
#' Returns a data frame of the pairs with |r| at or above the threshold.
fpa_driver_close_pairs <- function(aligned, ids, names_of, actual, threshold = 0.95) {
  empty <- data.frame(a = character(), b = character(), r = numeric(), stringsAsFactors = FALSE)
  ids <- unique(as.character(ids))
  if (length(ids) < 2L || is.null(aligned) || !nrow(aligned)) return(empty)
  series <- list()
  for (sid in ids) {
    d <- aligned[as.character(aligned$series_id) == sid & as.character(aligned$periode) %in% actual, , drop = FALSE]
    x <- suppressWarnings(as.numeric(d$driver))
    names(x) <- as.character(d$periode)
    series[[sid]] <- x[is.finite(x)]
  }
  out <- list()
  for (i in seq_along(ids)) for (j in seq_along(ids)) {
    if (j <= i) next
    a <- series[[ids[[i]]]]
    b <- series[[ids[[j]]]]
    keys <- intersect(names(a), names(b))
    if (length(keys) < 8L || stats::sd(a[keys]) < 1e-8 || stats::sd(b[keys]) < 1e-8) next
    r <- suppressWarnings(stats::cor(a[keys], b[keys]))
    if (is.finite(r) && abs(r) >= threshold) {
      out[[length(out) + 1L]] <- data.frame(
        a = unname(names_of[[ids[[i]]]] %||% ids[[i]]),
        b = unname(names_of[[ids[[j]]]] %||% ids[[j]]),
        a_id = ids[[i]], b_id = ids[[j]], r = r, stringsAsFactors = FALSE
      )
    }
  }
  if (!length(out)) return(empty)
  do.call(rbind, out)
}

#' Same calendar month from the closed history, otherwise the last closed value.
#' A finite value already stored on a forecast month is the user's figure.
fpa_driver_series_forward <- function(periods, values, actual, forecast) {
  periods <- as.character(periods)
  values <- suppressWarnings(as.numeric(values))
  actual <- as.character(actual)
  forecast <- as.character(forecast)
  out <- stats::setNames(rep(NA_real_, length(forecast)), forecast)
  if (!length(forecast)) return(out)
  have <- periods %in% actual & is.finite(values)
  hist_p <- periods[have]
  hist_v <- values[have]
  last <- if (length(hist_v)) hist_v[[order(hist_p)[[length(hist_p)]]]] else NA_real_
  month_of <- function(p) substr(p, 6, 7)
  for (p in forecast) {
    j <- match(p, periods)
    if (!is.na(j) && is.finite(values[[j]])) {
      out[[p]] <- values[[j]]
      next
    }
    same <- hist_v[month_of(hist_p) == month_of(p)]
    out[[p]] <- if (length(same)) mean(same) else last
  }
  out
}

fpa_driver_adopt_xy <- function(aligned, series_id, actual) {
  if (is.null(aligned) || !nrow(aligned)) return(NULL)
  d <- aligned[as.character(aligned$series_id) == series_id & as.character(aligned$periode) %in% actual, , drop = FALSE]
  if (!nrow(d)) return(NULL)
  x <- suppressWarnings(as.numeric(d$driver))
  y <- suppressWarnings(as.numeric(d$target))
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) < 8L || stats::sd(x[ok]) < 1e-8) return(NULL)
  data.frame(periode = as.character(d$periode[ok]), x = x[ok], y = y[ok], stringsAsFactors = FALSE)
}

#' One joint line per target. A series whose slope dwarfs the line is left out and the line is fit again.
fpa_driver_adopt_plan <- function(config, grades, saved, aligned, actual, volumes = NULL, forecast = character()) {
  actual <- as.character(actual %||% character())
  forecast <- as.character(forecast %||% character())
  picked <- fpa_driver_adopt_rows(config, grades, saved)
  why <- attr(picked, "why") %||% character()
  out <- list(ids = character(), lines = list(), why = why)
  if (!nrow(picked)) return(out)
  names_of <- stats::setNames(as.character(picked$series_name), as.character(picked$series_id))
  for (line in unique(picked$target_line)) {
    part <- picked[picked$target_line == line, , drop = FALSE]
    cols <- list()
    y_by <- NULL
    for (i in seq_len(nrow(part))) {
      xy <- fpa_driver_adopt_xy(aligned, part$series_id[[i]], actual)
      if (is.null(xy)) {
        why[[part$series_id[[i]]]] <- fpa_driver_adopt_xy_why(aligned, part$series_id[[i]], actual)
        next
      }
      cols[[part$series_name[[i]]]] <- stats::setNames(xy$x, xy$periode)
      if (is.null(y_by)) y_by <- stats::setNames(xy$y, xy$periode)
    }
    if (!length(cols) || is.null(y_by)) next
    periods <- Reduce(intersect, c(list(names(y_by)), lapply(cols, names)))
    if (length(periods) < 8L) {
      for (nm in names(cols)) why[[part$series_id[part$series_name == nm][[1]]]] <- "short"
      next
    }
    use <- names(cols)
    fit_once <- function(use) {
      df <- data.frame(y = unname(y_by[periods]), stringsAsFactors = FALSE)
      for (nm in use) df[[nm]] <- unname(cols[[nm]][periods])
      stats::lm(y ~ ., data = df)
    }
    level <- mean(abs(unname(y_by[periods])))
    m <- fit_once(use)
    cf <- stats::coef(m)
    drop <- character()
    for (nm in use) {
      b <- cf[[nm]]
      xv <- mean(cols[[nm]][periods])
      if (!is.finite(b) || !is.finite(xv) || !is.finite(level) || abs(b * xv) > 3 * level) drop <- c(drop, nm)
    }
    if (length(drop)) {
      fitted_ids <- part$series_id[part$series_name %in% names(cols)]
      pairs <- fpa_driver_close_pairs(aligned, fitted_ids, names_of, actual)
      for (nm in drop) {
        sid <- part$series_id[part$series_name == nm][[1]]
        hit <- pairs[pairs$a_id == sid | pairs$b_id == sid, , drop = FALSE]
        why[[sid]] <- if (nrow(hit)) {
          other <- if (identical(hit$a_id[[1]], sid)) hit$b[[1]] else hit$a[[1]]
          paste0("close:", other)
        } else {
          "scale"
        }
      }
    }
    use <- setdiff(use, drop)
    if (!length(use)) next
    if (length(drop)) {
      m <- fit_once(use)
      cf <- stats::coef(m)
    }
    if (!is.finite(cf[["(Intercept)"]]) || any(!is.finite(cf[use]))) {
      for (nm in use) why[[part$series_id[part$series_name == nm][[1]]]] <- "scale"
      next
    }
    forward <- list()
    ids <- character()
    for (nm in use) {
      sid <- part$series_id[part$series_name == nm][[1]]
      ids <- c(ids, sid)
      base_p <- names(cols[[nm]])
      base_x <- unname(cols[[nm]])
      if (is.data.frame(volumes) && nm %in% names(volumes) && "periode" %in% names(volumes)) {
        for (k in seq_len(nrow(volumes))) {
          p <- as.character(volumes$periode[[k]])
          if (!(p %in% forecast)) next
          v <- suppressWarnings(as.numeric(volumes[[nm]][[k]]))
          if (!is.finite(v)) next
          base_p <- c(base_p, p)
          base_x <- c(base_x, v)
        }
      }
      forward[[nm]] <- fpa_driver_series_forward(base_p, base_x, actual, forecast)
    }
    out$ids <- c(out$ids, ids)
    out$lines[[line]] <- list(ids = ids, intercept = unname(cf[["(Intercept)"]]), slope = cf[use], forward = forward)
  }
  out$ids <- unique(out$ids)
  out$why <- why[setdiff(names(why), out$ids)]
  out
}

#' Replace open months of a line a kept series was fitted to. Closed months stay.
fpa_pnl_apply_kept_series <- function(pnl, config, config_path, actual_periods, forecast_periods,
                                      grades_path = "", aligned_path = "", volumes = NULL,
                                      grades = NULL, aligned = NULL, saved = NULL) {
  if (isFALSE(getOption("fpa.adopt_series", TRUE))) return(pnl)
  if (is.null(pnl) || !nrow(pnl) || !length(forecast_periods)) return(pnl)
  if (is.null(saved)) saved <- fpa_driver_confirmations(config_path)
  if (!length(saved)) return(pnl)
  read_csv <- function(path, given) {
    if (is.data.frame(given)) return(given)
    if (!nzchar(path %||% "") || !file.exists(path)) return(data.frame())
    tryCatch(utils::read.csv(path, stringsAsFactors = FALSE), error = function(e) data.frame())
  }
  grades <- read_csv(grades_path, grades)
  aligned <- read_csv(aligned_path, aligned)
  plan <- fpa_driver_adopt_plan(
    config, grades, saved, aligned, actual_periods,
    volumes = volumes, forecast = forecast_periods
  )
  if (!length(plan$lines)) return(pnl)
  forecast_periods <- as.character(forecast_periods)
  for (line in names(plan$lines)) {
    if (!(line %in% names(pnl))) next
    spec <- plan$lines[[line]]
    for (p in forecast_periods) {
      i <- match(p, as.character(pnl$periode))
      if (is.na(i)) next
      yhat <- spec$intercept
      ok <- TRUE
      for (nm in names(spec$slope)) {
        xv <- spec$forward[[nm]][[p]]
        if (length(xv) != 1L || !is.finite(xv)) { ok <- FALSE; break }
        yhat <- yhat + unname(spec$slope[[nm]]) * xv
      }
      if (ok && is.finite(yhat)) pnl[[line]][[i]] <- yhat
    }
  }
  if (exists("fpa_pnl_derive", mode = "function")) return(fpa_pnl_derive(pnl))
  pnl
}

#' TRUE when the saved book already holds the kept-series forecast.
#' Rows are matched on the month, and only the lines the plan writes are compared.
fpa_driver_book_matches_plan <- function(pnl, applied, lines = NULL, months = NULL) {
  if (is.null(pnl) || is.null(applied) || !nrow(pnl) || !nrow(applied)) return(TRUE)
  if (!("periode" %in% names(pnl)) || !("periode" %in% names(applied))) return(TRUE)
  keys <- intersect(as.character(pnl$periode), as.character(applied$periode))
  if (!is.null(months)) keys <- intersect(keys, as.character(months))
  if (!length(keys)) return(TRUE)
  cols <- setdiff(intersect(names(pnl), names(applied)), "periode")
  if (!is.null(lines)) cols <- intersect(cols, as.character(lines))
  for (col in cols) {
    a <- suppressWarnings(as.numeric(pnl[[col]]))
    b <- suppressWarnings(as.numeric(applied[[col]]))
    names(a) <- as.character(pnl$periode)
    names(b) <- as.character(applied$periode)
    av <- a[keys]
    bv <- b[keys]
    if (any(is.finite(av) != is.finite(bv))) return(FALSE)
    both <- is.finite(av) & is.finite(bv)
    if (any(both) && any(abs(av[both] - bv[both]) > 1)) return(FALSE)
  }
  TRUE
}

#' Source ids whose kept series the forecast will read.
fpa_pack_adopted_sources <- function(pack) {
  if (!is.list(pack) || !is.data.frame(pack$grades) || !nrow(pack$grades)) return(character())
  saved <- tryCatch(fpa_driver_confirmations(pack$config_path %||% ""), error = function(e) list())
  st <- if (is.list(pack$finance)) pack$finance$period_status else NULL
  actual <- character()
  if (is.data.frame(st) && all(c("periode", "status") %in% names(st))) {
    actual <- as.character(st$periode[as.character(st$status) == "actual"])
  }
  plan <- tryCatch(
    fpa_driver_adopt_plan(pack$config, pack$grades, saved, pack$aligned, actual),
    error = function(e) NULL
  )
  if (is.null(plan) || !length(plan$ids)) return(character())
  unique(sub("__.*$", "", as.character(plan$ids)))
}

#' Dans le calcul follows the same plan the forecast uses.
fpa_driver_mark_adopted <- function(grades, config, saved, aligned, actual) {
  if (is.null(grades) || !nrow(grades)) return(grades)
  if (!"state_used" %in% names(grades)) grades$state_used <- FALSE
  if (!"adopt_why" %in% names(grades)) grades$adopt_why <- ""
  plan <- fpa_driver_adopt_plan(config, grades, saved, aligned, actual)
  why <- plan$why %||% character()
  if (length(why)) {
    at <- match(names(why), as.character(grades$series_id))
    ok <- !is.na(at)
    grades$adopt_why[at[ok]] <- unname(as.character(why[ok]))
  }
  if (!length(plan$ids)) return(grades)
  hit <- as.character(grades$series_id) %in% plan$ids
  grades$state_used[hit] <- TRUE
  grades$adopt_why[hit] <- ""
  grades
}

#' One plain sentence for a kept series the calculation does not read.
fpa_driver_adopt_why_text <- function(code) {
  code <- as.character(code %||% "")
  if (length(code) != 1L || is.na(code) || !nzchar(code)) return("")
  kind <- sub(":.*$", "", code)
  arg <- if (grepl(":", code, fixed = TRUE)) sub("^[^:]*:", "", code) else ""
  line_name <- function(id) {
    got <- tryCatch(fpa_line_fr(id), error = function(e) id)
    if (!length(got) || !nzchar(got)) id else got
  }
  switch(kind,
    line_built = fpa_txt("drv_out_line_built", line_name(arg)),
    line_other = fpa_txt("drv_out_line_other", line_name(arg)),
    formula_part = fpa_txt("drv_out_formula_part"),
    short = fpa_txt("drv_out_short"),
    flat = fpa_txt("drv_out_flat"),
    close = fpa_txt("drv_out_close", arg),
    scale = fpa_txt("drv_out_scale"),
    book = fpa_txt("drv_out_book"),
    no_line = fpa_txt("drv_out_no_line"),
    ""
  )
}

# Relative error of the seasonal revenue model on each closed month, judged
# only with months that were already closed. Fewer than six usable errors
# means the cone keeps the scenario band and does not invent a percentile.
fpa_pnl_rev_residuals <- function(months, actual, history = NULL) {
  months <- substr(as.character(months), 1, 7)
  actual <- suppressWarnings(as.numeric(actual))
  if (length(actual) != length(months)) return(numeric(0))
  ok <- is.finite(actual)
  if (sum(ok) < 6L) return(numeric(0))
  pnl <- data.frame(periode = months, REV = ifelse(ok, actual, NA_real_), stringsAsFactors = FALSE)
  if (!is.null(history) && nrow(history) && all(c("periode", "REV") %in% names(history))) {
    h <- data.frame(
      periode = substr(as.character(history$periode), 1, 7),
      REV = suppressWarnings(as.numeric(history$REV)),
      stringsAsFactors = FALSE
    )
    h <- h[grepl("^[0-9]{4}-[0-9]{2}$", h$periode) & is.finite(h$REV) & !h$periode %in% pnl$periode, , drop = FALSE]
    if (nrow(h)) pnl <- rbind(pnl, h)
  }
  pnl <- pnl[order(pnl$periode), , drop = FALSE]
  closed <- pnl$periode[is.finite(pnl$REV)]
  err <- numeric(0)
  for (p in closed) {
    prior <- closed[closed < p]
    if (!length(prior)) next
    est <- tryCatch(fpa_seasonal_month(pnl, pnl, "REV", p, prior), error = function(e) NA_real_)
    act <- pnl$REV[[match(p, pnl$periode)]]
    if (!is.finite(est) || abs(est) < 1 || !is.finite(act)) next
    err <- c(err, (act - est) / est)
  }
  err <- err[is.finite(err)]
  if (length(err) >= 6L) {
    attr(err, "method") <- "seasonal"
    return(err)
  }
  # One closed year has no prior January for the seasonal model. The error is
  # then the month against the mean of the closed months before it.
  vals <- pnl$REV[match(closed, pnl$periode)]
  trail <- numeric(0)
  if (length(vals) >= 2L) {
    for (i in seq_along(vals)[-1]) {
      est <- mean(vals[seq_len(i - 1L)])
      if (!is.finite(est) || abs(est) < 1 || !is.finite(vals[[i]])) next
      trail <- c(trail, (vals[[i]] - est) / est)
    }
  }
  trail <- trail[is.finite(trail)]
  if (length(trail) >= 6L) {
    attr(trail, "method") <- "trailing"
    return(trail)
  }
  numeric(0)
}

# Residual bootstrap of those relative errors, then a shift so the median
# sits on the engine path. The seed is restored so the books do not move.
fpa_pnl_quantile_fan <- function(point, increment, residuals, n = 2000L, seed = 42L) {
  point <- as.numeric(point)
  increment <- as.numeric(increment)
  residuals <- as.numeric(residuals)
  residuals <- residuals[is.finite(residuals)]
  k <- length(point)
  blank <- list(
    ok = FALSE, p10 = point, p25 = point, p50 = point, p75 = point, p90 = point,
    n = 0L, n_resid = length(residuals)
  )
  if (k < 1L || length(increment) != k || length(residuals) < 6L) return(blank)
  n <- as.integer(n)
  if (!is.finite(n) || n < 50L) n <- 2000L
  had <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = .GlobalEnv) else NULL
  on.exit({
    if (had) assign(".Random.seed", old, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)
  set.seed(as.integer(seed))
  idx <- sample.int(length(residuals), n * k, replace = TRUE)
  draws <- matrix(residuals[idx], nrow = n, ncol = k)
  acc <- numeric(n)
  shock <- matrix(0, nrow = n, ncol = k)
  for (j in seq_len(k)) {
    acc <- acc + draws[, j] * increment[[j]]
    shock[, j] <- acc
  }
  sims <- sweep(shock, 2, point, "+")
  q <- apply(sims, 2, stats::quantile, probs = c(0.1, 0.25, 0.5, 0.75, 0.9), names = FALSE, type = 7)
  shift <- point - q[3, ]
  p10 <- q[1, ] + shift
  p25 <- q[2, ] + shift
  p75 <- q[4, ] + shift
  p90 <- q[5, ] + shift
  # A later draw can tighten a finite sample. The displayed band never narrows,
  # and it stays centred on the engine path.
  if (k > 1L) {
    for (j in 2:k) {
      if ((p90[[j]] - p10[[j]]) + 1e-8 < (p90[[j - 1]] - p10[[j - 1]])) {
        p10[[j]] <- point[[j]] - (point[[j - 1]] - p10[[j - 1]])
        p90[[j]] <- point[[j]] + (p90[[j - 1]] - point[[j - 1]])
      }
      if ((p75[[j]] - p25[[j]]) + 1e-8 < (p75[[j - 1]] - p25[[j - 1]])) {
        p25[[j]] <- point[[j]] - (point[[j - 1]] - p25[[j - 1]])
        p75[[j]] <- point[[j]] + (p75[[j - 1]] - point[[j - 1]])
      }
    }
  }
  list(
    ok = TRUE,
    p10 = p10, p25 = p25, p50 = point, p75 = p75, p90 = p90,
    n = n, n_resid = length(residuals)
  )
}
