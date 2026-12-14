# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-anomaly.R — What a close review would stop on.
# LAST CHANGE: 2026-09-23
# Not a fraud score. Four questions: do the books tie, does the statement
# meet the operating driver, is this month unlike the same month in prior
# years, is a ratio large only because the denominator is almost nothing.

FPA_ANOMALY_FLOOR <- 1000

fpa_anomaly_empty <- function() {
  data.frame(
    family = character(), level = character(), periode = character(),
    line_id = character(), value = numeric(), reference = numeric(), gap = numeric(),
    n = integer(),
    stringsAsFactors = FALSE
  )
}

fpa_anomaly_row <- function(family, level, periode, line_id, value, reference, gap, n = 1L) {
  data.frame(
    family = family, level = level, periode = as.character(periode),
    line_id = as.character(line_id),
    value = as.numeric(value), reference = as.numeric(reference), gap = as.numeric(gap),
    n = as.integer(n),
    stringsAsFactors = FALSE
  )
}

#' Many months of one line are one finding: the widest gap, and how many months.
fpa_anomaly_collapse <- function(df, min_n = 4L) {
  if (is.null(df) || !nrow(df)) return(df)
  if (!"n" %in% names(df)) df$n <- 1L
  keep <- list()
  for (line in unique(df$line_id)) {
    sl <- df[df$line_id == line, , drop = FALSE]
    if (nrow(sl) < min_n) {
      keep[[length(keep) + 1L]] <- sl
    } else {
      top <- sl[which.max(abs(sl$gap)), , drop = FALSE]
      top$n <- nrow(sl)
      keep[[length(keep) + 1L]] <- top
    }
  }
  out <- do.call(rbind, keep)
  rownames(out) <- NULL
  out
}

fpa_anomaly_assets <- function(bs, i) {
  z <- function(col) {
    x <- if (col %in% names(bs)) suppressWarnings(as.numeric(bs[[col]][[i]])) else 0
    if (is.finite(x)) x else 0
  }
  list(
    assets = z("CASH") + z("AR") + z("INV") + z("PPE") + z("OTHER_CA"),
    claims = z("AP") + z("ST_DEBT") + z("LT_DEBT") + z("OTHER_CL") + z("OTHER_LIAB") + z("EQUITY"),
    cash = z("CASH"),
    cl = z("AP") + z("ST_DEBT") + z("OTHER_CL")
  )
}

fpa_anomaly_books <- function(bs, cash, tol = 1) {
  rows <- list()
  if (!is.null(bs) && nrow(bs)) {
    for (i in seq_len(nrow(bs))) {
      parts <- fpa_anomaly_assets(bs, i)
      gap <- parts$assets - parts$claims
      if (is.finite(gap) && abs(gap) > tol) {
        rows[[length(rows) + 1L]] <- fpa_anomaly_row(
          "books", "break", bs$periode[[i]], "BS", parts$assets, parts$claims, gap
        )
      }
    }
  }
  if (!is.null(cash) && nrow(cash) && all(c("cash_open", "delta_cash", "cash_close", "periode") %in% names(cash))) {
    for (i in seq_len(nrow(cash))) {
      open <- suppressWarnings(as.numeric(cash$cash_open[[i]]))
      delta <- suppressWarnings(as.numeric(cash$delta_cash[[i]]))
      close <- suppressWarnings(as.numeric(cash$cash_close[[i]]))
      if (!is.finite(open) || !is.finite(delta) || !is.finite(close)) next
      gap <- close - (open + delta)
      if (abs(gap) > tol) {
        rows[[length(rows) + 1L]] <- fpa_anomaly_row(
          "books", "break", cash$periode[[i]], "CASH", close, open + delta, gap
        )
      }
    }
  }
  if (!length(rows)) {
    return(fpa_anomaly_row("books", "clear", "", "BS", NA_real_, NA_real_, 0))
  }
  do.call(rbind, rows)
}

fpa_anomaly_driver_expected <- function(volumes) {
  if (is.null(volumes) || !nrow(volumes) || !"periode" %in% names(volumes)) return(NULL)
  num <- function(col) {
    if (!col %in% names(volumes)) return(rep(NA_real_, nrow(volumes)))
    suppressWarnings(as.numeric(volumes[[col]]))
  }
  occ <- num("taux_utilisation")
  occ[is.finite(occ) & occ > 1.5] <- occ[is.finite(occ) & occ > 1.5] / 100
  data.frame(
    periode = as.character(volumes$periode),
    rev = num("capacite") * occ * num("tarif"),
    pay = num("effectif") * num("cout_moyen"),
    stringsAsFactors = FALSE
  )
}

fpa_anomaly_driver <- function(pnl, volumes, floor_eur = FPA_ANOMALY_FLOOR) {
  exp <- fpa_anomaly_driver_expected(volumes)
  if (is.null(exp) || is.null(pnl) || !nrow(pnl)) return(fpa_anomaly_empty())
  rows <- list()
  add <- function(line, per, value, reference, gap) {
    rows[[length(rows) + 1L]] <<- fpa_anomaly_row("driver", "watch", per, line, value, reference, gap)
  }
  check <- function(line, col) {
    if (!line %in% names(pnl)) return()
    for (i in seq_len(nrow(exp))) {
      per <- exp$periode[[i]]
      j <- match(per, as.character(pnl$periode))
      if (is.na(j)) next
      reference <- exp[[col]][[i]]
      value <- suppressWarnings(as.numeric(pnl[[line]][[j]]))
      if (!is.finite(reference) || !is.finite(value) || abs(reference) < 1) next
      gap <- value - reference
      if (abs(gap) >= floor_eur) add(line, per, value, reference, gap)
    }
  }
  check("REV", "rev")
  check("PAYROLL", "pay")
  if (!length(rows)) return(fpa_anomaly_empty())
  out <- do.call(rbind, rows)
  out[order(-abs(out$gap)), , drop = FALSE]
}

fpa_anomaly_bucket_month <- function(history, line_map, bucket) {
  if (is.null(history) || !nrow(history) || is.null(line_map) || !length(line_map)) return(NULL)
  keys <- names(line_map)[as.character(unlist(line_map)) == bucket]
  if (!length(keys)) return(NULL)
  hit <- fpa_fold_label(history$libelle) %in% fpa_fold_label(keys)
  sl <- history[hit, , drop = FALSE]
  if (!nrow(sl)) return(NULL)
  agg <- tapply(sl$montant, as.character(sl$periode), sum)
  data.frame(periode = names(agg), montant = as.numeric(agg), stringsAsFactors = FALSE)
}

fpa_anomaly_season <- function(pnl, history, line_map, floor_eur = FPA_ANOMALY_FLOOR) {
  if (is.null(pnl) || !nrow(pnl)) return(fpa_anomaly_empty())
  lines <- intersect(c("REV", "COGS", "PAYROLL", "OPEX_OTHER"), names(pnl))
  rows <- list()
  for (line in lines) {
    hist <- fpa_anomaly_bucket_month(history, line_map, line)
    if (is.null(hist) || !nrow(hist)) next
    for (i in seq_len(nrow(pnl))) {
      per <- as.character(pnl$periode[[i]])
      value <- suppressWarnings(as.numeric(pnl[[line]][[i]]))
      if (!is.finite(value)) next
      month <- substr(per, 6, 7)
      year <- substr(per, 1, 4)
      prior <- hist[substr(hist$periode, 6, 7) == month & substr(hist$periode, 1, 4) != year, , drop = FALSE]
      if (!nrow(prior)) next
      reference <- stats::median(prior$montant)
      gap <- value - reference
      if (!is.finite(reference) || abs(gap) < floor_eur) next
      if (abs(gap) < 0.25 * max(abs(reference), 1)) next
      rows[[length(rows) + 1L]] <- fpa_anomaly_row("season", "watch", per, line, value, reference, gap)
    }
  }
  if (!length(rows)) return(fpa_anomaly_empty())
  out <- fpa_anomaly_collapse(do.call(rbind, rows))
  out[order(-abs(out$gap)), , drop = FALSE]
}

#' One flag when cash dwarfs the bills. Not one flag per liquidity ratio.
fpa_anomaly_thin <- function(bs, focus = NULL) {
  if (is.null(bs) || !nrow(bs)) return(fpa_anomaly_empty())
  pers <- as.character(bs$periode)
  if (!is.null(focus) && length(focus)) pers <- intersect(pers, as.character(focus))
  rows <- list()
  for (per in pers) {
    i <- match(per, as.character(bs$periode))
    parts <- fpa_anomaly_assets(bs, i)
    if (parts$cl >= 1000 || parts$cash < 10000) next
    if (parts$cash < 10 * parts$cl) next
    ratio <- parts$cash / parts$cl
    rows[[length(rows) + 1L]] <- fpa_anomaly_row(
      "ratio", "watch", per, "cash_ratio", ratio, parts$cl, parts$cash
    )
  }
  if (!length(rows)) return(fpa_anomaly_empty())
  do.call(rbind, rows)
}

fpa_anomaly_scan <- function(bs, pnl, cash = NULL, volumes = NULL, history = NULL, line_map = NULL, focus = NULL, floor_eur = FPA_ANOMALY_FLOOR) {
  parts <- list(
    fpa_anomaly_books(bs, cash),
    fpa_anomaly_driver(pnl, volumes, floor_eur),
    fpa_anomaly_season(pnl, history, line_map, floor_eur),
    fpa_anomaly_thin(bs, focus)
  )
  parts <- parts[vapply(parts, function(x) !is.null(x) && nrow(x) > 0, logical(1))]
  if (!length(parts)) return(fpa_anomaly_empty())
  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  out
}

FPA_ANOMALY_REOPEN_PCT <- 0.05
FPA_ANOMALY_REOPEN_EUR <- 1000
FPA_ANOMALY_STATUSES <- c("journal", "expliqué", "ignoré")

fpa_anomaly_key <- function(family, line_id, periode) {
  paste(as.character(family), as.character(line_id), as.character(periode), sep = "|")
}

fpa_anomaly_decisions_path <- function(config_path) {
  config_path <- as.character(config_path %||% "")
  if (!length(config_path) || !nzchar(config_path[[1]])) return("")
  file.path(dirname(config_path[[1]]), "config", "anomaly-decisions.json")
}

#' journal, expliqué or ignoré from a hand-typed word, or "".
fpa_anomaly_status_norm <- function(x) {
  x <- tolower(trimws(as.character(x %||% "")))
  if (!length(x) || !nzchar(x[[1]])) return("")
  x <- iconv(x[[1]], "UTF-8", "ASCII//TRANSLIT", sub = "")
  x <- gsub("[^a-z]", "", x)
  if (x %in% c("journal", "journalise", "journalised", "logged", "log")) return("journal")
  if (x %in% c("explique", "expliquee", "explained", "explain", "ok")) return("expliqué")
  if (x %in% c("ignore", "ignoree", "ignored", "skip")) return("ignoré")
  ""
}

fpa_anomaly_month_norm <- function(x) {
  x <- trimws(as.character(x %||% ""))
  if (!length(x) || !nzchar(x[[1]])) return("")
  m <- regmatches(x[[1]], regexec("^([0-9]{4})[-/. ]?([0-9]{1,2})", x[[1]]))[[1]]
  if (length(m) != 3L) return("")
  mo <- as.integer(m[[3]])
  if (is.na(mo) || mo < 1L || mo > 12L) return("")
  sprintf("%s-%02d", m[[2]], mo)
}

fpa_anomaly_amount_norm <- function(x) {
  if (is.null(x) || !length(x)) return(NA_real_)
  if (is.numeric(x)) return(as.numeric(x[[1]]))
  s <- gsub("[\\s\u00a0\u202f]|EUR|\u20ac", "", as.character(x[[1]]), perl = TRUE)
  s <- sub(",", ".", s, fixed = TRUE)
  suppressWarnings(as.numeric(s))
}

#' Decisions on anomaly rows, one row per check + line + month. A missing or
#' broken file reads as no decision. Entries with an unknown status, an empty
#' check or a month that cannot be read are skipped; the last entry for a key wins.
fpa_anomaly_decisions_read <- function(path) {
  empty <- data.frame(
    key = character(), check = character(), line = character(), month = character(),
    status = character(), amount = numeric(), at = character(), note = character(),
    stringsAsFactors = FALSE
  )
  path <- as.character(path %||% "")
  if (!length(path) || !nzchar(path[[1]]) || !file.exists(path[[1]])) return(empty)
  raw <- tryCatch(jsonlite::fromJSON(path[[1]], simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(raw)) return(empty)
  items <- if (is.list(raw) && !is.null(raw$decisions)) raw$decisions else raw
  if (!is.list(items) || !length(items)) return(empty)
  keyed <- !is.null(names(items)) && all(nzchar(names(items)))
  rows <- list()
  for (k in seq_along(items)) {
    it <- items[[k]]
    if (!is.list(it)) next
    if (keyed && is.null(it$check)) {
      bits <- strsplit(names(items)[[k]], "|", fixed = TRUE)[[1]]
      if (length(bits) == 3L) {
        it$check <- bits[[1]]
        it$line <- bits[[2]]
        it$month <- bits[[3]]
      }
    }
    check <- tolower(trimws(as.character(it$check %||% it$family %||% "")))
    line <- trimws(as.character(it$line %||% it$line_id %||% ""))
    month <- fpa_anomaly_month_norm(it$month %||% it$periode %||% "")
    status <- fpa_anomaly_status_norm(it$status %||% it$decision %||% "")
    if (!length(check) || !nzchar(check) || !nzchar(line) || !nzchar(month) || !nzchar(status)) next
    rows[[length(rows) + 1L]] <- data.frame(
      key = fpa_anomaly_key(check, line, month), check = check, line = line, month = month,
      status = status, amount = fpa_anomaly_amount_norm(it$amount %||% it$gap),
      at = as.character(it$at %||% "")[1], note = as.character(it$note %||% "")[1],
      stringsAsFactors = FALSE
    )
  }
  if (!length(rows)) return(empty)
  out <- do.call(rbind, rows)
  out <- out[!duplicated(out$key, fromLast = TRUE), , drop = FALSE]
  rownames(out) <- NULL
  out
}

fpa_anomaly_decisions_write <- function(path, dec) {
  path <- as.character(path %||% "")[1]
  if (is.na(path) || !nzchar(path)) return(invisible(FALSE))
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  dec <- dec[order(dec$check, dec$line, dec$month), , drop = FALSE]
  items <- lapply(seq_len(nrow(dec)), function(i) {
    list(
      check = dec$check[[i]], line = dec$line[[i]], month = dec$month[[i]],
      status = dec$status[[i]],
      amount = if (is.finite(dec$amount[[i]])) round(dec$amount[[i]], 2) else NULL,
      at = dec$at[[i]], note = dec$note[[i]]
    )
  })
  body <- jsonlite::toJSON(list(version = 1L, decisions = items), auto_unbox = TRUE, pretty = TRUE, null = "null")
  tmp <- paste0(path, ".tmp")
  writeLines(enc2utf8(as.character(body)), tmp, useBytes = TRUE)
  ok <- file.copy(tmp, path, overwrite = TRUE)
  unlink(tmp)
  invisible(isTRUE(ok))
}

#' Set or clear one status on a set of scan rows. status "" removes the decision.
fpa_anomaly_decisions_set <- function(dec, scan, keys, status, at = format(Sys.time(), "%Y-%m-%d %H:%M"), note = "") {
  keys <- unique(as.character(keys %||% character()))
  if (!length(keys)) return(dec)
  status <- if (nzchar(as.character(status %||% ""))) fpa_anomaly_status_norm(status) else ""
  dec <- dec[!dec$key %in% keys, , drop = FALSE]
  if (!nzchar(status)) return(dec)
  scan_keys <- if (!is.null(scan) && nrow(scan)) fpa_anomaly_key(scan$family, scan$line_id, scan$periode) else character()
  add <- lapply(keys, function(k) {
    bits <- strsplit(k, "|", fixed = TRUE)[[1]]
    if (length(bits) != 3L) return(NULL)
    hit <- match(k, scan_keys)
    data.frame(
      key = k, check = bits[[1]], line = bits[[2]], month = bits[[3]], status = status,
      amount = if (is.na(hit)) NA_real_ else as.numeric(scan$gap[[hit]]),
      at = at, note = as.character(note %||% ""), stringsAsFactors = FALSE
    )
  })
  add <- add[!vapply(add, is.null, logical(1))]
  if (!length(add)) return(dec)
  out <- rbind(dec, do.call(rbind, add))
  rownames(out) <- NULL
  out
}

#' Marks each scan row with its decision. A decided row is hidden until its
#' amount moves by more than pct or more than eur since the decision.
fpa_anomaly_apply_decisions <- function(scan, dec, pct = FPA_ANOMALY_REOPEN_PCT, eur = FPA_ANOMALY_REOPEN_EUR) {
  if (is.null(scan) || !nrow(scan)) return(scan)
  scan$key <- fpa_anomaly_key(scan$family, scan$line_id, scan$periode)
  scan$decision <- ""
  scan$decided_amount <- NA_real_
  scan$decided_at <- ""
  scan$moved <- FALSE
  scan$hidden <- FALSE
  if (is.null(dec) || !nrow(dec)) return(scan)
  hit <- match(scan$key, dec$key)
  on <- !is.na(hit) & as.character(scan$level) != "clear"
  if (!any(on)) return(scan)
  scan$decision[on] <- dec$status[hit[on]]
  scan$decided_amount[on] <- dec$amount[hit[on]]
  scan$decided_at[on] <- dec$at[hit[on]]
  was <- scan$decided_amount
  now <- suppressWarnings(as.numeric(scan$gap))
  d <- abs(now - was)
  moved <- on & is.finite(was) & is.finite(now) & (d > eur | d > pct * abs(was))
  scan$moved <- moved
  scan$hidden <- on & !moved
  scan
}

#' Scan without the rows a decision hides. Used by counts outside the Anomalies page.
fpa_anomaly_drop_decided <- function(scan, config_path) {
  if (is.null(scan) || !nrow(scan)) return(scan)
  dec <- tryCatch(fpa_anomaly_decisions_read(fpa_anomaly_decisions_path(config_path)), error = function(e) NULL)
  if (is.null(dec) || !nrow(dec)) return(scan)
  out <- fpa_anomaly_apply_decisions(scan, dec)
  out <- out[!out$hidden, setdiff(names(out), c("key", "decision", "decided_amount", "decided_at", "moved", "hidden")), drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Rows of one check and line that carry the same amount, within tol, become one
#' group with its months. Other rows stay groups of one. Order follows the scan.
fpa_anomaly_group <- function(rows, tol = 1) {
  if (is.null(rows) || !nrow(rows)) return(list())
  used <- rep(FALSE, nrow(rows))
  out <- list()
  for (i in seq_len(nrow(rows))) {
    if (used[[i]]) next
    same <- which(!used & rows$family == rows$family[[i]] & rows$line_id == rows$line_id[[i]] &
      is.finite(rows$gap) & is.finite(rows$gap[[i]]) & abs(rows$gap - rows$gap[[i]]) <= tol)
    if (!length(same)) same <- i
    used[same] <- TRUE
    sl <- rows[same, , drop = FALSE]
    sl <- sl[order(sl$periode), , drop = FALSE]
    out[[length(out) + 1L]] <- list(
      rows = sl,
      first = sl$periode[[1]],
      last = sl$periode[[nrow(sl)]],
      n = nrow(sl),
      keys = fpa_anomaly_key(sl$family, sl$line_id, sl$periode)
    )
  }
  out
}
