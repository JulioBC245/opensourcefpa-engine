# fpa-commentary.R — Management commentary on material actual-vs-budget gaps.
# LAST CHANGE: 2026-11-23
# Local only. No network, no model call. The forecast numbers are not changed.
# A gap is material when both tests pass: the percent and the amount.
# A budget of zero has no percent, so the amount test alone flags it.
# Only closed months (status actual) are listed. Forecast rows stay out.
# variance_abs in the file is actual minus budget, the same sign as the sentence.

fpa_commentary_cols <- function() {
  c(
    "period", "line_item", "actual", "budget", "variance_abs", "variance_pct",
    "auto_explanation", "q1_validation", "q2_reason", "q3_impact", "q4_action",
    "submitted_at", "user_label"
  )
}

fpa_commentary_path <- function(paths) {
  file.path(paths$work %||% tempfile("fpa-cmt"), "commentary.csv")
}

fpa_commentary_history_path <- function(paths) {
  file.path(paths$work %||% tempfile("fpa-cmt"), "commentary-history.csv")
}

fpa_commentary_settings_path <- function(paths) {
  file.path(paths$work %||% tempfile("fpa-cmt"), "commentary-settings.json")
}

fpa_commentary_num <- function(x) {
  if (is.null(x) || !length(x)) return(NA_real_)
  suppressWarnings(as.numeric(x[[1]]))
}

fpa_commentary_clip <- function(x, n) {
  x <- as.character(if (is.null(x) || !length(x)) "" else x[[1]])
  if (!length(x) || is.na(x)) return("")
  Encoding(x) <- "UTF-8"
  if (nchar(x, type = "chars") <= n) return(x)
  substr(x, 1L, n)
}

fpa_commentary_eur <- function(x) {
  x <- fpa_commentary_num(x)
  if (!is.finite(x)) return("")
  neg <- x < 0
  s <- format(round(abs(x)), big.mark = " ", scientific = FALSE, trim = TRUE)
  s <- gsub(" ", " ", s, fixed = TRUE)
  if (neg) paste0("-", s) else s
}

fpa_commentary_pct_txt <- function(pct) {
  pct <- fpa_commentary_num(pct)
  if (!is.finite(pct)) return("")
  p <- abs(pct) * 100
  if (abs(p - round(p)) < 0.05) {
    return(format(round(p), trim = TRUE, scientific = FALSE))
  }
  format(round(p, 1), nsmall = 1, decimal.mark = ",", trim = TRUE, scientific = FALSE)
}

#' Defaults, then config$commentary when present, then the local sidecar.
#' The sidecar wins so a choice on this machine survives a published config sync.
#' pct_points is 10 for 10 percent. abs is currency.
fpa_commentary_settings_read <- function(paths, config = NULL) {
  base <- list(pct_points = 10, abs = 1000, user = "Direction")
  cmt <- if (is.list(config)) config$commentary else NULL
  if (is.list(cmt)) {
    pct <- fpa_commentary_num(cmt$pct %||% NA)
    if (is.finite(pct) && pct >= 0) base$pct_points <- if (pct <= 1) pct * 100 else pct
    ab <- fpa_commentary_num(cmt$abs %||% cmt$amount %||% NA)
    if (is.finite(ab) && ab >= 0) base$abs <- ab
  }
  path <- fpa_commentary_settings_path(paths)
  if (!nzchar(path) || !file.exists(path)) return(base)
  got <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(got)) return(base)
  pct <- fpa_commentary_num(got$pct_points %||% NA)
  ab <- fpa_commentary_num(got$abs %||% NA)
  user <- as.character(got$user %||% "")
  if (is.finite(pct) && pct >= 0 && pct <= 100) base$pct_points <- pct
  if (is.finite(ab) && ab >= 0) base$abs <- ab
  if (length(user) && nzchar(user[[1]]) && !is.na(user[[1]])) base$user <- user[[1]]
  base
}

fpa_commentary_settings_write <- function(paths, pct_points, abs_amt, user) {
  dir.create(paths$work, recursive = TRUE, showWarnings = FALSE)
  payload <- list(
    pct_points = as.numeric(pct_points),
    abs = as.numeric(abs_amt),
    user = fpa_commentary_clip(user, 80L)
  )
  jsonlite::write_json(payload, fpa_commentary_settings_path(paths), auto_unbox = TRUE, pretty = TRUE)
  invisible(TRUE)
}

fpa_commentary_months <- function(var_df) {
  if (is.null(var_df) || !nrow(var_df) || !"periode" %in% names(var_df)) return(character())
  pers <- as.character(var_df$periode)
  if ("status" %in% names(var_df)) {
    st <- tolower(trimws(as.character(var_df$status)))
    st[is.na(st)] <- ""
    keep <- !nzchar(st) | st %in% c("actual", "closed", "reel", "réalisé")
    pers <- pers[keep]
  }
  sort(unique(pers[nzchar(pers) & !is.na(pers)]))
}

fpa_commentary_cash_ids <- function() c("CASH", "CASH_CLOSE", "TRESORERIE")

fpa_commentary_cash_budget_month <- function(budget, month) {
  if (is.null(budget) || !nrow(budget)) return(FALSE)
  if (!all(c("periode", "functional_label") %in% names(budget))) return(FALSE)
  month <- as.character(month %||% "")
  if (!nzchar(month)) return(FALSE)
  labs <- toupper(trimws(as.character(budget$functional_label)))
  pers <- as.character(budget$periode)
  any(pers == month & labs %in% fpa_commentary_cash_ids())
}

fpa_commentary_cash_row <- function(cash, budget, month) {
  if (!fpa_commentary_cash_budget_month(budget, month)) return(NULL)
  if (is.null(cash) || !nrow(cash) || !"cash_close" %in% names(cash)) return(NULL)
  month <- as.character(month)
  labs <- toupper(trimws(as.character(budget$functional_label)))
  pers <- as.character(budget$periode)
  hit <- which(pers == month & labs %in% fpa_commentary_cash_ids())
  ch <- which(as.character(cash$periode) == month)
  if (!length(hit) || !length(ch)) return(NULL)
  bud <- fpa_commentary_num(budget$montant[[hit[[1]]]])
  actual <- fpa_commentary_num(cash$cash_close[[ch[[1]]]])
  if (!is.finite(actual) || !is.finite(bud)) return(NULL)
  variance <- actual - bud
  pct <- if (abs(bud) > 1e-9) variance / bud else NA_real_
  data.frame(
    periode = month, line_id = "CASH", actual = actual, budget = bud,
    variance = variance, variance_pct = pct,
    price = NA_real_, volume = NA_real_, mix = NA_real_,
    rate = NA_real_, headcount = NA_real_, unexplained = variance,
    status = "actual",
    stringsAsFactors = FALSE
  )
}

fpa_commentary_people <- function(volumes, month) {
  if (is.null(volumes) || !nrow(volumes)) return(NA_real_)
  need <- c("periode", "effectif", "effectif_budget")
  if (!all(need %in% names(volumes))) return(NA_real_)
  sl <- volumes[as.character(volumes$periode) == as.character(month), , drop = FALSE]
  if (!nrow(sl)) return(NA_real_)
  h1 <- fpa_commentary_num(sl$effectif[[1]])
  h0 <- fpa_commentary_num(sl$effectif_budget[[1]])
  if (!is.finite(h1) || !is.finite(h0)) return(NA_real_)
  h1 - h0
}

fpa_commentary_people_txt <- function(people) {
  people <- fpa_commentary_num(people)
  if (!is.finite(people)) return("")
  rounded <- round(people, 1)
  txt <- format(abs(rounded), trim = TRUE, scientific = FALSE)
  txt <- sub("\\.0$", "", txt)
  if (rounded > 0) paste0("+", txt) else if (rounded < 0) paste0("-", txt) else "0"
}

fpa_commentary_label <- function(id) {
  id <- as.character(id %||% "")
  if (id %in% c("CASH", "CASH_CLOSE")) {
    screen <- tryCatch(fpa_screen("cmt_cash_line"), error = function(e) "")
    if (nzchar(screen)) return(screen)
  }
  lab <- tryCatch(fpa_line_fr(id), error = function(e) "")
  if (!nzchar(lab) || identical(lab, id)) id else lab
}

fpa_commentary_auto <- function(row, label, volumes = NULL) {
  raw <- fpa_commentary_num(row$variance)
  pct <- fpa_commentary_num(row$variance_pct)
  bud <- fpa_commentary_num(row$budget)
  eur <- fpa_commentary_eur(raw)
  pct_txt <- paste0(fpa_commentary_pct_txt(pct), " %")
  main <- if (!is.finite(pct) && is.finite(bud) && abs(bud) < 1) {
    fpa_screen("cmt_auto_zero", label, eur)
  } else if (!is.finite(pct)) {
    fpa_screen("cmt_auto_amt", label, eur)
  } else if (is.finite(raw) && raw < 0) {
    fpa_screen("cmt_auto_under", label, pct_txt, eur)
  } else {
    fpa_screen("cmt_auto_over", label, pct_txt, eur)
  }
  take <- function(nm) {
    if (!nm %in% names(row)) return(NA_real_)
    fpa_commentary_num(row[[nm]])
  }
  drv <- c(
    price = take("price"), volume = take("volume"), mix = take("mix"),
    rate = take("rate"), headcount = take("headcount")
  )
  drv <- drv[is.finite(drv) & abs(drv) >= 0.5]
  if (!length(drv)) return(paste0(main, fpa_screen("cmt_drv_none")))
  best <- names(drv)[[which.max(abs(drv))]]
  amt <- fpa_commentary_eur(drv[[best]])
  extra <- if (identical(best, "headcount")) {
    people <- fpa_commentary_people(volumes, row$periode[[1]])
    ptxt <- fpa_commentary_people_txt(people)
    if (nzchar(ptxt)) fpa_screen("cmt_drv_head", amt, ptxt) else fpa_screen("cmt_drv_head_eur", amt)
  } else {
    fpa_screen(paste0("cmt_drv_", best), amt)
  }
  paste0(main, extra)
}

fpa_commentary_blank <- function() {
  data.frame(
    periode = character(), line_id = character(),
    actual = numeric(), budget = numeric(),
    variance = numeric(), variance_pct = numeric(),
    auto_explanation = character(),
    stringsAsFactors = FALSE
  )
}

#' Material P&L rows for one closed month, plus a cash row when the budget has one.
#' pct is a fraction (0.10). abs_amt is currency. Both must hold.
fpa_commentary_material <- function(var_df, month, pct = 0.10, abs_amt = 1000,
                                    volumes = NULL, budget = NULL, cash = NULL,
                                    label_fn = NULL) {
  blank <- fpa_commentary_blank()
  month <- as.character(if (is.null(month) || !length(month)) "" else month[[1]])
  if (!nzchar(month) || is.null(var_df) || !nrow(var_df)) return(blank)
  if (!all(c("periode", "line_id", "actual", "budget", "variance") %in% names(var_df))) return(blank)
  pct <- fpa_commentary_num(pct)
  abs_amt <- fpa_commentary_num(abs_amt)
  if (!is.finite(pct) || pct < 0) pct <- 0.10
  if (pct > 1) pct <- pct / 100
  if (!is.finite(abs_amt) || abs_amt < 0) abs_amt <- 1000
  sl <- var_df[as.character(var_df$periode) == month, , drop = FALSE]
  if ("status" %in% names(sl) && nrow(sl)) {
    st <- tolower(trimws(as.character(sl$status)))
    st[is.na(st)] <- ""
    sl <- sl[!nzchar(st) | st %in% c("actual", "closed", "reel", "réalisé"), , drop = FALSE]
  }
  extra <- fpa_commentary_cash_row(cash, budget, month)
  if (!is.null(extra)) {
    have <- toupper(as.character(sl$line_id))
    if (!any(have %in% c("CASH", "CASH_CLOSE"))) {
      for (nm in setdiff(names(sl), names(extra))) extra[[nm]] <- NA
      if (nrow(sl)) {
        extra <- extra[, names(sl), drop = FALSE]
        sl <- rbind(sl, extra)
      } else {
        sl <- extra
      }
    }
  }
  if (!nrow(sl)) return(blank)
  keep <- vapply(seq_len(nrow(sl)), function(i) {
    v <- fpa_commentary_num(sl$variance[[i]])
    bud <- fpa_commentary_num(sl$budget[[i]])
    vp <- if ("variance_pct" %in% names(sl)) fpa_commentary_num(sl$variance_pct[[i]]) else NA_real_
    if (!is.finite(vp) && is.finite(v) && is.finite(bud) && abs(bud) > 1e-9) vp <- v / bud
    if (!is.finite(v) || abs(v) + 1e-6 < abs_amt) return(FALSE)
    if (is.finite(vp) && abs(vp) + 1e-9 >= pct) return(TRUE)
    if (!is.finite(vp) && is.finite(bud) && abs(bud) < 1) return(TRUE)
    FALSE
  }, logical(1))
  sl <- sl[keep, , drop = FALSE]
  if (!nrow(sl)) return(blank)
  rank <- c(
    REV = 1L, OTHER_OP_INC = 2L, COGS = 3L, PAYROLL = 4L, OPEX_OTHER = 5L,
    D_A = 6L, FIN = 7L, EXCEP = 8L, TAX = 9L, CASH = 10L, CASH_CLOSE = 11L
  )
  ord <- rank[as.character(sl$line_id)]
  ord[is.na(ord)] <- 100L
  sl <- sl[order(ord), , drop = FALSE]
  if (!is.function(label_fn)) label_fn <- fpa_commentary_label
  sl$auto_explanation <- vapply(seq_len(nrow(sl)), function(i) {
    one <- sl[i, , drop = FALSE]
    lab <- tryCatch(label_fn(as.character(one$line_id[[1]])), error = function(e) as.character(one$line_id[[1]]))
    tryCatch(fpa_commentary_auto(one, lab, volumes), error = function(e) "")
  }, character(1))
  sl
}

fpa_commentary_empty <- function() {
  cols <- fpa_commentary_cols()
  out <- as.data.frame(setNames(replicate(length(cols), character(), simplify = FALSE), cols), stringsAsFactors = FALSE)
  for (nm in c("actual", "budget", "variance_abs", "variance_pct")) out[[nm]] <- numeric()
  out
}

fpa_commentary_write <- function(path, df) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(df, path, row.names = FALSE, fileEncoding = "UTF-8", na = "")
  file.exists(path)
}

fpa_commentary_read <- function(paths) {
  path <- fpa_commentary_path(paths)
  cols <- fpa_commentary_cols()
  if (!nzchar(path) || !file.exists(path)) return(fpa_commentary_empty())
  df <- tryCatch(
    utils::read.csv(path, stringsAsFactors = FALSE, fileEncoding = "UTF-8", check.names = FALSE),
    error = function(e) NULL
  )
  if (is.null(df)) return(fpa_commentary_empty())
  for (nm in cols) if (!nm %in% names(df)) df[[nm]] <- if (nm %in% c("actual", "budget", "variance_abs", "variance_pct")) NA_real_ else ""
  df <- df[, cols, drop = FALSE]
  for (nm in c("actual", "budget", "variance_abs", "variance_pct")) {
    df[[nm]] <- suppressWarnings(as.numeric(df[[nm]]))
  }
  for (nm in setdiff(cols, c("actual", "budget", "variance_abs", "variance_pct"))) {
    df[[nm]] <- as.character(df[[nm]])
    df[[nm]][is.na(df[[nm]])] <- ""
  }
  df
}

fpa_commentary_read_history <- function(paths) {
  path <- fpa_commentary_history_path(paths)
  cols <- c(fpa_commentary_cols(), "replaced_at")
  empty <- fpa_commentary_empty()
  empty$replaced_at <- character()
  if (!nzchar(path) || !file.exists(path)) return(empty)
  df <- tryCatch(
    utils::read.csv(path, stringsAsFactors = FALSE, fileEncoding = "UTF-8", check.names = FALSE),
    error = function(e) NULL
  )
  if (is.null(df)) return(empty)
  for (nm in cols) if (!nm %in% names(df)) df[[nm]] <- ""
  df[, cols, drop = FALSE]
}

fpa_commentary_save <- function(paths, row) {
  cols <- fpa_commentary_cols()
  if (is.null(row) || !nrow(row) || !all(cols %in% names(row))) {
    return(list(ok = FALSE, reason = "columns"))
  }
  one <- row[1, cols, drop = FALSE]
  one$period <- fpa_commentary_clip(one$period, 16L)
  one$line_item <- fpa_commentary_clip(one$line_item, 40L)
  one$q1_validation <- fpa_commentary_clip(one$q1_validation, 16L)
  one$q2_reason <- fpa_commentary_clip(one$q2_reason, 500L)
  one$q3_impact <- fpa_commentary_clip(one$q3_impact, 16L)
  one$q4_action <- fpa_commentary_clip(one$q4_action, 300L)
  one$user_label <- fpa_commentary_clip(one$user_label, 80L)
  one$auto_explanation <- as.character(one$auto_explanation[[1]] %||% "")
  one$submitted_at <- as.character(one$submitted_at[[1]] %||% "")
  if (!nzchar(one$period) || !nzchar(one$line_item)) return(list(ok = FALSE, reason = "key"))
  if (!one$q1_validation %in% c("yes", "partial", "no")) return(list(ok = FALSE, reason = "q1"))
  if (!nzchar(trimws(one$q2_reason))) return(list(ok = FALSE, reason = "q2"))
  if (!one$q3_impact %in% c("one_off", "recurring", "adjust")) return(list(ok = FALSE, reason = "q3"))
  if (!nzchar(one$user_label)) one$user_label <- "Direction"
  for (nm in c("actual", "budget", "variance_abs", "variance_pct")) {
    one[[nm]] <- fpa_commentary_num(one[[nm]])
  }
  cur <- fpa_commentary_read(paths)
  hit <- which(cur$period == one$period & cur$line_item == one$line_item)
  if (length(hit)) {
    old <- cur[hit[[1]], cols, drop = FALSE]
    old$replaced_at <- one$submitted_at
    hist_path <- fpa_commentary_history_path(paths)
    hist <- fpa_commentary_read_history(paths)
    hist <- rbind(hist, old[, names(hist), drop = FALSE])
    if (!isTRUE(fpa_commentary_write(hist_path, hist))) return(list(ok = FALSE, reason = "history"))
    cur[hit[[1]], cols] <- one
  } else {
    cur <- rbind(cur, one)
  }
  if (!isTRUE(fpa_commentary_write(fpa_commentary_path(paths), cur))) {
    return(list(ok = FALSE, reason = "write"))
  }
  list(ok = TRUE, reason = "", path = fpa_commentary_path(paths))
}

fpa_commentary_queue <- function(df) {
  if (is.null(df) || !nrow(df) || !"q3_impact" %in% names(df)) return(fpa_commentary_empty())
  out <- df[df$q3_impact %in% c("recurring", "adjust"), , drop = FALSE]
  if (!nrow(out)) return(fpa_commentary_empty())
  out
}

fpa_commentary_period <- function(df, period) {
  if (is.null(df) || !nrow(df)) return(fpa_commentary_empty())
  period <- as.character(period %||% "")
  df[df$period == period, , drop = FALSE]
}

fpa_commentary_esc <- function(x) {
  x <- as.character(if (is.null(x) || !length(x) || is.na(x[[1]])) "" else x[[1]])
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x
}

#' One-page HTML for the selected period. Not the management-report composer.
fpa_commentary_html <- function(df, period, company = "") {
  period <- as.character(period %||% "")
  rows <- if (is.null(df)) fpa_commentary_empty() else df
  body <- if (!nrow(rows)) {
    "<p>Aucune ligne pour ce mois.</p>"
  } else {
    blocks <- lapply(seq_len(nrow(rows)), function(i) {
      r <- rows[i, , drop = FALSE]
      paste0(
        "<article class=\"card\"><h2>", fpa_commentary_esc(r$line_item), "</h2>",
        "<p>", fpa_commentary_esc(r$auto_explanation), "</p>",
        "<p>Réalisé ", fpa_commentary_esc(fpa_commentary_eur(r$actual)),
        " · Budget ", fpa_commentary_esc(fpa_commentary_eur(r$budget)),
        " · ", fpa_commentary_esc(fpa_commentary_eur(r$variance_abs)),
        "</p><p>", fpa_commentary_esc(r$q2_reason), "</p>",
        "<p>", fpa_commentary_esc(r$q3_impact), " · ", fpa_commentary_esc(r$q4_action), "</p>",
        "</article>"
      )
    })
    paste(unlist(blocks), collapse = "")
  }
  paste0(
    "<!DOCTYPE html><html lang=\"fr\"><head><meta charset=\"utf-8\"/>",
    "<title>", fpa_commentary_esc(paste("Commentaire", period)), "</title>",
    "<style>body{font-family:Segoe UI,sans-serif;color:#0f2f3a;margin:24px;}",
    "h1{font-size:20px;} .card{border:1px solid #d6e1e5;border-radius:8px;padding:12px;margin:0 0 12px;}",
    "</style></head><body><h1>", fpa_commentary_esc(company), " · ",
    fpa_commentary_esc(period), "</h1>", body, "</body></html>"
  )
}
