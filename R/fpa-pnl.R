# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-pnl.R — Monthly P&L through net income
# LAST CHANGE: 2026-09-18 — L1/L2

#' Month key shared by the import and the built statement.
#' A period that is not a date stays blank. One bad cell must not stop the book.
fpa_pnl_period_key <- function(x) {
  x <- as.character(x)
  out <- rep(NA_character_, length(x))
  if (!length(x)) return(out)
  ok <- !is.na(x) & nzchar(x)
  ym <- ok & grepl("^[0-9]{4}-[0-9]{2}$", x)
  out[ym] <- x[ym]
  rest <- ok & !ym
  if (any(rest)) {
    d <- suppressWarnings(as.Date(x[rest]))
    good <- !is.na(d)
    idx <- which(rest)
    out[idx[good]] <- format(d[good], "%Y-%m")
  }
  out
}

#' TRUE when one amount sits within one currency unit of a control total.
fpa_pnl_near <- function(value, targets, tol = 1) {
  targets <- suppressWarnings(as.numeric(targets))
  targets <- targets[is.finite(targets)]
  value <- suppressWarnings(as.numeric(value))
  if (length(value) != 1L || !is.finite(value) || !length(targets)) return(FALSE)
  any(abs(targets - value) <= tol)
}

#' Operating result and net result, raw and with FIN and EXCEP reversed.
fpa_pnl_month_math <- function(sl) {
  take <- function(id) sum(suppressWarnings(as.numeric(sl$montant[sl$functional_label == id])), na.rm = TRUE)
  oi <- take("REV") + take("OTHER_OP_INC") - take("COGS") - take("PAYROLL") - take("OPEX_OTHER") - take("D_A")
  fin <- take("FIN")
  excep <- take("EXCEP")
  tax <- take("TAX")
  list(
    oi = oi, fin = fin, excep = excep, tax = tax,
    ni = oi - fin - excep - tax,
    ni_flip = oi - (-fin) - (-excep) - tax
  )
}

#' Control totals that can prove the net result. The financial-block subtotal
#' equals the signed lines, so it is not a net-result proof.
fpa_pnl_result_targets <- function(targets, fin, excep, tol = 1) {
  targets <- suppressWarnings(as.numeric(targets))
  targets <- targets[is.finite(targets)]
  block <- c(fin, excep, fin + excep)
  block <- block[is.finite(block) & abs(block) > tol]
  if (!length(targets) || !length(block)) return(targets)
  targets[!vapply(targets, function(t) any(abs(t - block) <= tol), logical(1))]
}

#' One sign for the whole book. Flip FIN and EXCEP only when the flipped net
#' result matches a control total and the raw net result does not, on more
#' months than the reverse. A file that already uses a positive expense stays.
fpa_pnl_align_net_sign <- function(mapped, tol = 1) {
  if (is.null(mapped) || !nrow(mapped)) return(mapped)
  if (!all(c("functional_label", "montant", "period_end") %in% names(mapped))) return(mapped)
  if (isTRUE(attr(mapped, "fpa_sign_flipped"))) return(mapped)
  if (!any(mapped$functional_label %in% c("FIN", "EXCEP"))) return(mapped)
  controls <- attr(mapped, "fpa_controls")
  in_frame <- mapped[mapped$functional_label %in% c("SUBTOTAL", "SECTION"), , drop = FALSE]
  if (is.null(controls) || !nrow(controls)) controls <- in_frame
  if (is.null(controls) || !nrow(controls)) return(mapped)
  keys <- fpa_pnl_period_key(mapped$period_end)
  ckeys <- fpa_pnl_period_key(controls$period_end)
  flip_n <- 0L
  keep_n <- 0L
  for (p in unique(keys[!is.na(keys)])) {
    sl <- mapped[keys == p & !mapped$functional_label %in% c("SUBTOTAL", "SECTION", "IGNORE"), , drop = FALSE]
    if (!nrow(sl)) next
    math <- fpa_pnl_month_math(sl)
    tgt <- fpa_pnl_result_targets(controls$montant[ckeys == p], math$fin, math$excep)
    raw_hit <- fpa_pnl_near(math$oi, controls$montant[ckeys == p], tol) && fpa_pnl_near(math$ni, tgt, tol)
    flip_hit <- fpa_pnl_near(math$oi, controls$montant[ckeys == p], tol) && fpa_pnl_near(math$ni_flip, tgt, tol)
    if (isTRUE(flip_hit) && !isTRUE(raw_hit)) flip_n <- flip_n + 1L
    if (isTRUE(raw_hit) && !isTRUE(flip_hit)) keep_n <- keep_n + 1L
  }
  if (flip_n > keep_n && flip_n > 0L) {
    hit <- mapped$functional_label %in% c("FIN", "EXCEP")
    mapped$montant[hit] <- -suppressWarnings(as.numeric(mapped$montant[hit]))
    attr(mapped, "fpa_sign_flipped") <- TRUE
  }
  mapped
}

#' Control rows for one mapped frame. Absent controls mean there is nothing to prove.
fpa_pnl_control_rows <- function(mapped) {
  controls <- attr(mapped, "fpa_controls")
  if (!is.null(controls) && nrow(controls)) return(controls)
  if (is.null(mapped) || !nrow(mapped) || !("functional_label" %in% names(mapped))) {
    return(data.frame())
  }
  mapped[mapped$functional_label %in% c("SUBTOTAL", "SECTION"), , drop = FALSE]
}

#' TRUE when this month's operating result and net result each meet a control total.
#' A month with no control total is treated as already proved.
fpa_pnl_identity_ok <- function(pnl, i, controls, tol = 1) {
  if (is.null(controls) || !nrow(controls) || is.null(pnl) || !nrow(pnl)) return(TRUE)
  p <- as.character(pnl$periode[[i]])
  ckeys <- fpa_pnl_period_key(controls$period_end)
  tgt <- suppressWarnings(as.numeric(controls$montant[ckeys == p]))
  tgt <- tgt[is.finite(tgt)]
  if (!length(tgt)) return(TRUE)
  oi <- suppressWarnings(as.numeric(pnl$OI[[i]]))
  ni <- suppressWarnings(as.numeric(pnl$NI[[i]]))
  fin <- suppressWarnings(as.numeric(pnl$FIN[[i]]))
  excep <- if ("EXCEP" %in% names(pnl)) suppressWarnings(as.numeric(pnl$EXCEP[[i]])) else 0
  ni_tgt <- fpa_pnl_result_targets(tgt, fin, excep)
  fpa_pnl_near(oi, tgt, tol) && (!length(ni_tgt) || fpa_pnl_near(ni, ni_tgt, tol))
}

#' Keep the imported month when a frozen close no longer matches the file.
#' The frozen file is updated for those months so the next run stays on the file.
fpa_pnl_prefer_source <- function(fresh, locked, mapped, paths = NULL, tol = 1) {
  findings <- fpa_findings_empty()
  if (is.null(locked) || !nrow(locked)) return(list(pnl = locked, findings = findings))
  if (is.null(fresh) || !nrow(fresh)) return(list(pnl = locked, findings = findings))
  controls <- fpa_pnl_control_rows(mapped)
  ids <- intersect(fpa_pnl_input_ids(), names(locked))
  restored <- character()
  for (j in seq_len(nrow(locked))) {
    p <- as.character(locked$periode[[j]])
    i <- match(p, as.character(fresh$periode))
    if (is.na(i)) next
    if (fpa_pnl_identity_ok(locked, j, controls, tol)) next
    if (!fpa_pnl_identity_ok(fresh, i, controls, tol)) next
    for (id in ids) locked[[id]][[j]] <- fresh[[id]][[i]]
    restored <- c(restored, p)
  }
  if (length(restored)) {
    locked <- fpa_pnl_derive(locked)
    for (p in restored) {
      findings <- rbind(findings, fpa_finding(
        "pnl_lock_stale", "warning", fpa_txt("pnl_lock_stale", p)
      ))
    }
    fpa_pnl_rewrite_lock(paths, fresh, restored, ids)
  }
  list(pnl = locked, findings = findings)
}

fpa_pnl_rewrite_lock <- function(paths, fresh, periods, ids) {
  if (is.null(paths) || is.null(paths$work) || !length(periods)) return(invisible(0L))
  lock_path <- file.path(paths$work, "standing-lock.csv")
  if (!file.exists(lock_path)) return(invisible(0L))
  lock <- tryCatch(utils::read.csv(lock_path, stringsAsFactors = FALSE), error = function(e) NULL)
  if (is.null(lock) || !all(c("periode", "line_id", "montant") %in% names(lock))) return(invisible(0L))
  n <- 0L
  for (i in seq_len(nrow(lock))) {
    p <- as.character(lock$periode[[i]])
    id <- as.character(lock$line_id[[i]])
    if (!(p %in% periods) || !(id %in% ids) || !(id %in% names(fresh))) next
    j <- match(p, as.character(fresh$periode))
    if (is.na(j)) next
    lock$montant[[i]] <- suppressWarnings(as.numeric(fresh[[id]][[j]]))
    n <- n + 1L
  }
  if (n > 0L) utils::write.csv(lock, lock_path, row.names = FALSE)
  invisible(n)
}

#' Flag a month whose calculated operating result or net result misses every
#' control total in the file. Months with no control total are left alone.
fpa_pnl_source_gate <- function(pnl, mapped, tol = 1) {
  findings <- fpa_findings_empty()
  if (is.null(pnl) || !nrow(pnl) || is.null(mapped)) return(findings)
  controls <- attr(mapped, "fpa_controls")
  if (is.null(controls) || !nrow(controls)) {
    controls <- mapped[mapped$functional_label %in% c("SUBTOTAL", "SECTION"), , drop = FALSE]
  }
  if (is.null(controls) || !nrow(controls)) return(findings)
  ckeys <- fpa_pnl_period_key(controls$period_end)
  for (i in seq_len(nrow(pnl))) {
    p <- as.character(pnl$periode[[i]])
    tgt <- suppressWarnings(as.numeric(controls$montant[ckeys == p]))
    tgt <- tgt[is.finite(tgt)]
    if (!length(tgt)) next
    oi <- suppressWarnings(as.numeric(pnl$OI[[i]]))
    ni <- suppressWarnings(as.numeric(pnl$NI[[i]]))
    fin <- suppressWarnings(as.numeric(pnl$FIN[[i]]))
    excep <- suppressWarnings(as.numeric(pnl$EXCEP[[i]]))
    ni_tgt <- fpa_pnl_result_targets(tgt, fin, excep)
    shown <- format(round(if (is.finite(oi)) oi else NA_real_), big.mark = " ", scientific = FALSE, trim = TRUE)
    if (!fpa_pnl_near(oi, tgt, tol)) {
      findings <- rbind(findings, fpa_finding("pnl_recon_oi", "error", fpa_txt("pnl_recon_oi", p, shown)))
    }
    shown_ni <- format(round(if (is.finite(ni)) ni else NA_real_), big.mark = " ", scientific = FALSE, trim = TRUE)
    if (length(ni_tgt) && !fpa_pnl_near(ni, ni_tgt, tol)) {
      findings <- rbind(findings, fpa_finding("pnl_recon_ni", "error", fpa_txt("pnl_recon_ni", p, shown_ni)))
    }
  }
  findings
}

#' Build monthly P&L from imported mapped actuals (+ optional mechanism overlays).
#' Amounts for expense lines are positive costs; NI = REV + OTHER - costs.
fpa_build_pnl <- function(mapped_pnl, periods = NULL, overlays = NULL, da_extra = NULL) {
  if (is.null(mapped_pnl) || !nrow(mapped_pnl)) {
    return(fpa_pnl_empty())
  }
  mapped_pnl <- fpa_pnl_align_net_sign(mapped_pnl)
  # Determine periods
  pe_dates <- as.Date(mapped_pnl$period_end)
  mapped_pnl$periode <- format(pe_dates, "%Y-%m")
  if (is.null(periods)) {
    periods <- sort(unique(mapped_pnl$periode[!is.na(mapped_pnl$periode)]))
  }
  ids <- fpa_pnl_input_ids()
  out <- data.frame(periode = periods, stringsAsFactors = FALSE)
  for (id in ids) out[[id]] <- 0
  for (p in periods) {
    sl <- mapped_pnl[mapped_pnl$periode == p, , drop = FALSE]
    for (id in ids) {
      out[out$periode == p, id] <- sum(sl$montant[sl$functional_label == id], na.rm = TRUE)
    }
  }
  # Overlays from volumes / assumptions (replace or add)
  if (!is.null(overlays)) {
    for (nm in names(overlays)) {
      if (!(nm %in% names(out))) next
      ov <- overlays[[nm]]
      for (p in intersect(names(ov), periods)) {
        if (!is.na(ov[[p]])) out[out$periode == p, nm] <- ov[[p]]
      }
    }
  }
  # Extra D&A from capex schedule (mechanical)
  if (!is.null(da_extra)) {
    for (p in intersect(names(da_extra), periods)) {
      out[out$periode == p, "D_A"] <- out[out$periode == p, "D_A"] + da_extra[[p]]
    }
  }
  out <- fpa_pnl_derive(out)
  out
}

#' Open months keep the depreciation of the last closed month, plus new capex.
#' A month that already carries at least that total is left as it is.
#' A month that only has the new capex, or nothing, is raised to the run-rate plus capex.
fpa_pnl_apply_da_runrate <- function(pnl, actual_periods, da_extra = NULL, forecast_periods = NULL) {
  if (is.null(pnl) || !nrow(pnl) || !("D_A" %in% names(pnl))) return(pnl)
  actual_periods <- as.character(actual_periods %||% character(0))
  if (!length(actual_periods)) return(pnl)
  last <- max(actual_periods)
  i <- match(last, as.character(pnl$periode))
  if (is.na(i)) return(pnl)
  rate <- suppressWarnings(as.numeric(pnl$D_A[[i]]))
  if (length(rate) != 1L || !is.finite(rate) || abs(rate) < 1) return(pnl)
  open <- as.character(forecast_periods %||% setdiff(as.character(pnl$periode), actual_periods))
  open <- open[nzchar(open)]
  if (!length(open)) return(pnl)
  touched <- FALSE
  for (p in open) {
    j <- match(p, as.character(pnl$periode))
    if (is.na(j)) next
    add <- 0
    if (!is.null(da_extra) && !is.null(da_extra[[p]])) {
      add <- suppressWarnings(as.numeric(da_extra[[p]]))
      if (length(add) != 1L || !is.finite(add)) add <- 0
    }
    target <- rate + add
    cur <- suppressWarnings(as.numeric(pnl$D_A[[j]]))
    if (length(cur) != 1L || !is.finite(cur)) cur <- 0
    if (cur + 1 >= target) next
    pnl$D_A[[j]] <- target
    touched <- TRUE
  }
  if (!touched) return(pnl)
  if (!all(c("REV", "OTHER_OP_INC", "COGS", "PAYROLL", "OPEX_OTHER", "FIN", "EXCEP", "TAX") %in% names(pnl))) {
    return(pnl)
  }
  fpa_pnl_derive(pnl)
}

#' Add calendar depreciation on forecast months, after the seasonal figure is in place.
fpa_pnl_add_calendar_da <- function(pnl, da_extra, forecast_periods) {
  if (is.null(pnl) || !nrow(pnl) || is.null(da_extra) || !length(forecast_periods)) return(pnl)
  touched <- FALSE
  for (p in intersect(names(da_extra), as.character(forecast_periods))) {
    add <- suppressWarnings(as.numeric(da_extra[[p]]))
    if (length(add) != 1L || !is.finite(add) || abs(add) < 1e-9) next
    i <- match(p, as.character(pnl$periode))
    if (is.na(i)) next
    pnl$D_A[[i]] <- suppressWarnings(as.numeric(pnl$D_A[[i]])) + add
    touched <- TRUE
  }
  if (!touched) return(pnl)
  fpa_pnl_derive(pnl)
}

fpa_pnl_empty <- function() {
  ids <- fpa_pnl_input_ids()
  out <- data.frame(periode = character(), stringsAsFactors = FALSE)
  for (id in ids) out[[id]] <- numeric()
  out$GP <- numeric()
  out$EBITDA <- numeric()
  out$OI <- numeric()
  out$NI <- numeric()
  out
}

#' Derived lines: GP, EBITDA, OI, NI.
fpa_pnl_derive <- function(pnl) {
  pnl$GP <- pnl$REV + pnl$OTHER_OP_INC - pnl$COGS
  pnl$EBITDA <- pnl$GP - pnl$PAYROLL - pnl$OPEX_OTHER
  pnl$OI <- pnl$EBITDA - pnl$D_A
  # FIN and EXCEP treated as net expense when positive
  pnl$NI <- pnl$OI - pnl$FIN - pnl$EXCEP - pnl$TAX
  pnl
}

#' Apply tax as taux.impot * max(OI - FIN - EXCEP, 0).
#' A closed month that already has a tax amount keeps it.
#' An open month is always recalculated, so a stored forecast cannot keep a stale tax.
fpa_pnl_apply_tax <- function(pnl, assum_wide, config, forecast_periods = NULL) {
  if (!fpa_mechanism_on(config, "effective_tax_rate")) return(pnl)
  if (is.null(pnl) || !nrow(pnl)) return(pnl)
  open <- as.character(forecast_periods %||% character(0))
  force_open <- !is.null(forecast_periods)
  touched <- FALSE
  for (i in seq_len(nrow(pnl))) {
    p <- as.character(pnl$periode[[i]])
    if (force_open) {
      if (!(p %in% open)) next
    } else if (!is.na(pnl$TAX[[i]]) && abs(as.numeric(pnl$TAX[[i]])) > 1e-9) {
      next
    }
    rate <- tryCatch(
      fpa_assumption_num(assum_wide, p, "taux.impot", default = 0.25),
      error = function(e) 0.25
    )
    base <- max(as.numeric(pnl$OI[[i]]) - as.numeric(pnl$FIN[[i]]) - as.numeric(pnl$EXCEP[[i]]), 0)
    pnl$TAX[[i]] <- base * rate
    touched <- TRUE
  }
  if (!touched) return(pnl)
  fpa_pnl_derive(pnl)
}

#' Apply fixed monthly expense into OPEX_OTHER from charge.fixe.* params.
fpa_pnl_apply_fixed <- function(pnl, assum_wide, config) {
  if (!fpa_mechanism_on(config, "fixed_monthly_expense")) return(pnl)
  if (is.null(assum_wide)) return(pnl)
  fix_cols <- grep("^charge\\.fixe\\.", names(assum_wide), value = TRUE)
  if (!length(fix_cols)) return(pnl)
  for (i in seq_len(nrow(pnl))) {
    p <- pnl$periode[[i]]
    add <- 0
    for (c in fix_cols) {
      add <- add + fpa_assumption_num(assum_wide, p, c, default = 0)
    }
    # If OPEX already has content from import, still add fixed charges as mechanical add-on
    pnl$OPEX_OTHER[[i]] <- pnl$OPEX_OTHER[[i]] + add
  }
  fpa_pnl_derive(pnl)
}

#' Apply variable cost % of REV into COGS when mechanism on and COGS empty.
fpa_pnl_apply_variable <- function(pnl, assum_wide, config) {
  if (!fpa_mechanism_on(config, "variable_cost_pct_or_unit")) return(pnl)
  for (i in seq_len(nrow(pnl))) {
    p <- pnl$periode[[i]]
    if (abs(pnl$COGS[[i]]) > 1e-9) next
    pct <- fpa_assumption_num(assum_wide, p, "cout.variable.pct", default = 0)
    pnl$COGS[[i]] <- pnl$REV[[i]] * pct
  }
  fpa_pnl_derive(pnl)
}

#' Annual totals from monthly P&L for gate 3 reconciliation.
fpa_pnl_annual <- function(pnl) {
  if (!nrow(pnl)) return(NULL)
  pnl$year <- substr(pnl$periode, 1, 4)
  ids <- c(fpa_pnl_input_ids(), "GP", "EBITDA", "OI", "NI")
  agg <- aggregate(pnl[ids], by = list(year = pnl$year), FUN = sum, na.rm = TRUE)
  agg
}

#' Evidence labels for P&L columns.
fpa_pnl_labels <- function(pnl, imported_ids = character()) {
  labs <- character(0)
  for (id in fpa_pnl_input_ids()) {
    if (id %in% imported_ids) labs[[id]] <- FPA_LABEL_IMPORTED
    else labs[[id]] <- FPA_LABEL_MECHANICAL
  }
  labs[["GP"]] <- FPA_LABEL_MECHANICAL
  labs[["EBITDA"]] <- FPA_LABEL_MECHANICAL
  labs[["OI"]] <- FPA_LABEL_MECHANICAL
  labs[["NI"]] <- FPA_LABEL_MECHANICAL
  labs[["TAX"]] <- if ("TAX" %in% imported_ids) FPA_LABEL_IMPORTED else FPA_LABEL_ASSUMPTION
  labs
}
