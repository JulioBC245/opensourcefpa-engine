# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-run.R — Orchestrator: config → validate → P&L → WC → cash → BS → write
# LAST CHANGE: 2026-12-31 — session books cache; Shiny sourceUTF8 has no ofile

# Path of this file when it was sourced. Used to hash the engine code that is actually running.
# Shiny autoloads R/ with sourceUTF8(), which eval()s the file and leaves ofile empty.
.fpa_engine_run_file <- local({
  found <- ""
  n <- sys.nframe()
  if (n >= 1L) {
    for (i in n:1L) {
      of <- sys.frame(i)$ofile
      if (!is.null(of) && length(of) == 1L && nzchar(as.character(of))) {
        found <- as.character(of)
        break
      }
    }
  }
  if (!nzchar(found) && n >= 1L) {
    for (i in n:1L) {
      fr <- sys.frame(i)
      cand <- ""
      if (exists("file_norm", envir = fr, inherits = FALSE)) {
        cand <- as.character(fr$file_norm)[[1]]
      }
      if ((!nzchar(cand)) && exists("file", envir = fr, inherits = FALSE)) {
        cand <- as.character(fr$file)[[1]]
      }
      if (nzchar(cand) && grepl("fpa-run\\.[Rr]$", cand) && file.exists(cand)) {
        found <- cand
        break
      }
    }
  }
  if (!nzchar(found)) return("")
  normalizePath(found, winslash = "/", mustWork = FALSE)
})

#' Run the L1/L2 engine.
#' @param config_path Path to fpa-config.json
#' @param write If TRUE, write work/*.csv
#' @param stop_on_error If TRUE, stop when validation has errors
#' @return Named list with pnl, bs, cash, findings, etc.
fpa_run_compute <- function(config_path, write = TRUE, stop_on_error = TRUE,
                    horizon_months = NULL, assumption_override = NULL,
                    line_scale = NULL) {
  config <- fpa_load_config(config_path)
  paths <- fpa_paths(config)
  config <- fpa_apply_local_overlay(config, paths)
  cfg_files <- fpa_run_config_files(config_path, paths, config)
  assum_file <- tryCatch(fpa_resolve_path(config, "assumptions", paths), error = function(e) NA_character_)
  fpa_run_memo("reconcile", c(cfg_files, assum_file), function() {
    fpa_assumptions_reconcile(config, paths, config_path)
  })
  config <- fpa_load_config(config_path)
  paths <- fpa_paths(config)
  config <- fpa_apply_local_overlay(config, paths)
  fpa_scale_prepare(config, paths)

  # Reconcile can rewrite the assumptions CSV and fpa-config.json. Stamp after that
  # write, and before the run reads the financial inputs.
  dir.create(paths$work, showWarnings = FALSE, recursive = TRUE)
  dir.create(paths$reports, showWarnings = FALSE, recursive = TRUE)
  cache_on <- fpa_startup_cache_ready()
  startup_fp <- if (isTRUE(cache_on)) {
    fpa_startup_fingerprint(
      config_path, config, paths, horizon_months, assumption_override, line_scale,
      stop_on_error = stop_on_error
    )
  } else {
    ""
  }
  ext_before <- if (isTRUE(cache_on)) {
    fpa_startup_fingerprint(
      config_path, config, paths, horizon_months, assumption_override, line_scale,
      stop_on_error = stop_on_error, include_self_written = FALSE
    )
  } else {
    ""
  }
  cached <- if (isTRUE(cache_on)) {
    fpa_startup_cache_lookup(
      startup_fp, config_path, config, paths, horizon_months, assumption_override,
      line_scale, stop_on_error
    )
  } else {
    NULL
  }
  if (is.list(cached) && !is.null(cached$pnl)) {
    # Check the match before writing, because the write itself restamps the books.
    state_ok <- fpa_startup_cache_state_matches(
      cached, config_path, config, paths, horizon_months, assumption_override,
      line_scale, stop_on_error
    )
    if (isTRUE(state_ok)) {
      # A hit must not skip the caller's stop_on_error rule.
      if (isTRUE(stop_on_error) && fpa_has_errors(cached$findings)) {
        stop(fpa_format_findings(cached$findings), call. = FALSE)
      }
      if (isTRUE(write)) {
        dir.create(paths$work, showWarnings = FALSE, recursive = TRUE)
        dir.create(paths$reports, showWarnings = FALSE, recursive = TRUE)
        fpa_write_outputs(cached, cached$paths %||% paths)
        tryCatch(fpa_provenance_write(cached$config %||% config, cached$paths %||% paths, config_path), error = function(e) NULL)
        fpa_startup_cache_refresh_warm(
          config_path, config, paths, horizon_months, assumption_override, line_scale,
          stop_on_error, cached
        )
      }
      return(cached)
    }
    # Mismatch: do not rewrite the pointer and do not return the stale bundle.
    if (isTRUE(cache_on)) {
      startup_fp <- fpa_startup_fingerprint(
        config_path, config, paths, horizon_months, assumption_override, line_scale,
        stop_on_error = stop_on_error
      )
      ext_before <- fpa_startup_fingerprint(
        config_path, config, paths, horizon_months, assumption_override, line_scale,
        stop_on_error = stop_on_error, include_self_written = FALSE
      )
    }
  }

  # Ensure work dirs
  dir.create(paths$work, showWarnings = FALSE, recursive = TRUE)
  dir.create(paths$reports, showWarnings = FALSE, recursive = TRUE)

  fin_roles <- c("pnl_actuals", "opening_bs", "budget", "pnl_monthly")
  fin_files <- vapply(fin_roles, function(r) {
    if (is.null(config$paths[[r]]) || !nzchar(as.character(config$paths[[r]]))) return(NA_character_)
    tryCatch(as.character(fpa_resolve_path(config, r, paths)), error = function(e) NA_character_)
  }, character(1))
  reads <- fpa_run_memo("financial", c(cfg_files, fin_files), function() {
    fpa_read_all_financial(config, paths)
  })
  blocked <- fpa_sheet_block(reads)
  if (!is.null(blocked)) stop(blocked, call. = FALSE)
  opening_vec <- NULL
  if (!is.null(reads$opening_bs) && isTRUE(reads$opening_bs$ok)) {
    opening_vec <- fpa_mapped_to_bs_vec(reads$opening_bs$mapped)
  }
  findings <- fpa_validate(config, reads, opening_vec)
  findings <- rbind(findings, fpa_scale_conflict_findings(config, paths))

  if (stop_on_error && fpa_has_errors(findings)) {
    msg <- fpa_format_findings(findings)
    stop(msg, call. = FALSE)
  }

  # Assumptions / decisions / volumes
  assum_file <- tryCatch(fpa_resolve_path(config, "assumptions", paths), error = function(e) NA_character_)
  assum <- fpa_run_memo("assumptions", c(cfg_files, assum_file), function() {
    fpa_read_assumptions(config, paths)
  })
  assum <- fpa_apply_assumption_override(assum, assumption_override)
  dec <- fpa_read_decisions(config, paths)
  vol <- fpa_read_volumes(config, paths)
  drivers <- fpa_read_drivers(config, paths)

  monthly_ok <- !is.null(reads$pnl_monthly) && isTRUE(reads$pnl_monthly$ok) &&
    !is.null(reads$pnl_monthly$mapped) && nrow(reads$pnl_monthly$mapped) > 0
  mapped <- if (monthly_ok) {
    reads$pnl_monthly$mapped
  } else if (!is.null(reads$pnl_actuals) && isTRUE(reads$pnl_actuals$ok)) {
    reads$pnl_actuals$mapped
  } else {
    NULL
  }

  budget_monthly <- fpa_budget_monthly(reads, config)

  grain <- if (monthly_ok) {
    "month"
  } else if (!is.null(reads$pnl_actuals)) {
    reads$pnl_actuals$grain
  } else {
    "unknown"
  }
  if (identical(grain, "year")) {
    # Annual path: build annual P&L only, no monthly BS roll from annual
    pnl <- fpa_build_pnl(mapped)
    findings <- rbind(findings, fpa_pnl_source_gate(pnl, mapped))
    if (stop_on_error && fpa_has_errors(findings)) {
      stop(fpa_format_findings(findings), call. = FALSE)
    }
    # Treat period_end years as periode YYYY
    if (nrow(pnl)) {
      # already YYYY-MM from Dec 31
    }
    result <- list(
      config = config,
      paths = paths,
      findings = findings,
      grain = grain,
      pnl = pnl,
      bs = NULL,
      cash = NULL,
      opening = opening_vec,
      reads = reads,
      budget_monthly = budget_monthly,
      drivers = drivers
    )
    if (write) fpa_write_outputs(result, paths)
    return(result)
  }

  periods <- NULL
  if (!is.null(mapped) && nrow(mapped)) {
    trimmed <- fpa_drop_empty_tail(mapped)
    mapped <- trimmed$mapped
    periods <- sort(unique(format(as.Date(mapped$period_end), "%Y-%m")))
  }
  actual_periods <- periods
  # A file that ends on the last close has no empty tail. The radio still applies.
  horizon_n <- if (is.null(periods)) 0L else fpa_horizon_resolve(config, periods, horizon_months)
  if (horizon_n > 0L) periods <- fpa_extend_periods(periods, horizon_n)
  forecast_periods <- setdiff(periods %||% character(0), actual_periods %||% character(0))
  closed_through <- if (length(actual_periods)) max(as.character(actual_periods)) else ""
  drivers <- fpa_drivers_apply_clock(drivers, closed_through, forecast_periods)
  filled_months <- unique(unlist(lapply(drivers$groups, function(g) g$filled %||% character(0)), use.names = FALSE))
  if (length(filled_months)) {
    findings <- rbind(findings, fpa_finding(
      "driver_living_filled", "info",
      fpa_txt("drv_living_filled", paste(sort(filled_months), collapse = ", "))
    ))
  }
  dec_dated <- fpa_decisions_dated(dec$data, periods %||% character(0))
  dec$ledger <- fpa_decisions_ledger(dec$data, periods %||% character(0))
  dec$data <- fpa_decisions_open(dec$data, actual_periods)
  first_open <- if (length(forecast_periods)) min(forecast_periods) else NULL

  da_extra <- fpa_da_from_capex(dec_dated, periods %||% character(0), not_before = first_open)
  revenue_identity <- fpa_revenue_identity_build(vol, mapped, actual_periods, config, paths)
  overlays <- list()
  if (isTRUE(vol$ok) && !is.null(vol$revenue) && length(vol$revenue)) {
    overlays$REV <- vol$revenue
  }
  if (isTRUE(vol$ok) && !is.null(vol$payroll) && length(vol$payroll)) {
    overlays$PAYROLL <- vol$payroll
  }
  if (length(actual_periods)) {
    for (nm in names(overlays)) {
      keep <- intersect(names(overlays[[nm]]), actual_periods)
      if (length(keep)) overlays[[nm]][keep] <- NA_real_
    }
  }

  pnl <- fpa_build_pnl(mapped, periods = periods, overlays = overlays)
  fresh <- pnl
  pnl <- fpa_apply_standing_lock(pnl, paths)
  kept <- fpa_pnl_prefer_source(fresh, pnl, mapped, paths)
  pnl <- kept$pnl
  findings <- rbind(findings, kept$findings, fpa_pnl_source_gate(pnl, mapped))
  if (stop_on_error && fpa_has_errors(findings)) {
    stop(fpa_format_findings(findings), call. = FALSE)
  }
  if (isTRUE(assum$ok)) {
    pnl <- fpa_pnl_apply_fixed(pnl, assum$wide, config)
    pnl <- fpa_pnl_apply_variable(pnl, assum$wide, config)
    pnl <- fpa_pnl_apply_tax(pnl, assum$wide, config)
  }
  pnl <- fpa_pnl_apply_growth(pnl, assum$wide, config, forecast_periods)
  pnl <- fpa_pnl_apply_forecast_assumptions(pnl, assum$wide, forecast_periods)
  seasonal_ids <- c("D_A", "FIN")
  for (row in config$budget_phasing$rows %||% list()) {
    if (identical(as.character(row$method %||% ""), "seasonal_index")) {
      seasonal_ids <- c(seasonal_ids, as.character(row$line_id %||% ""))
    }
  }
  pnl <- fpa_pnl_apply_seasonal_forecast(pnl, forecast_periods, unique(seasonal_ids[nzchar(seasonal_ids)]))
  history_pnl <- fpa_history_pnl(config, paths)
  pnl <- fpa_pnl_apply_seasonal_level(
    pnl, history_pnl, forecast_periods, actual_periods,
    c("REV", "OTHER_OP_INC", "COGS", "PAYROLL", "OPEX_OTHER", "D_A", "FIN", "EXCEP")
  )
  driver_rows <- fpa_line_driver_rows(config)
  line_history <- if (nrow(driver_rows)) fpa_line_history(config, paths) else NULL
  line_volume <- fpa_living_fill_vector(
    fpa_volume_by_month(vol$data), closed_through, forecast_periods
  )
  hist_rev <- if (!is.null(history_pnl) && nrow(history_pnl)) {
    setNames(as.numeric(history_pnl$REV), history_pnl$periode)
  } else {
    setNames(numeric(0), character(0))
  }
  line_fit <- fpa_line_driver_fit(
    driver_rows, line_history, line_volume, hist_rev,
    before = if (length(forecast_periods)) min(forecast_periods) else NULL
  )
  # A month with no volume row is a repeat of the statement. Do not refit its costs
  # from a night count copied forward, or the repeat no longer matches the month.
  volume_months <- character()
  if (isTRUE(vol$ok) && !is.null(vol$data) && nrow(vol$data) && "periode" %in% names(vol$data)) {
    volume_months <- unique(as.character(vol$data$periode))
  }
  driven_periods <- if (length(volume_months)) {
    intersect(as.character(forecast_periods), volume_months)
  } else {
    forecast_periods
  }
  pnl <- fpa_pnl_apply_line_drivers(pnl, line_fit, line_history, line_volume, driven_periods)
  pnl <- fpa_pnl_add_calendar_da(pnl, da_extra, forecast_periods)
  pnl <- fpa_pnl_fill_seasonal_gap(
    pnl,
    fpa_volumes_season_table(config, paths, if (is.list(vol)) vol$data else NULL),
    forecast_periods, actual_periods
  )
  if (isTRUE(assum$ok)) {
    pnl <- fpa_pnl_apply_variable(pnl, assum$wide, config)
    pnl <- fpa_pnl_apply_tax(pnl, assum$wide, config)
  }
  pnl <- fpa_pnl_restore_stored_forecast(pnl, paths, actual_periods)
  pnl <- fpa_pnl_apply_da_runrate(pnl, actual_periods, da_extra, forecast_periods)
  pnl <- fpa_pnl_apply_kept_series(
    pnl, config, config_path, actual_periods, forecast_periods,
    grades_path = file.path(paths$work, "drivers", "driver-grades.csv"),
    aligned_path = file.path(paths$work, "drivers", "aligned-series.csv"),
    volumes = if (is.list(vol)) vol$data else NULL
  )
  if (isTRUE(assum$ok)) {
    pnl <- fpa_pnl_apply_tax(pnl, assum$wide, config, forecast_periods)
  }
  imported_ids <- if (!is.null(mapped) && nrow(mapped)) unique(mapped$functional_label) else character(0)
  explained <- c(seasonal_ids, "EXCEP")
  if (fpa_mechanism_on(config, "effective_tax_rate")) explained <- c(explained, "TAX")
  if (fpa_mechanism_on(config, "variable_cost_pct_or_unit")) explained <- c(explained, "COGS")
  if (fpa_mechanism_on(config, "capacity_x_util_x_rate") || fpa_mechanism_on(config, "qty_x_price") ||
      fpa_mechanism_on(config, "revenue_growth_pct")) explained <- c(explained, "REV")
  if (fpa_mechanism_on(config, "headcount_x_cost")) explained <- c(explained, "PAYROLL")
  if (fpa_mechanism_on(config, "fixed_monthly_expense")) explained <- c(explained, "OPEX_OTHER")
  if (fpa_mechanism_on(config, "capex_schedule")) explained <- c(explained, "D_A")
  refusals <- fpa_forecast_refusals(pnl, actual_periods, imported_ids, unique(explained))
  if (length(refusals)) {
    for (msg in refusals) {
      findings <- rbind(findings, fpa_finding("forecast_refused", "error", msg))
    }
    if (stop_on_error) stop(fpa_format_findings(findings), call. = FALSE)
  }
  pnl <- fpa_apply_line_scale(pnl, line_scale, forecast_periods)

  periods <- pnl$periode
  # Manual menu ledger: convention path, never a config key. Applied after WC
  # so a nouveau cash item is not delayed by DSO. Timing holds AR/AP.
  man <- fpa_manual_read(config)
  man$applied <- fpa_manual_applied(config)
  man$ledger <- fpa_manual_ledger(man$data, periods %||% character(0), actual_periods %||% character(0))
  man_used <- fpa_manual_used(man$data, periods %||% character(0), actual_periods %||% character(0))
  if (!isTRUE(man$applied)) {
    man_used <- fpa_manual_empty()
    if (nrow(man$ledger)) {
      hit <- as.character(man$ledger$state) == "used"
      man$ledger$state[hit] <- "excluded"
      man$ledger$reason[hit] <- "hors calcul"
    }
  }
  for (i in seq_len(nrow(man$ledger))) {
    if (!identical(as.character(man$ledger$state[[i]]), "excluded")) next
    reason <- as.character(man$ledger$reason[[i]] %||% "")
    if (identical(reason, "retire") || identical(reason, "meme mois (aucun effet)") || identical(reason, "hors calcul")) next
    findings <- rbind(findings, fpa_finding(
      "manual_excluded", "warning",
      paste0(
        "Saisie ", as.character(man$ledger$id[[i]]), " exclue: ", reason,
        if (nzchar(as.character(man$ledger$libelle[[i]] %||% ""))) {
          paste0(" (", man$ledger$libelle[[i]], ")")
        } else {
          ""
        }
      )
    ))
  }

  wc <- fpa_build_wc(pnl, assum$wide, config, opening = opening_vec)
  pnl <- fpa_manual_apply_nouveau(pnl, man_used, assum$wide, config)
  manual_keys <- fpa_manual_touched_keys(man_used)
  wc <- fpa_manual_apply_decalage(wc, man_used, periods)
  wc_total <- fpa_wc_cash_impact(wc, periods, opening = opening_vec)
  release <- fpa_wc_opening_release(wc, periods, opening_vec)
  wc_impact <- wc_total - release
  for (msg in fpa_wc_opening_flags(wc, periods, opening_vec, assum$wide)) {
    findings <- rbind(findings, fpa_finding("wc_opening", "warning", msg))
  }
  capex <- fpa_capex_by_month(dec_dated, periods)
  debt <- fpa_debt_cash_by_month(dec_dated, periods)
  opening_cash <- fpa_open_num(opening_vec, "CASH")
  cash <- fpa_build_cash_bridge(pnl, wc_impact, capex, debt$net, opening_cash, opening_release = release)
  bs <- fpa_build_bs(pnl, wc, cash, capex, debt, opening_vec %||% list())

  ident <- fpa_assert_identity(bs)
  if (!ident$ok) {
    findings <- rbind(findings, fpa_finding(
      "identity_break", "error",
      paste0(
        "L'identite A = L + E est rompue (pas de plug). ",
        paste(ident$messages, collapse = " | ")
      )
    ))
    if (stop_on_error) stop(fpa_format_findings(findings), call. = FALSE)
  }

  label_cell <- function(line, periode) {
    derived <- line %in% c("GP", "EBITDA", "OI", "NI")
    if (paste(periode, line, sep = "|") %in% manual_keys) return(FPA_LABEL_MANUAL)
    if (periode %in% actual_periods) {
      if (derived) return(FPA_LABEL_MECHANICAL)
      if (line %in% imported_ids) return(FPA_LABEL_IMPORTED)
      if (identical(line, "TAX") && !("TAX" %in% imported_ids)) return(FPA_LABEL_ASSUMPTION)
      return(FPA_LABEL_MECHANICAL)
    }
    if (derived) return(FPA_LABEL_MECHANICAL)
    if (!is.null(assum$wide) && paste0("prevision.", line) %in% names(assum$wide)) {
      return(FPA_LABEL_ASSUMPTION)
    }
    FPA_LABEL_MECHANICAL
  }
  pnl_long <- fpa_label_statement(pnl, label_cell)

  bs_labs <- setNames(
    rep(FPA_LABEL_MECHANICAL, length(fpa_bs_input_ids())),
    fpa_bs_input_ids()
  )
  for (id in intersect(names(opening_vec %||% list()), fpa_bs_input_ids())) {
    bs_labs[[id]] <- FPA_LABEL_IMPORTED
  }
  # Cash and WC and equity roll are mechanical after open
  bs_labs[["CASH"]] <- FPA_LABEL_MECHANICAL
  bs_labs[["AR"]] <- FPA_LABEL_MECHANICAL
  bs_labs[["AP"]] <- FPA_LABEL_MECHANICAL
  bs_labs[["INV"]] <- FPA_LABEL_MECHANICAL
  bs_labs[["EQUITY"]] <- FPA_LABEL_MECHANICAL
  bs_long <- fpa_label_statement(bs, bs_labs)

  cash_long <- data.frame(
    periode = cash$periode,
    line_id = rep("delta_cash", nrow(cash)),
    montant = cash$delta_cash,
    evidence_label = rep(FPA_LABEL_MECHANICAL, nrow(cash)),
    stringsAsFactors = FALSE
  )

  period_status <- fpa_period_status(pnl$periode, actual_periods)
  variance <- fpa_variance_build(pnl, budget_monthly, vol$data, config, status = period_status)
  findings <- rbind(findings, fpa_variance_findings(variance))
  scenarios <- fpa_scenarios_build(
    pnl, cash, config, actual_periods, assum$wide, budget_monthly
  )
  scenario_ranks <- fpa_scenario_ranks(pnl, config, actual_periods)

  result <- list(
    config = config,
    paths = paths,
    findings = findings,
    grain = grain,
    pnl = pnl,
    pnl_long = pnl_long,
    bs = bs,
    bs_long = bs_long,
    cash = cash,
    cash_long = cash_long,
    wc = wc,
    opening = opening_vec,
    identity = ident,
    reads = reads,
    budget_monthly = budget_monthly,
    variance = variance,
    scenarios = scenarios,
    scenario_ranks = scenario_ranks,
    line_drivers = line_fit,
    period_status = period_status,
    assumptions = assum,
    decisions = dec,
    manual = man,
    drivers = drivers,
    revenue_identity = revenue_identity
  )
  ext_after <- if (isTRUE(cache_on)) {
    fpa_startup_fingerprint(
      config_path, config, paths, horizon_months, assumption_override, line_scale,
      stop_on_error = stop_on_error, include_self_written = FALSE
    )
  } else {
    ""
  }
  inputs_stable <- isTRUE(cache_on) && identical(ext_before, ext_after)
  if (write) {
    fpa_write_outputs(result, paths)
    # If an external input changed during compute, do not stamp provenance to the new files.
    if (!isTRUE(cache_on) || isTRUE(inputs_stable)) {
      tryCatch(fpa_provenance_write(config, paths, config_path), error = function(e) NULL)
    }
  }
  if (isTRUE(cache_on)) {
    result <- fpa_startup_cache_store(
      startup_fp, result, config_path, config, paths,
      horizon_months, assumption_override, line_scale, stop_on_error,
      inputs_stable = inputs_stable
    )
  }
  result
}

fpa_write_outputs <- function(result, paths = result$paths) {
  if (!is.null(result$pnl) && nrow(result$pnl)) {
    utils::write.csv(result$pnl, file.path(paths$work, "pnl-monthly.csv"), row.names = FALSE)
  }
  if (!is.null(result$pnl_long) && nrow(result$pnl_long)) {
    utils::write.csv(result$pnl_long, file.path(paths$work, "pnl-monthly-long.csv"), row.names = FALSE)
  }
  if (!is.null(result$bs) && nrow(result$bs)) {
    utils::write.csv(result$bs, file.path(paths$work, "bs-monthly.csv"), row.names = FALSE)
  }
  if (!is.null(result$bs_long) && nrow(result$bs_long)) {
    utils::write.csv(result$bs_long, file.path(paths$work, "bs-monthly-long.csv"), row.names = FALSE)
  }
  if (!is.null(result$cash) && nrow(result$cash)) {
    utils::write.csv(result$cash, file.path(paths$work, "cash-bridge-monthly.csv"), row.names = FALSE)
  }
  if (!is.null(result$budget_monthly) && nrow(result$budget_monthly)) {
    utils::write.csv(result$budget_monthly, file.path(paths$work, "budget-monthly.csv"), row.names = FALSE)
  }
  if (!is.null(result$variance) && nrow(result$variance)) {
    utils::write.csv(result$variance, file.path(paths$work, "variance-monthly.csv"), row.names = FALSE)
  }
  if (!is.null(result$scenarios) && nrow(result$scenarios)) {
    utils::write.csv(result$scenarios, file.path(paths$work, "scenarios-monthly.csv"), row.names = FALSE)
  }
  if (!is.null(result$scenario_ranks) && nrow(result$scenario_ranks)) {
    utils::write.csv(result$scenario_ranks, file.path(paths$work, "scenario-ranks.csv"), row.names = FALSE)
  }
  if (!is.null(result$line_drivers) && nrow(result$line_drivers)) {
    utils::write.csv(result$line_drivers, file.path(paths$work, "line-drivers.csv"), row.names = FALSE)
  }
  if (!is.null(result$period_status) && nrow(result$period_status)) {
    utils::write.csv(result$period_status, file.path(paths$work, "period-status.csv"), row.names = FALSE)
  }
  if (!is.null(result$findings) && nrow(result$findings)) {
    utils::write.csv(result$findings, file.path(paths$reports, "findings.csv"), row.names = FALSE)
  }
  if (!is.null(result$revenue_identity) && nzchar(as.character(result$revenue_identity$chosen %||% ""))) {
    jsonlite::write_json(
      result$revenue_identity,
      file.path(paths$work, "revenue-identity.json"),
      auto_unbox = TRUE, pretty = TRUE, digits = 8, null = "null"
    )
  }
  invisible(TRUE)
}

#' Stable cache key for one engine call inside an Impact search.
fpa_run_budget_key <- function(config_path, assumption_override, line_scale, horizon_months) {
  flat <- function(x) {
    if (is.null(x) || !length(x)) return("")
    vals <- vapply(x, function(v) paste(as.character(v), collapse = ","), character(1))
    paste(names(x), vals, sep = "=", collapse = ";")
  }
  paste(
    as.character(config_path[[1]]),
    as.character(horizon_months %||% ""),
    flat(assumption_override),
    flat(line_scale),
    sep = "|"
  )
}

#' Inside an Impact search, reuse a file read while the files behind it are unchanged.
#' The key is the tag plus each file's path, size and modification time, so an edit
#' or a write during the search reads again. Outside a search this just computes.
fpa_run_memo <- function(tag, files, compute) {
  budget <- getOption("fpa.run_budget")
  if (!is.environment(budget) || isFALSE(getOption("fpa.run_memo", TRUE))) return(compute())
  if (!is.environment(budget$io)) budget$io <- new.env(parent = emptyenv())
  files <- as.character(files)
  files <- files[!is.na(files) & nzchar(files)]
  info <- suppressWarnings(file.info(files, extra_cols = FALSE))
  key <- paste(
    tag,
    paste(files, info$size, format(as.numeric(info$mtime), digits = 15), sep = "@", collapse = ";"),
    sep = "|"
  )
  if (exists(key, envir = budget$io, inherits = FALSE)) return(budget$io[[key]])
  val <- compute()
  assign(key, val, envir = budget$io)
  val
}

#' Files that shape the loaded configuration: the config and the overlay the engine reads.
#' The overlay lives next to fpa-config.json (or under _FPA/), not in the engine config/ folder.
fpa_run_config_files <- function(config_path, paths, config = NULL) {
  files <- as.character(config_path %||% "")
  if (is.null(config) && nzchar(files[[1]]) && file.exists(files[[1]])) {
    config <- tryCatch(fpa_load_config(files[[1]]), error = function(e) NULL)
  }
  if (is.list(config) && exists("fpa_local_overlay_path", mode = "function")) {
    files <- c(files, fpa_local_overlay_path(config))
  }
  base <- ""
  if (is.list(config) && nzchar(as.character(config$`.config_path` %||% ""))) {
    base <- dirname(config$`.config_path`)
  } else if (nzchar(as.character(config_path %||% ""))) {
    base <- dirname(config_path)
  }
  if (nzchar(base)) {
    files <- c(
      files,
      file.path(base, "fpa-config.local.json"),
      file.path(base, "_FPA", "fpa-config.local.json")
    )
  }
  unique(files[nzchar(files)])
}

#' Folder that holds the app.R and R/*.R of the code actually running.
#' FPA_HOME and fpa_detect_root() can point at the data project, so they are not used.
fpa_engine_code_root <- function() {
  looks_like_engine <- function(r) {
    r <- as.character(r %||% "")
    if (!nzchar(r) || !dir.exists(r)) return(FALSE)
    file.exists(file.path(r, "app.R")) && dir.exists(file.path(r, "R")) &&
      (file.exists(file.path(r, "R", "fpa-run.R")) || file.exists(file.path(r, "fpa-engine.R")))
  }
  run_file <- as.character(.fpa_engine_run_file %||% "")
  if (nzchar(run_file) && file.exists(run_file)) {
    parent <- dirname(run_file)
    r <- if (identical(tolower(basename(parent)), "r")) dirname(parent) else parent
    if (looks_like_engine(r)) return(normalizePath(r, winslash = "/", mustWork = FALSE))
  }
  # DEFAULT: Shiny runApp can load the modules without leaving ofile on fpa-run.R.
  # Fall back to the option set by app.R, then to app_root when that name is visible.
  # The working directory is not used, so a missing engine cannot pick up another
  # complete engine that happens to be the cwd.
  opt <- as.character(getOption("fpa.engine_code_root", "") %||% "")
  if (looks_like_engine(opt)) return(normalizePath(opt, winslash = "/", mustWork = FALSE))
  if (exists("app_root", inherits = TRUE)) {
    cand <- as.character(get("app_root", inherits = TRUE) %||% "")
    if (looks_like_engine(cand)) return(normalizePath(cand, winslash = "/", mustWork = FALSE))
  }
  ""
}

#' Startup caching needs the running engine's app.R and R folder.
fpa_startup_cache_ready <- function() {
  root <- fpa_engine_code_root()
  if (!nzchar(root)) return(FALSE)
  file.exists(file.path(root, "app.R")) && dir.exists(file.path(root, "R"))
}

#' Content hash of app.R and every R/*.R file, sorted by path.
fpa_engine_code_hash <- function(root = fpa_engine_code_root()) {
  root <- as.character(root %||% "")
  if (!nzchar(root)) return("")
  app <- file.path(root, "app.R")
  rdir <- file.path(root, "R")
  if (!file.exists(app) || !dir.exists(rdir)) return("")
  rfiles <- list.files(rdir, pattern = "\\.[Rr]$", full.names = TRUE, recursive = FALSE)
  files <- unique(c(app, rfiles))
  files <- files[nzchar(files)]
  files <- files[order(tolower(gsub("\\\\", "/", files)))]
  if (!length(files)) return("")
  stamps <- vapply(files, function(fp) {
    key <- gsub("\\\\", "/", fp)
    if (!file.exists(fp)) return(paste0(key, "|missing"))
    paste0(key, "|", unname(tools::md5sum(fp)))
  }, character(1))
  raw <- paste(stamps, collapse = "\n")
  tmp <- tempfile("fpa-engine-hash-")
  writeLines(enc2utf8(raw), tmp, useBytes = TRUE)
  on.exit(unlink(tmp), add = TRUE)
  unname(tools::md5sum(tmp))
}

#' Every path fpa_run() reads. Absent files stay in the list so adding one misses the cache.
fpa_startup_input_files <- function(config_path, config, paths) {
  files <- fpa_run_config_files(config_path, paths, config)
  add <- function(path) {
    path <- as.character(path %||% "")
    if (length(path) != 1L || is.na(path) || !nzchar(path)) return(invisible(NULL))
    # working_root_hint resolves to a folder. A directory mtime is not an input.
    if (isTRUE(suppressWarnings(file.info(path)$isdir))) return(invisible(NULL))
    files <<- c(files, path)
    invisible(NULL)
  }
  # Nested assignment must stay inside this function, not leak to .GlobalEnv.
  environment(add) <- environment()
  if (!is.null(config$paths)) {
    for (nm in names(config$paths)) {
      raw <- as.character(config$paths[[nm]] %||% "")
      if (!nzchar(raw)) next
      resolved <- tryCatch(as.character(fpa_resolve_path(config, nm, paths)), error = function(e) raw)
      add(resolved)
    }
  }
  extras <- if (is.list(config)) config$extra_files else NULL
  if (is.data.frame(extras)) extras <- split(extras, seq_len(nrow(extras)))
  for (ex in extras %||% list()) {
    if (!is.list(ex)) next
    add(ex$path)
  }
  if (exists("fpa_assumptions_csv_path", mode = "function")) {
    add(tryCatch(fpa_assumptions_csv_path(config, paths), error = function(e) ""))
  }
  if (exists("fpa_manual_path", mode = "function")) {
    add(tryCatch(fpa_manual_path(config), error = function(e) ""))
  }
  if (exists("fpa_manual_apply_path", mode = "function")) {
    add(tryCatch(fpa_manual_apply_path(config), error = function(e) ""))
  }
  if (exists("fpa_volumes_declared_path", mode = "function")) {
    add(tryCatch(fpa_volumes_declared_path(config, paths), error = function(e) ""))
  }
  work <- as.character(paths$work %||% "")
  if (nzchar(work)) {
    add(file.path(work, "standing-lock.csv"))
    add(file.path(work, "pnl-monthly.csv"))
    add(file.path(work, "drivers", "driver-grades.csv"))
    add(file.path(work, "drivers", "aligned-series.csv"))
  }
  cfg_base <- dirname(as.character(config_path %||% ""))
  if (nzchar(cfg_base)) {
    add(file.path(cfg_base, "config", "driver-confirmations.json"))
  }
  dirs <- unique(c(
    as.character(paths$input %||% ""),
    file.path(as.character(paths$working %||% ""), "drivers"),
    file.path(as.character(paths$working %||% ""), "config"),
    file.path(as.character(paths$working %||% ""), "input"),
    work,
    if (nzchar(work)) file.path(work, "drivers") else ""
  ))
  for (d in dirs) {
    if (nzchar(d) && dir.exists(d)) {
      listed <- list.files(d, recursive = TRUE, full.names = TRUE, all.files = FALSE)
      listed <- listed[!fpa_startup_pure_output(listed, paths)]
      if (length(listed)) {
        is_dir <- vapply(listed, function(fp) isTRUE(file.info(fp)$isdir), logical(1))
        listed <- listed[!is_dir]
      }
      files <- c(files, listed)
    }
  }
  unique(files[nzchar(files)])
}

#' Normalize a path for exact cache-key comparison. Never match on a bare file name.
fpa_startup_path_key <- function(path) {
  path <- as.character(path %||% "")
  if (!length(path)) return(character(0))
  vapply(path, function(fp) {
    if (length(fp) != 1L || is.na(fp) || !nzchar(fp)) return("")
    n <- tryCatch(
      normalizePath(fp, winslash = "/", mustWork = FALSE),
      error = function(e) gsub("\\\\", "/", fp)
    )
    if (.Platform$OS.type == "windows") tolower(n) else n
  }, character(1), USE.NAMES = FALSE)
}

#' Exact write-only outputs under this project's work, reports and exports folders.
fpa_startup_pure_output_paths <- function(paths) {
  work <- as.character(paths$work %||% "")
  reports <- as.character(paths$reports %||% "")
  out <- character(0)
  if (nzchar(work)) {
    out <- c(out, file.path(work, c(
      "pnl-monthly-long.csv",
      "bs-monthly.csv",
      "bs-monthly-long.csv",
      "cash-bridge-monthly.csv",
      "budget-monthly.csv",
      "variance-monthly.csv",
      "scenarios-monthly.csv",
      "scenario-ranks.csv",
      "line-drivers.csv",
      "period-status.csv",
      "revenue-identity.json",
      "provenance.json",
      "sensitivity.csv"
    )))
    if (dir.exists(work)) {
      joined <- list.files(work, pattern = "^driver-.+\\.csv$", full.names = TRUE, recursive = FALSE)
      if (length(joined)) out <- c(out, joined)
    }
  }
  if (nzchar(reports)) out <- c(out, file.path(reports, "findings.csv"))
  unique(out[nzchar(out)])
}

#' Files fpa_run writes and never reads. They must not sit in the cache key.
#' Match the exact resolved path under work, reports or exports, never a bare name.
fpa_startup_pure_output <- function(path, paths = NULL) {
  path <- as.character(path %||% "")
  if (!length(path)) return(logical(0))
  if (is.null(paths)) return(rep(FALSE, length(path)))
  keys <- fpa_startup_path_key(path)
  pure <- fpa_startup_path_key(fpa_startup_pure_output_paths(paths))
  work_key <- fpa_startup_path_key(as.character(paths$work %||% ""))
  vapply(seq_along(path), function(i) {
    key <- keys[[i]]
    if (!nzchar(key)) return(FALSE)
    if (key %in% pure) return(TRUE)
    if (!nzchar(work_key)) return(FALSE)
    parent <- fpa_startup_path_key(dirname(path[[i]]))
    bn <- tolower(basename(path[[i]]))
    identical(parent, work_key) && grepl("^driver-.+\\.csv$", bn)
  }, logical(1))
}

#' Work files fpa_run both reads and may rewrite.
fpa_startup_self_written_inputs <- function(paths) {
  work <- as.character(paths$work %||% "")
  if (!nzchar(work)) return(character(0))
  c(
    file.path(work, "pnl-monthly.csv"),
    file.path(work, "standing-lock.csv")
  )
}

fpa_startup_self_stamps <- function(paths) {
  files <- fpa_startup_self_written_inputs(paths)
  if (!length(files)) return(character(0))
  stats <- vapply(files, fpa_file_stamp, character(1))
  names(stats) <- vapply(files, function(fp) tolower(basename(fp)), character(1))
  stats
}

fpa_file_stamp <- function(path) {
  path <- as.character(path %||% "")
  if (!nzchar(path) || !file.exists(path)) return(paste0(path, "|missing"))
  info <- suppressWarnings(file.info(path, extra_cols = FALSE))
  paste(
    normalizePath(path, winslash = "/", mustWork = FALSE),
    sprintf("%.0f", info$size[[1]]),
    sprintf("%.0f", as.numeric(info$mtime[[1]]) * 1000),
    sep = "|"
  )
}

#' Stamp of engine code, config, overlay, declared sources, work inputs and run arguments.
#' A change of engine bytes, path, size, mtime, overlay, lock, stored books, or stop_on_error
#' produces a new key. Missing files are stamped explicitly.
fpa_startup_fingerprint <- function(config_path, config, paths,
                                    horizon_months = NULL,
                                    assumption_override = NULL,
                                    line_scale = NULL,
                                    stop_on_error = TRUE,
                                    include_self_written = TRUE) {
  files <- fpa_startup_input_files(config_path, config, paths)
  if (!isTRUE(include_self_written)) {
    self <- fpa_startup_path_key(fpa_startup_self_written_inputs(paths))
    files <- files[!fpa_startup_path_key(files) %in% self]
  }
  stamps <- if (length(files)) vapply(files, fpa_file_stamp, character(1)) else character()
  flat <- function(x) {
    if (is.null(x) || !length(x)) return("")
    paste(names(x), vapply(x, function(v) paste(as.character(v), collapse = ","), character(1)), sep = "=", collapse = ";")
  }
  paste(
    "startup-4",
    fpa_engine_code_hash(),
    format(Sys.Date()),
    as.character(horizon_months %||% ""),
    as.character(isTRUE(stop_on_error)),
    flat(assumption_override),
    flat(line_scale),
    paste(sort(stamps), collapse = ";"),
    sep = "||"
  )
}

#' Short cache id. The full stamp can exceed R's 10000-byte environment name limit.
fpa_startup_cache_id <- function(fingerprint) {
  fingerprint <- as.character(fingerprint %||% "")
  if (!nzchar(fingerprint)) return("")
  if (exists("fpa_md5_text", mode = "function")) return(fpa_md5_text(fingerprint))
  tmp <- tempfile("fpa-startup-key-")
  writeLines(enc2utf8(fingerprint), tmp, useBytes = TRUE)
  on.exit(unlink(tmp), add = TRUE)
  unname(tools::md5sum(tmp))
}

fpa_startup_cache_get <- function(fingerprint) {
  if (!fpa_startup_cache_ready()) return(NULL)
  if (!nzchar(fingerprint %||% "") || !fpa_excel_cache_on()) return(NULL)
  fpa_excel_cache_get(paste("startup", fpa_startup_cache_id(fingerprint), sep = "|"))
}

fpa_startup_cache_put <- function(fingerprint, value) {
  if (!fpa_startup_cache_ready()) return(invisible(value))
  if (!nzchar(fingerprint %||% "") || !fpa_excel_cache_on()) return(invisible(value))
  fpa_excel_cache_put(paste("startup", fpa_startup_cache_id(fingerprint), sep = "|"), value)
  invisible(value)
}

#' Session books use the startup fingerprint, except the saisies flag is stamped by content.
#' A same-value rewrite of saisies-appliquees.txt must not miss the session cache.
#' DEFAULT: this branch is cut from origin/main, so it cannot rely on the item 1 write skip.
fpa_session_ready_fingerprint <- function(config_path) {
  config_path <- as.character(config_path %||% "")
  if (!nzchar(config_path) || !file.exists(config_path)) return("")
  config <- tryCatch(fpa_load_config(config_path), error = function(e) NULL)
  if (is.null(config)) return("")
  paths <- fpa_paths(config)
  config <- fpa_apply_local_overlay(config, paths)
  fp <- fpa_startup_fingerprint(config_path, config, paths, stop_on_error = FALSE)
  if (!exists("fpa_manual_apply_path", mode = "function")) return(fp)
  apply_path <- tryCatch(fpa_manual_apply_path(config), error = function(e) "")
  if (!nzchar(apply_path %||% "")) return(fp)
  old <- fpa_file_stamp(apply_path)
  content <- if (!file.exists(apply_path)) {
    "missing"
  } else {
    raw <- readLines(apply_path, n = 1L, warn = FALSE, encoding = "UTF-8")
    if (!length(raw) || !nzchar(trimws(raw[[1]]))) "empty" else tolower(trimws(raw[[1]]))
  }
  new <- paste(
    normalizePath(apply_path, winslash = "/", mustWork = FALSE),
    "content",
    content,
    sep = "|"
  )
  sub(old, new, fp, fixed = TRUE)
}

fpa_session_ready_get <- function(fingerprint) {
  if (!fpa_startup_cache_ready()) return(NULL)
  if (!nzchar(fingerprint %||% "") || !fpa_excel_cache_on()) return(NULL)
  fpa_excel_cache_get(paste("session-ready", fpa_startup_cache_id(fingerprint), sep = "|"))
}

fpa_session_ready_put <- function(fingerprint, value) {
  if (!fpa_startup_cache_ready()) return(invisible(value))
  if (!nzchar(fingerprint %||% "") || !fpa_excel_cache_on()) return(invisible(value))
  fpa_excel_cache_put(paste("session-ready", fpa_startup_cache_id(fingerprint), sep = "|"), value)
  invisible(value)
}

fpa_session_pair_get <- function(fingerprint) {
  if (!fpa_startup_cache_ready()) return(NULL)
  if (!nzchar(fingerprint %||% "") || !fpa_excel_cache_on()) return(NULL)
  fpa_excel_cache_get(paste("session-pair", fpa_startup_cache_id(fingerprint), sep = "|"))
}

fpa_session_pair_put <- function(fingerprint, value) {
  if (!fpa_startup_cache_ready()) return(invisible(value))
  if (!nzchar(fingerprint %||% "") || !fpa_excel_cache_on()) return(invisible(value))
  fpa_excel_cache_put(paste("session-pair", fpa_startup_cache_id(fingerprint), sep = "|"), value)
  invisible(value)
}

fpa_startup_warm_get <- function(warm_fp) {
  if (!fpa_startup_cache_ready()) return(NULL)
  if (!nzchar(warm_fp %||% "") || !fpa_excel_cache_on()) return(NULL)
  fpa_excel_cache_get(paste("startup-warm", fpa_startup_cache_id(warm_fp), sep = "|"))
}

fpa_startup_warm_put <- function(warm_fp, value) {
  if (!fpa_startup_cache_ready()) return(invisible(value))
  if (!nzchar(warm_fp %||% "") || !fpa_excel_cache_on()) return(invisible(value))
  fpa_excel_cache_put(paste("startup-warm", fpa_startup_cache_id(warm_fp), sep = "|"), value)
  invisible(value)
}

#' Direct hit on the pre-compute key, or a warm hit when only self-written books moved
#' to the stamps this cached run wrote.
fpa_startup_cache_lookup <- function(startup_fp, config_path, config, paths,
                                     horizon_months, assumption_override, line_scale,
                                     stop_on_error) {
  hit <- fpa_startup_cache_get(startup_fp)
  if (is.list(hit) && !is.null(hit$pnl)) return(hit)
  warm_fp <- fpa_startup_fingerprint(
    config_path, config, paths, horizon_months, assumption_override, line_scale,
    stop_on_error = stop_on_error, include_self_written = FALSE
  )
  warm <- fpa_startup_warm_get(warm_fp)
  if (!is.list(warm) || !nzchar(as.character(warm$startup_fp %||% ""))) return(NULL)
  if (!identical(fpa_startup_self_stamps(paths), warm$self_stamps)) return(NULL)
  bundle <- fpa_startup_cache_get(warm$startup_fp)
  if (is.list(bundle) && !is.null(bundle$pnl)) bundle else NULL
}

fpa_startup_cache_state_matches <- function(cached, config_path, config, paths,
                                            horizon_months, assumption_override,
                                            line_scale, stop_on_error) {
  now_fp <- fpa_startup_fingerprint(
    config_path, config, paths, horizon_months, assumption_override, line_scale,
    stop_on_error = stop_on_error
  )
  stored_fp <- attr(cached, "startup_fp")
  if (!is.null(stored_fp) && identical(now_fp, stored_fp)) return(TRUE)
  warm_fp <- fpa_startup_fingerprint(
    config_path, config, paths, horizon_months, assumption_override, line_scale,
    stop_on_error = stop_on_error, include_self_written = FALSE
  )
  warm <- fpa_startup_warm_get(warm_fp)
  is.list(warm) && identical(fpa_startup_self_stamps(paths), warm$self_stamps)
}

#' Store under the pre-compute key. A warm pointer is written only when external
#' inputs stayed put, and it records the self-written stamps after this run.
fpa_startup_cache_store <- function(startup_fp, value, config_path, config, paths,
                                    horizon_months, assumption_override, line_scale,
                                    stop_on_error, inputs_stable = TRUE) {
  attr(value, "startup_fp") <- startup_fp
  fpa_startup_cache_put(startup_fp, value)
  if (!isTRUE(inputs_stable)) return(invisible(value))
  warm_fp <- fpa_startup_fingerprint(
    config_path, config, paths, horizon_months, assumption_override, line_scale,
    stop_on_error = stop_on_error, include_self_written = FALSE
  )
  fpa_startup_warm_put(warm_fp, list(
    startup_fp = startup_fp,
    self_stamps = fpa_startup_self_stamps(paths)
  ))
  invisible(value)
}

fpa_startup_cache_refresh_warm <- function(config_path, config, paths,
                                           horizon_months, assumption_override,
                                           line_scale, stop_on_error, value) {
  warm_fp <- fpa_startup_fingerprint(
    config_path, config, paths, horizon_months, assumption_override, line_scale,
    stop_on_error = stop_on_error, include_self_written = FALSE
  )
  # The pointer must name the bundle actually returned, never a previous stamp.
  startup_fp <- attr(value, "startup_fp")
  if (!nzchar(as.character(startup_fp %||% ""))) return(invisible(value))
  fpa_startup_warm_put(warm_fp, list(
    startup_fp = startup_fp,
    self_stamps = fpa_startup_self_stamps(paths)
  ))
  invisible(value)
}

#' Start a search budget. Cache hits do not count. The cap counts real engine calls.
fpa_run_budget_begin <- function(cap = 20L) {
  e <- new.env(parent = emptyenv())
  e$cap <- as.integer(cap)
  e$n <- 0L
  e$cache <- new.env(parent = emptyenv())
  options(fpa.run_budget = e)
  invisible(e)
}

fpa_run_budget_n <- function() {
  e <- getOption("fpa.run_budget")
  if (!is.environment(e)) return(0L)
  as.integer(e$n)
}

fpa_run_budget_end <- function() {
  n <- fpa_run_budget_n()
  options(fpa.run_budget = NULL)
  n
}

#' fpa_run with the Impact cap. Outside a search this is the normal engine.
fpa_run <- function(config_path, write = TRUE, stop_on_error = TRUE,
                    horizon_months = NULL, assumption_override = NULL,
                    line_scale = NULL) {
  budget <- getOption("fpa.run_budget")
  key <- NULL
  if (is.environment(budget)) {
    key <- fpa_run_budget_key(config_path, assumption_override, line_scale, horizon_months)
    if (exists(key, envir = budget$cache, inherits = FALSE)) return(budget$cache[[key]])
    if (budget$n >= budget$cap) return(structure(list(reason = "cap"), class = "fpa_budget_stop"))
    budget$n <- budget$n + 1L
  }
  res <- fpa_run_compute(
    config_path, write = write, stop_on_error = stop_on_error,
    horizon_months = horizon_months,
    assumption_override = assumption_override,
    line_scale = line_scale
  )
  if (is.environment(budget) && !is.null(key)) budget$cache[[key]] <- res
  res
}
