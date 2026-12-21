# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-volumes.R — volumes.csv, mechanism-gated columns
# LAST CHANGE: 2026-12-21 — volumes file declared in extra_files

#' A volumes csv named in extra_files, when paths$ops_other is empty.
#' The history file volumes.csv wins over a budget copy.
fpa_volumes_declared_path <- function(config, paths = fpa_paths(config)) {
  hits <- character(0)
  for (ex in config$extra_files %||% list()) {
    p <- as.character(ex$path %||% "")
    if (length(p) != 1L || !nzchar(p)) next
    if (!grepl("^volumes.*\\.csv$", basename(p), ignore.case = TRUE)) next
    resolved <- p
    if (!file.exists(resolved) && exists("fpa_resolve_beside", mode = "function")) {
      beside <- tryCatch(fpa_resolve_beside(p, config, paths), error = function(e) NA_character_)
      if (length(beside) == 1L && !is.na(beside) && nzchar(beside)) resolved <- beside
    }
    if (file.exists(resolved)) hits <- c(hits, normalizePath(resolved, winslash = "/", mustWork = FALSE))
  }
  hits <- unique(hits)
  if (!length(hits)) return(NA_character_)
  exact <- hits[tolower(basename(hits)) == "volumes.csv"]
  pool <- if (length(exact)) exact else hits
  pool[[which.max(file.info(pool)$size)]]
}

#' Read ops volumes if any ops mechanism is on.
fpa_read_volumes <- function(config, paths = fpa_paths(config)) {
  ops_on <- any(vapply(
    c("qty_x_price", "customers_x_spend", "capacity_x_util_x_rate", "headcount_x_cost"),
    function(id) fpa_mechanism_on(config, id),
    logical(1)
  ))
  if (!ops_on) {
    return(list(ok = TRUE, path = NA_character_, data = NULL, revenue = NULL, payroll = NULL))
  }
  local <- list.files(paths$input, pattern = "^volumes.*\\.csv$", full.names = TRUE, ignore.case = TRUE)
  local <- local[file.exists(local)]
  path <- if (length(local)) {
    local[[which.max(file.info(local)$size)]]
  } else {
    fpa_resolve_path(config, "ops_other", paths)
  }
  if (is.na(path) || !nzchar(as.character(path)) || !file.exists(path)) {
    path <- fpa_volumes_declared_path(config, paths)
  }
  if (is.na(path) || !nzchar(as.character(path)) || !file.exists(path)) {
    return(list(ok = FALSE, path = path, data = NULL, error = "missing"))
  }
  res <- fpa_read_raw_file(path)
  if (!is.null(res$error)) return(list(ok = FALSE, path = path, data = NULL, error = res$error))
  df <- res$data
  names(df) <- tolower(gsub(" ", "_", names(df)))
  if (!("periode" %in% names(df))) {
    return(list(ok = FALSE, path = path, data = NULL, error = "schema"))
  }
  df$periode <- as.character(df$periode)
  rev <- fpa_volumes_revenue(df, config)
  pay <- fpa_volumes_payroll(df, config)
  list(ok = TRUE, path = path, data = df, revenue = rev, payroll = pay, error = NULL)
}

fpa_volumes_revenue <- function(df, config) {
  periods <- sort(unique(df$periode))
  out <- setNames(rep(0, length(periods)), periods)
  if (fpa_mechanism_on(config, "capacity_x_util_x_rate") &&
      all(c("capacite", "taux_utilisation", "tarif") %in% names(df))) {
    for (p in periods) {
      sl <- df[df$periode == p, , drop = FALSE]
      out[[p]] <- out[[p]] + sum(
        as.numeric(sl$capacite) * as.numeric(sl$taux_utilisation) * as.numeric(sl$tarif),
        na.rm = TRUE
      )
    }
  }
  if (fpa_mechanism_on(config, "qty_x_price") &&
      all(c("quantite", "prix") %in% names(df))) {
    for (p in periods) {
      sl <- df[df$periode == p, , drop = FALSE]
      out[[p]] <- out[[p]] + sum(as.numeric(sl$quantite) * as.numeric(sl$prix), na.rm = TRUE)
    }
  }
  if (fpa_mechanism_on(config, "customers_x_spend") &&
      all(c("nb_clients", "depense_moyenne") %in% names(df))) {
    for (p in periods) {
      sl <- df[df$periode == p, , drop = FALSE]
      out[[p]] <- out[[p]] + sum(
        as.numeric(sl$nb_clients) * as.numeric(sl$depense_moyenne),
        na.rm = TRUE
      )
    }
  }
  out
}

fpa_volumes_payroll <- function(df, config) {
  periods <- sort(unique(df$periode))
  out <- setNames(rep(0, length(periods)), periods)
  if (!fpa_mechanism_on(config, "headcount_x_cost")) return(out)
  if (!all(c("effectif", "cout_moyen") %in% names(df))) return(out)
  for (p in periods) {
    sl <- df[df$periode == p, , drop = FALSE]
    out[[p]] <- sum(as.numeric(sl$effectif) * as.numeric(sl$cout_moyen), na.rm = TRUE)
  }
  out
}

#' One product per mechanism. These are not added together.
fpa_volumes_mechanisms <- function(df, config) {
  out <- list()
  if (is.null(df) || !nrow(df) || !("periode" %in% names(df))) return(out)
  add <- function(id, cols) {
    if (!fpa_mechanism_on(config, id) || !all(cols %in% names(df))) return()
    periods <- sort(unique(as.character(df$periode)))
    vec <- setNames(rep(NA_real_, length(periods)), periods)
    for (p in periods) {
      sl <- df[df$periode == p, , drop = FALSE]
      parts <- Reduce(`*`, lapply(cols, function(c) fpa_amount_num(sl[[c]])))
      vec[[p]] <- sum(parts, na.rm = TRUE)
    }
    out[[id]] <<- vec
  }
  add("qty_x_price", c("quantite", "prix"))
  add("capacity_x_util_x_rate", c("capacite", "taux_utilisation", "tarif"))
  add("customers_x_spend", c("nb_clients", "depense_moyenne"))
  out
}

#' Median relative gap of one series against the statement, on months the statement actually has.
fpa_volumes_gap <- function(series, actual, periods) {
  pers <- intersect(names(series), as.character(periods))
  pers <- pers[is.finite(actual[pers]) & abs(actual[pers]) > 1]
  if (!length(pers)) return(NA_real_)
  stats::median(abs(unname(series[pers]) - unname(actual[pers])) / pmax(abs(unname(actual[pers])), 1))
}

#' The mechanism that reproduces the closed months. The closest one wins. Nothing is summed.
fpa_volumes_tie <- function(components, actual, periods, tol = 0.02) {
  gaps <- stats::setNames(rep(NA_real_, length(components)), names(components))
  for (id in names(components)) gaps[[id]] <- fpa_volumes_gap(components[[id]], actual, periods)
  known <- gaps[is.finite(gaps)]
  if (!length(known)) return(list(id = NA_character_, loose = TRUE, gaps = gaps))
  id <- names(which.min(known))
  list(id = id, loose = isTRUE(known[[id]] > tol), gaps = gaps)
}

#' Statement line summed by month. Months with no row stay NA, so a zero that was never imported is not a tie.
fpa_mapped_line_by_month <- function(mapped, label, periods) {
  periods <- as.character(periods)
  out <- stats::setNames(rep(NA_real_, length(periods)), periods)
  if (is.null(mapped) || !nrow(mapped) || !length(periods)) return(out)
  pe <- fpa_parse_period(mapped$period_end)
  per <- format(pe, "%Y-%m")
  lab <- as.character(mapped$functional_label)
  amt <- suppressWarnings(as.numeric(mapped$montant))
  for (p in periods) {
    hit <- !is.na(per) & per == p & lab == label & is.finite(amt)
    if (any(hit)) out[[p]] <- sum(amt[hit])
  }
  out
}

#' Files the screen can open. A path match beats the role, so history and the budget-year file stay distinct.
fpa_revenue_source_cards <- function(config, paths, used_paths) {
  used <- normalizePath(as.character(used_paths), winslash = "/", mustWork = FALSE)
  used <- used[!is.na(used) & nzchar(used)]
  cards <- list()
  seen <- character(0)
  add <- function(role, source, path) {
    sid <- as.character(source$source_id %||% "")
    if (!nzchar(sid) || sid %in% seen) return()
    seen <<- c(seen, sid)
    name <- as.character(source$source_name %||% "")
    if (!nzchar(name)) name <- basename(path)
    cards[[length(cards) + 1L]] <<- list(
      role = role, source_id = sid, name = name, file = basename(path)
    )
  }
  statements <- list()
  for (s in config$sources %||% list()) {
    role <- as.character(s$file_role %||% "")
    path <- fpa_extra_path_for(config, as.character(s$source_id %||% ""), paths)
    if (is.na(path) || !nzchar(path)) path <- fpa_resolve_path(config, role, paths)
    if (is.na(path) || !nzchar(as.character(path))) next
    np <- normalizePath(path, winslash = "/", mustWork = FALSE)
    if (np %in% used) {
      kind <- if (grepl("budget", np, ignore.case = TRUE)) "budget_volumes" else "volumes"
      add(kind, s, path)
      next
    }
    if (role %in% c("pnl_monthly", "budget", "pnl_actuals")) {
      statements[[length(statements) + 1L]] <- list(role = role, source = s, path = path)
    }
  }
  statements <- statements[order(match(vapply(statements, function(x) x$role, character(1)), c("pnl_monthly", "budget", "pnl_actuals")))]
  for (item in statements) add(item$role, item$source, item$path)
  cards
}

#' Closed-month comparison only. This does not continue price or volume into open months.
fpa_revenue_identity_diagnose <- function(df, actual, periods, config, paths = NULL, used_paths = NULL) {
  empty <- list(chosen = "", basis = "none")
  components <- fpa_volumes_mechanisms(df, config)
  if (!length(components)) return(empty)
  tie <- fpa_volumes_tie(components, actual, periods)
  if (is.na(tie$id)) return(empty)
  closed <- as.character(periods)
  closed <- closed[is.finite(actual[closed]) & abs(actual[closed]) > 1]
  sum_on <- function(series) {
    if (is.null(series) || !length(closed)) return(NA_real_)
    sum(series[intersect(names(series), closed)], na.rm = TRUE)
  }
  list(
    chosen = tie$id,
    loose = isTRUE(tie$loose),
    basis = "none",
    actual_through = if (length(closed)) max(closed) else "",
    pnl_revenue = sum(actual[closed], na.rm = TRUE),
    qty_revenue = sum_on(components$qty_x_price),
    capacity_revenue = sum_on(components$capacity_x_util_x_rate),
    files = fpa_revenue_source_cards(config, paths, used_paths)
  )
}

#' The record a run can save. Overlays are left untouched.
fpa_revenue_identity_build <- function(vol, mapped, actual_periods, config, paths) {
  empty <- list(chosen = "", basis = "none")
  if (is.null(vol) || !isTRUE(vol$ok) || is.null(vol$data) || !nrow(vol$data)) return(empty)
  actual_periods <- as.character(actual_periods %||% character(0))
  if (!length(actual_periods)) return(empty)
  actual <- fpa_mapped_line_by_month(mapped, "REV", actual_periods)
  fpa_revenue_identity_diagnose(vol$data, actual, actual_periods, config, paths, vol$path %||% character(0))
}

fpa_revenue_identity_files <- function(files) {
  empty <- data.frame(
    role = character(), source_id = character(), name = character(), file = character(),
    stringsAsFactors = FALSE
  )
  if (is.null(files)) return(empty)
  if (is.data.frame(files)) {
    for (col in names(empty)) if (!col %in% names(files)) files[[col]] <- ""
    return(files[, names(empty), drop = FALSE])
  }
  if (!is.list(files) || !length(files)) return(empty)
  rows <- lapply(files, function(x) {
    if (!is.list(x)) return(NULL)
    data.frame(
      role = as.character(x$role %||% ""),
      source_id = as.character(x$source_id %||% ""),
      name = as.character(x$name %||% ""),
      file = as.character(x$file %||% ""),
      stringsAsFactors = FALSE
    )
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) return(empty)
  do.call(rbind, rows)
}
