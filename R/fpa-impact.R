# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Impact search: the user ranks the levers, and one search spends at most 20 engine runs.

#' How many probe points each rank gets, and how many mix evaluations remain.
#' The 4, 6 and 8 driver rows are fixed. Every row stays within the cap.
fpa_impact_plan <- function(n, cap = 20L) {
  n <- as.integer(max(0, n %||% 0))
  cap <- as.integer(max(1, cap %||% 20L))
  known <- NULL
  if (cap == 20L && n == 4L) {
    known <- list(probes = c(5L, 4L, 2L, 2L), n_mixes = 3L, mix_evals = 6L)
  } else if (cap == 20L && n == 6L) {
    known <- list(probes = c(4L, 3L, 2L, 2L, 2L, 1L), n_mixes = 3L, mix_evals = 5L)
  } else if (cap == 20L && n == 8L) {
    known <- list(probes = c(4L, 3L, 2L, 2L, 2L, 1L, 1L, 0L), n_mixes = 2L, mix_evals = 4L)
  }
  if (is.null(known)) {
    probes <- integer(n)
    mix_evals <- if (n >= 3L) 4L else if (n == 2L) 3L else if (n == 1L) 2L else 0L
    n_mixes <- min(3L, n)
    room <- cap - 1L - mix_evals
    if (room < 0L) {
      mix_evals <- max(0L, cap - 1L)
      room <- cap - 1L - mix_evals
    }
    left <- room
    if (n > 0L) {
      for (i in seq_len(n)) {
        give <- min(2L, left)
        probes[[i]] <- give
        left <- left - give
      }
      i <- 1L
      while (left > 0L && i <= n && probes[[i]] > 0L && probes[[i]] < 5L) {
        add <- min(left, 5L - probes[[i]])
        probes[[i]] <- probes[[i]] + add
        left <- left - add
        i <- i + 1L
      }
    }
    mix_evals <- mix_evals + max(0L, left)
    known <- list(probes = as.integer(probes), n_mixes = as.integer(n_mixes), mix_evals = as.integer(mix_evals))
  }
  known$base <- 1L
  known$skipped <- which(known$probes == 0L)
  known$total <- known$base + sum(known$probes) + known$mix_evals
  known
}

#' Put ranked ids first. Unknown ids keep their current order after the saved rank.
fpa_impact_order_ids <- function(ids, rank = NULL) {
  ids <- as.character(ids %||% character(0))
  rank <- as.character(rank %||% character(0))
  rank <- rank[nzchar(rank) & rank %in% ids]
  c(rank, ids[!ids %in% rank])
}

fpa_impact_order <- function(levers, rank = NULL) {
  if (!length(levers)) return(list())
  keys <- vapply(levers, function(L) paste0(L$kind, ":", L$id), character(1))
  keys <- fpa_impact_order_ids(keys, rank)
  levers[match(keys, vapply(levers, function(L) paste0(L$kind, ":", L$id), character(1)))]
}

#' k points on the lever grid, always including an end. One point is the far end.
fpa_impact_probe_points <- function(lev, k) {
  k <- as.integer(k %||% 0L)
  if (k < 1L) return(numeric(0))
  grid <- fpa_objectif_grid(lev$min, lev$max, lev$step)
  grid <- grid[is.finite(grid) & grid != 0]
  if (!length(grid)) {
    lo <- suppressWarnings(as.numeric(lev$min))
    hi <- suppressWarnings(as.numeric(lev$max))
    grid <- c(lo, hi)
    grid <- grid[is.finite(grid)]
  }
  if (!length(grid)) return(numeric(0))
  if (k == 1L) return(grid[[which.max(abs(grid))]])
  if (k >= length(grid)) return(as.numeric(grid))
  idx <- unique(as.integer(round(seq(1, length(grid), length.out = k))))
  as.numeric(grid[idx])
}

fpa_impact_one_delta <- function(lev, d) {
  if (identical(lev$kind, "assum")) {
    list(assum = stats::setNames(list(d), lev$id), lines = list())
  } else {
    list(assum = list(), lines = stats::setNames(list(d), lev$id))
  }
}

fpa_impact_merge_deltas <- function(parts) {
  assum <- list()
  lines <- list()
  for (p in parts) {
    for (nm in names(p$assum %||% list())) assum[[nm]] <- p$assum[[nm]]
    for (nm in names(p$lines %||% list())) lines[[nm]] <- p$lines[[nm]]
  }
  list(assum = assum, lines = lines)
}

fpa_impact_footer <- function(text, runs, skipped_labels = character(0)) {
  runs <- suppressWarnings(as.integer(runs))
  count <- if (is.finite(runs) && runs == 1L) {
    fpa_screen("impact_calcul", as.character(runs))
  } else if (is.finite(runs)) {
    fpa_screen("impact_calculs", as.character(runs))
  } else {
    ""
  }
  bits <- c(as.character(text %||% ""), count)
  skipped_labels <- as.character(skipped_labels %||% character(0))
  skipped_labels <- skipped_labels[nzchar(skipped_labels)]
  if (length(skipped_labels)) {
    bits <- c(bits, fpa_screen("impact_rank_low", paste(skipped_labels, collapse = ", ")))
  }
  paste(bits[nzchar(bits)], collapse = " ")
}

#' TRUE when every cash gap is missing or under half a euro.
fpa_scn_deltas_flat <- function(gaps) {
  gaps <- suppressWarnings(as.numeric(gaps))
  !any(is.finite(gaps) & abs(gaps) >= 0.5)
}

fpa_impact_rank_read <- function(config) {
  fp <- fpa_local_overlay_path(config)
  if (!file.exists(fp)) return(character(0))
  overlay <- tryCatch(jsonlite::fromJSON(fp, simplifyVector = FALSE), error = function(e) list())
  raw <- overlay$impact_rank %||% list()
  as.character(unlist(raw, use.names = FALSE))
}

fpa_impact_rank_write <- function(config, ids) {
  fp <- fpa_local_overlay_path(config)
  overlay <- if (file.exists(fp)) {
    tryCatch(jsonlite::fromJSON(fp, simplifyVector = FALSE), error = function(e) list())
  } else {
    list()
  }
  if (is.null(overlay)) overlay <- list()
  overlay$impact_rank <- as.list(as.character(ids %||% character(0)))
  jsonlite::write_json(overlay, fp, auto_unbox = TRUE, pretty = TRUE)
  invisible(as.character(ids))
}

fpa_impact_overlay_read <- function(config) {
  fp <- fpa_local_overlay_path(config)
  if (!file.exists(fp)) return(list())
  overlay <- tryCatch(jsonlite::fromJSON(fp, simplifyVector = FALSE), error = function(e) list())
  if (is.null(overlay)) list() else overlay
}

fpa_impact_chars <- function(raw) {
  out <- as.character(unlist(raw %||% list(), use.names = FALSE))
  out[nzchar(out)]
}

#' Included order plus ignored ids. An old rank list means every lever is included.
#' An old obj_levers list, when present, is the included set.
fpa_impact_split_read <- function(config) {
  overlay <- fpa_impact_overlay_read(config)
  rank <- fpa_impact_chars(overlay$impact_rank)
  if (!is.null(overlay$impact_ignored)) {
    return(list(included = rank, ignored = fpa_impact_chars(overlay$impact_ignored), explicit = TRUE))
  }
  if (!is.null(overlay$obj_levers)) {
    checked <- fpa_impact_chars(overlay$obj_levers)
    pool <- unique(c(rank, checked))
    included <- c(rank[rank %in% checked], checked[!checked %in% rank])
    return(list(
      included = included,
      ignored = pool[!pool %in% included],
      explicit = TRUE
    ))
  }
  list(included = rank, ignored = character(0), explicit = FALSE)
}

#' Tokens missing from the file stay included. An empty included set means all of them.
fpa_impact_split_resolve <- function(tokens, split) {
  tokens <- unique(as.character(tokens %||% character(0)))
  tokens <- tokens[nzchar(tokens)]
  split <- split %||% list()
  inc <- as.character(split$included %||% character(0))
  ign <- as.character(split$ignored %||% character(0))
  inc <- inc[nzchar(inc) & inc %in% tokens]
  ign <- ign[nzchar(ign) & ign %in% tokens & !ign %in% inc]
  rest <- tokens[!tokens %in% c(inc, ign)]
  inc <- c(inc, rest)
  if (!length(inc)) {
    inc <- tokens
    ign <- character(0)
  }
  list(included = inc, ignored = ign)
}

#' Strongest euro effect of a +10 % move first. A lever with no income effect sorts last.
fpa_impact_strength_order <- function(tokens, summary) {
  tokens <- as.character(tokens %||% character(0))
  tokens <- tokens[nzchar(tokens)]
  if (!length(tokens)) return(tokens)
  score <- vapply(tokens, function(token) {
    parts <- strsplit(token, ":", fixed = TRUE)[[1]]
    if (length(parts) < 2L || is.null(summary) || !is.data.frame(summary) || !nrow(summary)) return(0)
    v <- if (identical(parts[[1]], "line")) {
      summary$up10[as.character(summary$line) == parts[[2]]]
    } else {
      summary$up10[as.character(summary$id) == parts[[2]]]
    }
    v <- suppressWarnings(as.numeric(v))
    v <- v[is.finite(v)]
    if (!length(v)) 0 else max(abs(v))
  }, numeric(1))
  tokens[order(-score, tokens)]
}

fpa_impact_split_write <- function(config, included, ignored) {
  fp <- fpa_local_overlay_path(config)
  overlay <- fpa_impact_overlay_read(config)
  included <- as.character(included %||% character(0))
  ignored <- as.character(ignored %||% character(0))
  included <- included[nzchar(included)]
  ignored <- ignored[nzchar(ignored) & !ignored %in% included]
  overlay$impact_rank <- as.list(included)
  overlay$impact_ignored <- as.list(ignored)
  jsonlite::write_json(overlay, fp, auto_unbox = TRUE, pretty = TRUE)
  invisible(list(included = included, ignored = ignored))
}

fpa_impact_drop_ignored <- function(levers, ignored) {
  ban <- as.character(ignored %||% character(0))
  ban <- ban[nzchar(ban)]
  if (!length(levers) || !length(ban)) return(levers)
  bare <- sub("^(assum|line):", "", ban)
  Filter(function(L) {
    token <- paste0(L$kind, ":", L$id)
    !token %in% ban && !L$id %in% bare
  }, levers)
}

#' One Impact search. Rank spends the 20-run cap. The base run is shared.
#' horizon_months extends the books past the last close so a line move has an
#' open month to land in. A probe that does not move the metric is not a mix.
fpa_impact_search <- function(config_path, base_values, keys, levers,
                              target, metric = FPA_OBJ_METRICS,
                              ye_month, other_assum = list(), other_lines = list(),
                              tol = 50, rank = NULL, ignored = NULL, cap = 20L,
                              horizon_months = NULL, progress = NULL) {
  metric <- match.arg(metric, FPA_OBJ_METRICS)
  target <- suppressWarnings(as.numeric(target))
  ordered <- fpa_impact_drop_ignored(fpa_impact_order(levers, rank), ignored)
  plan <- fpa_impact_plan(length(ordered), cap)
  empty <- list(
    ok = FALSE, reason = "no_lever", deltas = list(assum = list(), lines = list()),
    value = NA_real_, base = NA_real_, ye_month = ye_month, metric = metric,
    evals = 0L, runs = 0L, gap = NA_real_,
    reachable_lo = NA_real_, reachable_hi = NA_real_,
    mixes = list(), skipped = character(0), plan = plan, inert = list(),
    error = ""
  )
  if (!is.finite(target) || !length(ordered)) return(empty)
  token <- function(lev) paste0(lev$kind, ":", lev$id)
  skipped <- vapply(ordered[plan$probes == 0L], token, character(1))
  if (!length(skipped)) skipped <- character(0)
  fpa_run_budget_begin(cap)
  on.exit(fpa_run_budget_end(), add = TRUE)
  # progress(done, total): real engine runs so far against the plan. A cache hit adds nothing.
  tell <- function() {
    if (is.function(progress)) {
      try(progress(min(fpa_run_budget_n(), as.integer(plan$total)), as.integer(plan$total)), silent = TRUE)
    }
    invisible(NULL)
  }
  run_error <- ""
  score <- function(deltas) {
    board <- fpa_objectif_apply_deltas(other_assum, other_lines, deltas)
    res <- tryCatch(
      fpa_scenario_run(config_path, base_values, board$assum, board$lines, keys, horizon_months = horizon_months),
      error = function(e) {
        if (!nzchar(run_error)) run_error <<- conditionMessage(e)
        NULL
      }
    )
    tell()
    if (is.null(res)) return(NA_real_)
    fpa_objectif_read(res, metric, ye_month)
  }
  tell()
  base_v <- score(list(assum = list(), lines = list()))
  runs_now <- function() fpa_run_budget_n()
  if (!is.finite(base_v)) {
    empty$reason <- "base_fail"
    empty$runs <- runs_now()
    empty$evals <- empty$runs
    empty$skipped <- skipped
    empty$error <- run_error
    return(empty)
  }
  if (abs(base_v - target) <= tol) {
    return(list(
      ok = TRUE, reason = "already", deltas = list(assum = list(), lines = list()),
      value = base_v, base = base_v, ye_month = ye_month, metric = metric,
      evals = runs_now(), runs = runs_now(), gap = base_v - target,
      reachable_lo = base_v, reachable_hi = base_v,
      mixes = list(), skipped = skipped, plan = plan, inert = list()
    ))
  }
  best <- list()
  tested <- character(0)
  unhelpful <- character(0)
  seen <- c(base_v)
  for (i in seq_along(ordered)) {
    k <- plan$probes[[i]]
    if (k < 1L) next
    lev <- ordered[[i]]
    if (fpa_run_budget_n() >= cap) {
      skipped <- c(skipped, token(lev))
      next
    }
    tested <- c(tested, token(lev))
    pts <- fpa_impact_probe_points(lev, k)
    chosen <- NULL
    for (d in pts) {
      v <- score(fpa_impact_one_delta(lev, d))
      if (!is.finite(v)) next
      seen <- c(seen, v)
      help <- if (target > base_v) v - base_v else base_v - v
      if (!is.finite(help) || help <= 0.5) next
      gap <- abs(v - target)
      if (is.null(chosen) || gap < chosen$gap) {
        chosen <- list(lever = lev, d = d, value = v, help = help, gap = gap)
      }
    }
    # A nearby target sits between zero and the best probe. Walk that interval.
    if (!is.null(chosen) && chosen$gap > tol) {
      d_lo <- 0
      d_hi <- chosen$d
      v_hi <- chosen$value
      guard <- 0L
      reserve <- sum(plan$probes[seq_along(ordered) > i]) + plan$mix_evals
      while (guard < 4L && chosen$gap > tol && fpa_run_budget_n() < cap - reserve) {
        guard <- guard + 1L
        mid <- fpa_objectif_snap((d_lo + d_hi) / 2, lev$min, lev$max, lev$step)
        if (!is.finite(mid) || mid == d_lo || mid == d_hi) break
        v <- score(fpa_impact_one_delta(lev, mid))
        if (!is.finite(v)) break
        seen <- c(seen, v)
        gap <- abs(v - target)
        help <- if (target > base_v) v - base_v else base_v - v
        if (is.finite(help) && help > 0.5 && gap < chosen$gap) {
          chosen <- list(lever = lev, d = mid, value = v, help = help, gap = gap)
        }
        if ((v - target) * (v_hi - target) <= 0) {
          d_lo <- mid
        } else {
          d_hi <- mid
          v_hi <- v
        }
      }
    }
    if (is.null(chosen)) {
      unhelpful <- c(unhelpful, token(lev))
      next
    }
    best[[length(best) + 1L]] <- chosen
  }
  n_mix <- min(as.integer(plan$n_mixes), length(best))
  # A checked improving probe is already a valid candidate. Do not lose it
  # merely because subsequent refinement exhausted the engine-run budget.
  mixes <- lapply(best, function(row) list(
    levers = list(row$lever), deltas = fpa_impact_one_delta(row$lever, row$d),
    value = row$value, base = base_v, gap = row$value - target,
    reason = if (row$gap <= tol) "hit" else "closest", ye_month = ye_month
  ))
  add_mix <- function(idx, t) {
    parts <- lapply(idx, function(j) {
      lev <- best[[j]]$lever
      d <- fpa_objectif_snap(t * best[[j]]$d, lev$min, lev$max, lev$step)
      fpa_impact_one_delta(lev, d)
    })
    deltas <- fpa_impact_merge_deltas(parts)
    v <- score(deltas)
    if (!is.finite(v) || abs(v - base_v) <= 0.5) return()
    seen <<- c(seen, v)
    mixes[[length(mixes) + 1L]] <<- list(
      levers = lapply(idx, function(j) best[[j]]$lever),
      deltas = deltas,
      value = v,
      base = base_v,
      gap = v - target,
      reason = if (abs(v - target) <= tol) "hit" else "closest",
      ye_month = ye_month
    )
  }
  if (n_mix >= 1L) {
    for (i in seq_len(n_mix)) {
      idx <- seq_len(i)
      span <- sum(vapply(best[idx], function(row) row$value - base_v, numeric(1)))
      effort <- if (is.finite(span) && abs(span) > 0.5) (target - base_v) / span else 1
      add_mix(idx, max(0, min(1, effort)))
    }
    extra <- max(0L, as.integer(plan$mix_evals) - n_mix)
    if (extra > 0L && n_mix >= 1L) {
      for (t in c(0.5, 0.25)) {
        if (extra < 1L) break
        before <- runs_now()
        add_mix(seq_len(n_mix), t)
        if (runs_now() > before) extra <- extra - 1L
      }
    }
  }
  if (length(mixes)) {
    ord <- order(
      vapply(mixes, function(m) if (identical(m$reason, "hit")) 0L else 1L, integer(1)),
      vapply(mixes, function(m) abs(m$gap %||% Inf), numeric(1))
    )
    mixes <- mixes[ord]
    if (length(mixes) > n_mix) mixes <- mixes[seq_len(n_mix)]
  }
  band <- range(seen[is.finite(seen)])
  runs <- runs_now()
  if (!length(mixes)) {
    return(list(
      ok = FALSE, reason = "infeasible", deltas = list(assum = list(), lines = list()),
      value = NA_real_, base = base_v, ye_month = ye_month, metric = metric,
      evals = runs, runs = runs, gap = NA_real_,
      reachable_lo = if (length(band)) band[[1]] else base_v,
      reachable_hi = if (length(band)) band[[2]] else base_v,
      mixes = list(), skipped = unique(skipped), tested = tested,
      unhelpful = unhelpful, error = run_error, plan = plan, inert = list()
    ))
  }
  top <- mixes[[1]]
  list(
    ok = TRUE,
    reason = if (any(vapply(mixes, function(m) identical(m$reason, "hit"), logical(1)))) "hit" else "closest",
    deltas = top$deltas,
    value = top$value,
    base = base_v,
    ye_month = ye_month,
    metric = metric,
    evals = runs,
    runs = runs,
    gap = top$gap,
    reachable_lo = if (length(band)) band[[1]] else base_v,
    reachable_hi = if (length(band)) band[[2]] else base_v,
    mixes = mixes,
    skipped = unique(skipped),
    tested = tested,
    unhelpful = unhelpful,
    error = run_error,
    plan = plan,
    inert = list()
  )
}

#' Write the search progress as a finished file. A reader never opens a half-written file.
fpa_impact_progress_write <- function(path, done, total) {
  path <- as.character(path %||% "")
  if (!nzchar(path)) return(invisible(FALSE))
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".tmp")
  saveRDS(list(done = as.integer(done), total = as.integer(total)), tmp)
  if (file.exists(path)) unlink(path)
  ok <- file.rename(tmp, path)
  if (!isTRUE(ok)) {
    file.copy(tmp, path, overwrite = TRUE)
    unlink(tmp)
  }
  invisible(file.exists(path) && !file.exists(tmp))
}

#' Read progress only when the file is already there. A missing file is not an error.
fpa_impact_progress_read <- function(path) {
  path <- as.character(path %||% "")
  if (!nzchar(path) || !file.exists(path)) return(NULL)
  tryCatch(suppressWarnings(readRDS(path)), error = function(e) NULL)
}

# Run the search outside Shiny's event loop. Only the small progress file is
# polled by the session; the worker never writes the company's calculation outputs.
fpa_impact_job_start <- function(root, args) {
  if (!requireNamespace("callr", quietly = TRUE)) {
    stop("Le calcul en arrière-plan nécessite le package R callr.")
  }
  progress_path <- tempfile("fpa-search-progress-", fileext = ".rds")
  worker <- callr::r_bg(function(root, args, progress_path) {
    if (.Platform$OS.type == "windows") Sys.setlocale("LC_CTYPE", "English_United States.utf8")
    setwd(root)
    options(fpa.skip_main = TRUE)
    if (dir.exists(file.path(root, "R"))) {
      source("R/fpa-paths.R", encoding = "UTF-8")
      source("R/fpa-config.R", encoding = "UTF-8")
      fpa_source_all(root)
    } else {
      source("fpa-engine.R", encoding = "UTF-8")
    }
    args$progress <- function(done, total) {
      fpa_impact_progress_write(progress_path, done, total)
    }
    do.call(fpa_impact_search, args)
  }, args = list(root = root, args = args, progress_path = progress_path),
  supervise = TRUE, stdout = "|", stderr = "|")
  list(worker = worker, progress_path = progress_path, started = Sys.time())
}

#' Sensitivity under the same cap and the same rank. Assumption ids only.
fpa_impact_sensitivity <- function(config_path, rank = NULL, ignored = NULL, cap = 20L, write = FALSE, factors = c(0.9, 1.1)) {
  config <- fpa_load_config(config_path)
  ids <- fpa_enabled_assumption_ids(config)
  rank <- as.character(rank %||% character(0))
  assum_rank <- sub("^assum:", "", rank[grepl("^assum:", rank)])
  ids <- fpa_impact_order_ids(ids, assum_rank)
  ban <- as.character(ignored %||% character(0))
  ban <- ban[nzchar(ban)]
  bare <- sub("^(assum|line):", "", ban)
  ids <- ids[!ids %in% bare & !paste0("assum:", ids) %in% ban]
  plan <- fpa_impact_plan(length(ids), cap)
  empty <- data.frame(
    assumption_id = character(), family = character(),
    low = numeric(), high = numeric(),
    oi_low = numeric(), oi_high = numeric(), oi_span = numeric(),
    stringsAsFactors = FALSE
  )
  fpa_run_budget_begin(cap)
  on.exit(fpa_run_budget_end(), add = TRUE)
  one <- function(override) {
    res <- tryCatch(
      fpa_run(config_path, write = FALSE, stop_on_error = TRUE, assumption_override = override),
      error = function(e) NULL
    )
    if (is.null(res) || inherits(res, "fpa_budget_stop")) return(NULL)
    res
  }
  base <- one(NULL)
  skipped <- ids[plan$probes == 0L]
  if (is.null(base) || is.null(base$assumptions$wide) || !nrow(base$assumptions$wide)) {
    return(list(
      rows = empty, interaction_residual = NA_real_, base_oi = NA_real_,
      runs = fpa_run_budget_n(), skipped = skipped
    ))
  }
  wide <- base$assumptions$wide
  rows <- list()
  spans <- numeric(0)
  for (i in seq_along(ids)) {
    id <- ids[[i]]
    k <- if (i <= length(plan$probes)) plan$probes[[i]] else 0L
    if (k < 1L || !(id %in% names(wide))) next
    latest <- wide[[id]][nrow(wide)]
    if (!is.finite(latest)) next
    low_v <- as.numeric(latest) * factors[[1]]
    high_v <- as.numeric(latest) * factors[[2]]
    low <- if (k >= 2L) one(setNames(list(low_v), id)) else NULL
    high <- one(setNames(list(high_v), id))
    if (is.null(high) && is.null(low)) {
      skipped <- c(skipped, id)
      next
    }
    oi_low <- if (is.null(low)) NA_real_ else sum(low$pnl$OI, na.rm = TRUE)
    oi_high <- if (is.null(high)) NA_real_ else sum(high$pnl$OI, na.rm = TRUE)
    span <- if (is.finite(oi_low) && is.finite(oi_high)) oi_high - oi_low else NA_real_
    if (is.finite(span)) spans[[id]] <- span
    rows[[length(rows) + 1L]] <- data.frame(
      assumption_id = id, family = fpa_assumption_family(id),
      low = low_v, high = high_v,
      oi_low = oi_low, oi_high = oi_high, oi_span = span,
      stringsAsFactors = FALSE
    )
  }
  out <- if (length(rows)) do.call(rbind, rows) else empty
  residual <- NA_real_
  together <- stats::setNames(lapply(ids[plan$probes >= 2L], function(id) {
    if (!(id %in% names(wide))) return(NULL)
    latest <- wide[[id]][nrow(wide)]
    if (!is.finite(latest)) return(NULL)
    as.numeric(latest) * factors[[2]]
  }), ids[plan$probes >= 2L])
  together <- together[!vapply(together, is.null, logical(1))]
  if (length(together) && fpa_run_budget_n() < cap) {
    all_high <- one(together)
    if (!is.null(all_high)) {
      moved <- sum(all_high$pnl$OI, na.rm = TRUE) - sum(base$pnl$OI, na.rm = TRUE)
      residual <- moved - sum(spans, na.rm = TRUE)
    }
  }
  if (isTRUE(write) && nrow(out)) {
    paths <- fpa_paths(config)
    utils::write.csv(out, file.path(paths$work, "sensitivity.csv"), row.names = FALSE)
  }
  list(
    rows = out, interaction_residual = residual,
    base_oi = sum(base$pnl$OI, na.rm = TRUE),
    runs = fpa_run_budget_n(), skipped = unique(as.character(skipped))
  )
}
