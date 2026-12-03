# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Impact auto search: faster, same answer, and it reports its progress.
# Run from the opensourcefpa-engine root: Rscript tests/check-impact-speed.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

# The labelling and variance code before the change, kept here as the reference.
old_label_statement <- function(mat, labels) {
  if (is.null(mat) || !nrow(mat)) {
    return(data.frame(
      periode = character(), line_id = character(), montant = numeric(),
      evidence_label = character(), stringsAsFactors = FALSE
    ))
  }
  line_cols <- setdiff(names(mat), c("periode", "period_end"))
  rows <- list()
  for (i in seq_len(nrow(mat))) {
    pe <- mat$periode[[i]]
    for (lc in line_cols) {
      lab <- if (is.function(labels)) labels(lc, pe) else labels[[lc]] %||% FPA_LABEL_MECHANICAL
      rows[[length(rows) + 1]] <- data.frame(
        periode = pe, line_id = lc, montant = as.numeric(mat[[lc]][[i]]),
        evidence_label = lab %||% FPA_LABEL_MECHANICAL, stringsAsFactors = FALSE
      )
    }
  }
  do.call(rbind, rows)
}
old_variance_rows <- function(pnl, budget, volumes) {
  lines <- intersect(unique(as.character(budget$functional_label)), names(pnl))
  rows <- list()
  for (line in lines) {
    b <- budget[as.character(budget$functional_label) == line, , drop = FALSE]
    for (i in seq_len(nrow(b))) {
      p <- as.character(b$periode[[i]])
      if (!nzchar(p) || !(p %in% pnl$periode)) next
      actual <- as.numeric(pnl[[line]][pnl$periode == p][[1]])
      bud <- as.numeric(b$montant[[i]])
      variance <- actual - bud
      pct <- if (is.finite(bud) && abs(bud) > 1e-9) variance / bud else NA_real_
      rows[[length(rows) + 1L]] <- data.frame(
        periode = p, line_id = line, actual = actual, budget = bud,
        variance = variance, variance_pct = pct,
        price = NA_real_, volume = NA_real_, mix = NA_real_,
        rate = NA_real_, headcount = NA_real_, unexplained = variance,
        stringsAsFactors = FALSE
      )
    }
  }
  if (!is.null(volumes) && nrow(volumes) &&
      all(c("periode", "nuitees_budget", "tarif_budget") %in% names(volumes)) && "REV" %in% names(pnl)) {
    have <- if (length(rows)) vapply(rows, function(r) if (identical(r$line_id[[1]], "REV")) r$periode[[1]] else "", character(1)) else character(0)
    for (i in seq_len(nrow(volumes))) {
      p <- as.character(volumes$periode[[i]])
      q0 <- suppressWarnings(as.numeric(volumes$nuitees_budget[[i]]))
      p0 <- suppressWarnings(as.numeric(volumes$tarif_budget[[i]]))
      if (!nzchar(p) || !(p %in% pnl$periode) || p %in% have) next
      if (!is.finite(q0) || !is.finite(p0)) next
      actual <- as.numeric(pnl$REV[pnl$periode == p][[1]])
      bud <- q0 * p0
      variance <- actual - bud
      pct <- if (abs(bud) > 1e-9) variance / bud else NA_real_
      rows[[length(rows) + 1L]] <- data.frame(
        periode = p, line_id = "REV", actual = actual, budget = bud,
        variance = variance, variance_pct = pct,
        price = NA_real_, volume = NA_real_, mix = NA_real_,
        rate = NA_real_, headcount = NA_real_, unexplained = variance,
        stringsAsFactors = FALSE
      )
    }
  }
  if (!length(rows)) return(NULL)
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

cfg <- fpa_ensure_fixtures()
local_overlay <- file.path(dirname(cfg), "fpa-config.local.json")
if (file.exists(local_overlay)) unlink(local_overlay)
books <- fpa_run(cfg, write = FALSE, stop_on_error = FALSE, horizon_months = 18L)

# 1. Labels: same table, cell for cell.
lab_fun <- function(line, periode) if (line %in% c("GP", "OI")) FPA_LABEL_MECHANICAL else if (periode < "2026-01") FPA_LABEL_IMPORTED else FPA_LABEL_ASSUMPTION
check("P&L labels match the old cell-by-cell table", identical(fpa_label_statement(books$pnl, lab_fun), old_label_statement(books$pnl, lab_fun)))
bs_labs <- setNames(rep(FPA_LABEL_MECHANICAL, length(fpa_bs_input_ids())), fpa_bs_input_ids())
check("balance sheet labels match the old table", identical(fpa_label_statement(books$bs, bs_labs), old_label_statement(books$bs, bs_labs)))
check("engine P&L long table matches the old builder row count", nrow(books$pnl_long) == nrow(books$pnl) * (ncol(books$pnl) - 1L))
one_row <- books$pnl[1, , drop = FALSE]
check("a single month labels the same", identical(fpa_label_statement(one_row, lab_fun), old_label_statement(one_row, lab_fun)))
check("an empty matrix gives the empty table", identical(fpa_label_statement(books$pnl[0, , drop = FALSE], lab_fun), old_label_statement(books$pnl[0, , drop = FALSE], lab_fun)))

# 2. Variance: same rows before the decomposition step.
bud <- books$budget_monthly
vol <- books$decisions$volumes %||% NULL
old_v <- old_variance_rows(books$pnl, bud, vol)
new_v <- fpa_variance_build(books$pnl, bud, vol, config = NULL, status = NULL)
new_v$status <- NULL
check("variance rows match the old builder", !is.null(old_v) && nrow(old_v) > 0L && identical(new_v, old_v))
vols <- data.frame(periode = c(as.character(books$pnl$periode[[1]]), "1999-01"), nuitees_budget = c(100, 5), tarif_budget = c(80, 1))
bud_no_rev <- bud[as.character(bud$functional_label) != "REV", , drop = FALSE]
old_v2 <- old_variance_rows(books$pnl, bud_no_rev, vols)
new_v2 <- fpa_variance_build(books$pnl, bud_no_rev, vols, config = NULL, status = NULL)
new_v2$status <- NULL
check("variance rows with a volume budget match", identical(new_v2, old_v2))

# 3. A run inside a search returns the same books as a plain run.
plain <- fpa_run(cfg, write = FALSE, stop_on_error = FALSE, horizon_months = 18L, line_scale = list(REV = 1.05))
fpa_run_budget_begin(5L)
warm <- fpa_run(cfg, write = FALSE, stop_on_error = FALSE, horizon_months = 18L)
inside <- fpa_run(cfg, write = FALSE, stop_on_error = FALSE, horizon_months = 18L, line_scale = list(REV = 1.05))
n_inside <- fpa_run_budget_end()
check("a run that reuses the file reads gives the same P&L", identical(inside$pnl, plain$pnl))
check("and the same cash bridge and balance sheet", identical(inside$cash, plain$cash) && identical(inside$bs, plain$bs))
check("two distinct runs count as two engine calls", identical(n_inside, 2L))

# 4. The search: same mixes with and without the read cache, and progress reported.
config <- fpa_load_config(cfg)
ids <- fpa_enabled_assumption_ids(config)
keys <- fpa_enabled_assumptions(config)
assum <- fpa_read_assumptions(config, fpa_paths(config))
base <- fpa_scenario_base_values(assum$wide, ids)
levers <- c(
  lapply(c("REV", "COGS", "OPEX"), function(n) list(id = n, kind = "line", min = -20, max = 20, step = 5)),
  lapply(head(ids, 3), function(n) {
    k <- fpa_scenario_find(keys, n)
    list(id = n, kind = "assum", min = k$min %||% -20, max = k$max %||% 20, step = k$step %||% 1)
  })
)
pers <- as.character(books$cash$periode)
info <- fpa_objectif_open_close(fpa_year_end_info(config, books$period_status, pers), books$period_status, pers)
base_cash <- fpa_objectif_read(books, "cash_ye", info$close)
run_search <- function(progress = NULL) {
  fpa_impact_search(
    cfg, base, keys, levers,
    target = base_cash * 1.05, metric = "cash_ye", ye_month = info$close,
    other_assum = lapply(base, function(x) 0), other_lines = list(),
    tol = max(50, abs(base_cash) * 0.002), cap = 20L, horizon_months = 18L,
    progress = progress
  )
}
options(fpa.run_memo = FALSE)
t_off <- system.time(got_off <- run_search())[["elapsed"]]
options(fpa.run_memo = TRUE)
ticks <- list()
t_on <- system.time(got_on <- run_search(function(done, total) ticks[[length(ticks) + 1L]] <<- c(done, total)))[["elapsed"]]
cat(sprintf("SEARCH6 without read cache %.2f sec, with %.2f sec, runs %s\n", t_off, t_on, got_on$runs))
strip <- function(g) lapply(g$mixes, function(m) list(deltas = m$deltas, value = m$value, gap = m$gap))
check("six levers return three mixes", length(got_on$mixes) == 3L)
check("the mixes are identical with and without the read cache", identical(strip(got_on), strip(got_off)) && identical(got_on$runs, got_off$runs))
done <- vapply(ticks, function(x) x[[1]], numeric(1))
total <- vapply(ticks, function(x) x[[2]], numeric(1))
check("progress starts at zero of the plan total", length(done) >= 2L && done[[1]] == 0 && all(total == got_on$plan$total))
check("progress never goes back", all(diff(done) >= 0))
check("progress ends at the real number of engine runs", tail(done, 1) == got_on$runs && got_on$runs <= 20L)
check("a progress function that fails does not stop the search", identical(strip(run_search(function(done, total) stop("x"))), strip(got_on)))

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
