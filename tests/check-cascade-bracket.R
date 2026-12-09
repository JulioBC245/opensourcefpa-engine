# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# A target between two coarse probes must be found. The old walk stopped at the
# probe nearest zero and never crossed to the far side of the target.
# Run from the opensourcefpa-engine root: Rscript tests/check-cascade-bracket.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

original_run <- fpa_scenario_run
fpa_scenario_run <- function(config_path, base_values, deltas = list(), line_deltas = list(), keys = NULL, horizon_months = NULL) {
  budget <- getOption("fpa.run_budget")
  if (is.environment(budget)) {
    key <- fpa_run_budget_key(config_path, deltas, line_deltas, horizon_months)
    if (exists(key, budget$cache, inherits = FALSE)) return(budget$cache[[key]])
    if (budget$n >= budget$cap) return(NULL)
    budget$n <- budget$n + 1L
  }
  val <- function(x, n) if (is.null(x[[n]])) 0 else x[[n]]
  # One percent of revenue moves year-end cash by 507 632 in the opposite direction.
  v <- 133019249 - 507632 * val(line_deltas, "REV") - 1980751 * val(line_deltas, "COGS")
  res <- list(cash = data.frame(periode = "2026-12", cash_close = v))
  if (is.environment(budget)) budget$cache[[key]] <- res
  res
}
lev <- function(id, kind, min, max, step) list(id = id, kind = kind, min = min, max = max, step = step)
pool <- list(lev("REV", "line", -20, 20, 1), lev("COGS", "line", -20, 20, 1))
got <- fpa_impact_search(
  "fixture", list(), NULL, pool, 135000000, "cash_ye", "2026-12",
  tol = 80000, rank = c("line:REV", "line:COGS")
)
d <- suppressWarnings(as.numeric(got$deltas$lines$REV))
cat(sprintf("REV delta %s value %s gap %s runs %s stop %s\n", d, got$value, got$gap, got$runs, got$stop))
check("the revenue move lands near -4 percent, not at -1", is.finite(d) && d <= -3 && d >= -5)
check("the result is within 80 000 of 135 000 000", is.finite(got$value) && abs(got$value - 135000000) <= 80000)
check("the search stays inside 20 calculations", is.finite(got$runs) && got$runs <= 20 && got$runs >= 1)
rev_sign <- got$signs[["line:REV"]]
check(
  "plus 1 percent lowers cash and minus 1 percent raises it",
  !is.null(rev_sign) && is.finite(rev_sign$plus) && is.finite(rev_sign$minus) && rev_sign$plus < 0 && rev_sign$minus > 0
)
check("a hit says which lever was used and why it stopped", identical(got$stop, "hit") && identical(got$used, "line:REV"))
check("the first ranked lever wins even when a later lever is closer", is.null(got$deltas$lines$COGS) || !is.finite(got$deltas$lines$COGS))

fpa_scenario_run <- original_run
base <- list(
  wc = list(AR = c("2026-12" = 100), AP = c("2026-12" = 40), INV = c("2026-12" = 20)),
  pnl = data.frame(periode = c("2026-11", "2026-12"), TAX = c(5, 5))
)
case <- list(
  wc = list(AR = c("2026-12" = 130), AP = c("2026-12" = 55), INV = c("2026-12" = 28)),
  pnl = data.frame(periode = c("2026-11", "2026-12"), TAX = c(5, 9))
)
parts <- fpa_impact_cash_parts(base, case, "2026-12")
check("receivables bind 30, payables release 15, stock binds 8, tax binds 4",
  identical(parts$ar, -30) && identical(parts$ap, 15) && identical(parts$inv, -8) && identical(parts$tax, -4))

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
