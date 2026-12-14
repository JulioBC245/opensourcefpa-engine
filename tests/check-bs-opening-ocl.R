# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# An opening other-liability stock larger than the payroll accrual stays on the
# balance sheet. It does not move cash, and assets still equal liabilities.
# Run from the opensourcefpa-engine root: Rscript tests/check-bs-opening-ocl.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

periods <- c("2026-01", "2026-02", "2026-03")
pnl <- data.frame(
  periode = periods, REV = 1000, COGS = 200, OPEX_OTHER = 100, PAYROLL = 300,
  NI = c(50, 60, 70), D_A = c(10, 10, 10), stringsAsFactors = FALSE
)
cfg <- list(mechanisms = list(dso_dpo_dio = TRUE))
assum <- data.frame(periode = periods, dso = 0, dpo = 0, dio = 0, stringsAsFactors = FALSE)
none <- setNames(rep(0, length(periods)), periods)
debt <- list(draw = none, repay = none, break_cost = none, net = none)

build <- function(opening) {
  wc <- fpa_build_wc(pnl, assum, cfg, opening)
  rel <- fpa_wc_opening_release(wc, periods, opening)
  tot <- fpa_wc_cash_impact(wc, periods, opening)
  cash <- fpa_build_cash_bridge(pnl, tot - rel, none, debt$net, opening[["CASH"]], rel)
  list(wc = wc, cash = cash, bs = fpa_build_bs(pnl, wc, cash, none, debt, opening))
}

statutory <- c(CASH = 20000, AR = 0, AP = 0, INV = 0, OTHER_CL = 26849, PPE = 40000,
  EQUITY = 33151, ST_DEBT = 0, LT_DEBT = 0, OTHER_CA = 0, OTHER_LIAB = 0)
check("the opening balance balances", isTRUE(fpa_bs_balance_check(as.list(statutory))$ok))
a <- build(statutory)
accrual <- unname(a$wc$OTHER_CL)
check("the balance sheet balances every month", isTRUE(fpa_assert_identity(a$bs)$ok))
check("January keeps the whole opening stock", abs(a$bs$OTHER_CL[[1]] - 26849) < 0.01)
check("later months add only the accrual's own movement",
  all(abs(a$bs$OTHER_CL - (26849 - accrual[[1]] + accrual)) < 0.01))
check("that stock is not released into the first month", abs(a$cash$wc_opening_release[[1]]) < 0.01)

paid <- statutory[names(statutory) != "OTHER_CL"]
paid[["EQUITY"]] <- 60000
b <- build(paid)
check("cash is the same with or without the statutory stock",
  all(abs(a$cash$cash_close - b$cash$cash_close) < 0.01))

match <- statutory
match[["OTHER_CL"]] <- accrual[[1]]
match[["EQUITY"]] <- 60000 - accrual[[1]]
m <- build(match)
check("an opening that is the accrual adds nothing", all(abs(m$bs$OTHER_CL - m$wc$OTHER_CL) < 0.01) &&
  isTRUE(fpa_assert_identity(m$bs)$ok))

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
