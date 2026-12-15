# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# A 10% revenue rise on open months. The cash gap equals the result and the
# working-capital timing. Closed months stay put. The base frame is not changed.
# Run from the engine root: Rscript tests/check-cash-trace.R
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

lines <- c("REV", "OTHER_OP_INC", "COGS", "PAYROLL", "OPEX_OTHER", "D_A", "FIN", "EXCEP", "TAX")
book <- function() {
  pnl <- data.frame(periode = c("2026-11", "2026-12", "2027-01"), stringsAsFactors = FALSE)
  for (id in lines) pnl[[id]] <- 0
  pnl$REV <- c(100, 200, 200)
  pnl$COGS <- c(40, 80, 80)
  pnl$TAX <- c(15, 30, 30)
  fpa_pnl_derive(pnl)
}
assum <- data.frame(
  periode = "2026-11", dso = 31, dpo = 31, dio = 31, taux.impot = 0.25,
  stringsAsFactors = FALSE
)
cfg <- list(mechanisms = list(
  variable_cost_pct_or_unit = TRUE,
  effective_tax_rate = TRUE,
  dso_dpo_dio = TRUE
))
actual <- "2026-11"
raw <- book()
tr <- fpa_cash_plus10_trace(raw, assum, cfg, actual)

check("closed month stays at zero",
      isTRUE(all(abs(tr[1, c("rev_gap", "cogs_gap", "tax_gap", "ni_gap", "ar_cash", "inv_cash", "ap_cash", "month_cash")]) < 1e-8)))
check("December revenue gap is 20 and purchases follow",
      abs(tr$rev_gap[[2]] - 20) < 1e-8 && abs(tr$cogs_gap[[2]] - 8) < 1e-8)
check("December tax gap is the extra 25 percent",
      abs(tr$tax_gap[[2]] - 3) < 1e-8 && abs(tr$ni_gap[[2]] - 9) < 1e-8)
check("December cash is profit minus the extra receivable",
      abs(tr$ar_cash[[2]] - (-20)) < 1e-8 && abs(tr$ap_cash[[2]] - 8) < 1e-8 &&
        abs(tr$inv_cash[[2]] - (-8)) < 1e-8 && abs(tr$month_cash[[2]] - (-11)) < 1e-8)
check("January keeps the extra stock, so only profit moves cash",
      abs(tr$ar_cash[[3]]) < 1e-8 && abs(tr$month_cash[[3]] - 9) < 1e-8 && abs(tr$cash_gap[[3]] - (-2)) < 1e-8)
check("cumulative cash equals the sum of profit and working capital",
      abs(tr$cash_gap[[nrow(tr)]] - sum(tr$ni_gap + tr$ar_cash + tr$inv_cash + tr$ap_cash)) < 1e-6)
check("the base frame is unchanged", identical(raw, book()))
check("VAT is not modelled", identical(attr(tr, "vat"), FALSE))

cfg_flat <- cfg
cfg_flat$mechanisms$variable_cost_pct_or_unit <- FALSE
flat <- fpa_cash_plus10_trace(book(), assum, cfg_flat, actual)
check("purchases stay put when the variable-cost rule is off",
      abs(flat$cogs_gap[[2]]) < 1e-8 && abs(flat$ni_gap[[2]] - 15) < 1e-8 && abs(flat$month_cash[[2]] - (-5)) < 1e-8)

cfg_notax <- cfg
cfg_notax$mechanisms$effective_tax_rate <- FALSE
notax <- fpa_cash_plus10_trace(book(), assum, cfg_notax, actual)
check("tax stays put when the tax rule is off",
      abs(notax$tax_gap[[2]]) < 1e-8 && abs(notax$ni_gap[[2]] - 12) < 1e-8)

cfg_nodays <- cfg
cfg_nodays$mechanisms$dso_dpo_dio <- FALSE
nodays <- fpa_cash_plus10_trace(book(), assum, cfg_nodays, actual)
check("with no day counts, cash is the profit gap alone",
      abs(nodays$ar_cash[[2]]) < 1e-8 && abs(nodays$month_cash[[2]] - nodays$ni_gap[[2]]) < 1e-8)

cat(pass, "pass", fail, "fail\n")
if (fail > 0) quit(status = 1)
