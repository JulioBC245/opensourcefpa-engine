# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Open months take the stated tax rate. A closed month that already has tax keeps it.
# Run from the opensourcefpa-engine root: Rscript tests/check-tax-rate.R
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
near <- function(a, b) is.finite(a) && is.finite(b) && abs(a - b) <= 1

ids <- fpa_pnl_input_ids()
book <- function(periods, oi, fin, excep, tax) {
  out <- data.frame(periode = periods, stringsAsFactors = FALSE)
  for (id in ids) out[[id]] <- 0
  out$REV <- oi
  out$OI <- oi
  out$FIN <- fin
  out$EXCEP <- excep
  out$TAX <- tax
  out$NI <- oi - fin - excep - tax
  out
}
wide <- data.frame(
  periode = c("2026-10", "2026-11", "2026-12"),
  taux.impot = c(0.21, 0.21, 0.21),
  stringsAsFactors = FALSE
)
cfg <- list(mechanisms = list(effective_tax_rate = TRUE))
pnl <- book(
  c("2026-10", "2026-11", "2026-12"),
  c(7711356, 9590269, 11548300),
  c(331434, 0, 0),
  c(0, 0, 0),
  c(1549784, 6784612, 7195798)
)
out <- fpa_pnl_apply_tax(pnl, wide, cfg, c("2026-11", "2026-12"))
check("October tax stays the imported amount", near(out$TAX[[1]], 1549784))
check("November tax is 21 percent of operating result", near(out$TAX[[2]], 9590269 * 0.21))
check("December tax is 21 percent of operating result", near(out$TAX[[3]], 11548300 * 0.21))
check("November net income follows the new tax", near(out$NI[[2]], 9590269 - 9590269 * 0.21))

kept <- fpa_pnl_apply_tax(pnl, wide, cfg)
check("Without an open-month list, a non-zero tax is kept", near(kept$TAX[[2]], 6784612))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail) quit(status = 1)
