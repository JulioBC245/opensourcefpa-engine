# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Open months keep the last closed depreciation and add new capex on top.
# Run from the opensourcefpa-engine root: Rscript tests/check-da-runrate.R
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
near <- function(a, b) is.finite(a) && is.finite(b) && abs(a - b) <= 1

ids <- fpa_pnl_input_ids()
book <- function(periods, da) {
  out <- data.frame(periode = periods, stringsAsFactors = FALSE)
  for (id in ids) out[[id]] <- 0
  out$D_A <- da
  fpa_pnl_derive(out)
}
extra <- c("2026-11" = 100714, "2026-12" = 100714)
pnl <- book(c("2026-10", "2026-11", "2026-12"), c(2513888, 0, 100714))
out <- fpa_pnl_apply_da_runrate(pnl, "2026-10", extra, c("2026-11", "2026-12"))
check("October depreciation stays 2513888", near(out$D_A[[1]], 2513888))
check("An empty November becomes the run-rate plus capex", near(out$D_A[[2]], 2513888 + 100714))
check("A capex-only December is raised to the same total", near(out$D_A[[3]], 2513888 + 100714))
check("November operating result falls by the depreciation added", near(out$OI[[2]], pnl$OI[[2]] - (2513888 + 100714)))

held <- book(c("2026-10", "2026-11"), c(2513888, 2513888 + 100714))
held2 <- fpa_pnl_apply_da_runrate(held, "2026-10", extra, "2026-11")
check("A month already at the total is not raised again", near(held2$D_A[[2]], 2513888 + 100714))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail) quit(status = 1)
