# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# An empty income statement must not throw inside the cash bridge.
# Run from the opensourcefpa-engine root: Rscript tests/check-empty-bridge.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

empty <- data.frame(periode = character(0), NI = numeric(0), D_A = numeric(0), stringsAsFactors = FALSE)
none <- setNames(numeric(0), character(0))
built <- tryCatch(
  fpa_build_cash_bridge(empty, none, none, none, opening_cash = 100),
  error = function(e) e
)
check("an empty statement returns a bridge", !inherits(built, "error") && is.data.frame(built))
check("the empty bridge has no rows", !inherits(built, "error") && nrow(built) == 0L)

one <- data.frame(periode = "2026-01", NI = 10, D_A = 2, stringsAsFactors = FALSE)
row <- fpa_build_cash_bridge(
  one,
  setNames(3, "2026-01"),
  setNames(4, "2026-01"),
  setNames(5, "2026-01"),
  opening_cash = 100
)
check("one month opens on the stated cash", abs(row$cash_open[[1]] - 100) < 1e-6)
check("one month closes on the bridge", abs(row$cash_close[[1]] - (100 + 10 + 2 + 3 - 4 + 5)) < 1e-6)

debt <- list(draw = none, repay = none, break_cost = none)
sheet <- tryCatch(
  fpa_build_bs(empty, NULL, built, none, debt, opening = list()),
  error = function(e) e
)
check("an empty statement returns a balance sheet", !inherits(sheet, "error") && is.data.frame(sheet))
check("the empty balance sheet has no rows", !inherits(sheet, "error") && nrow(sheet) == 0L)

cat(sprintf("RESULT passed=%d failed=%d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
