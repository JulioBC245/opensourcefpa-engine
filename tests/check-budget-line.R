# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Synthèse draws the voted budget. Cash uses a cash row when one exists,
# and otherwise opening cash plus voted net income.
# Run from the engine root: Rscript tests/check-budget-line.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) {
    pass <<- pass + 1L
    cat("PASS", label, "\n")
  } else {
    fail <<- fail + 1L
    cat("FAIL", label, "\n")
  }
}

long <- data.frame(
  periode = c("2026-01", "2026-01", "2026-02", "2026-02"),
  functional_label = c("NI", "OI", "NI", "OI"),
  montant = c(10, 30, 20, 40),
  stringsAsFactors = FALSE
)
cash <- data.frame(
  periode = c("2026-01", "2026-02"),
  cash_open = c(100, 110),
  cash_close = c(110, 130),
  stringsAsFactors = FALSE
)
oi <- fpa_scenario_budget_oi(long)
path <- fpa_budget_cash_path(long, cash)
check("oi months", identical(oi$periode, c("2026-01", "2026-02")))
check("oi amounts", identical(oi$OI, c(30, 40)))
check("cash is derived", isTRUE(path$derived[[1]]) && isTRUE(path$derived[[2]]))
check("cash equals open plus net income", identical(path$value, c(110, 130)))

stated <- data.frame(
  periode = c("2026-02", "2026-01"),
  functional_label = c("CASH_CLOSE", "CASH"),
  montant = c(520, 500),
  stringsAsFactors = FALSE
)
got <- fpa_budget_cash_path(stated, cash)
check("stated cash is not derived", !isTRUE(got$derived[[1]]))
check("stated cash keeps the row order by month", identical(got$periode, c("2026-01", "2026-02")))
check("stated cash uses the cash row", identical(got$value, c(500, 520)))

parts <- data.frame(
  periode = c("2026-01", "2026-01", "2026-02", "2026-02"),
  functional_label = c("REV", "COGS", "REV", "COGS"),
  montant = c(100, 40, 80, 30),
  stringsAsFactors = FALSE
)
built <- fpa_budget_cash_path(parts, cash)
check("parts become operating result", identical(built$value, c(160, 210)))
check("parts path is derived", isTRUE(built$derived[[1]]))

none <- fpa_budget_cash_path(data.frame(periode = "2026-01", functional_label = "TAX", montant = 1), cash)
check("tax alone is not a cash path", is.null(none))

src <- paste(readLines("app.R", encoding = "UTF-8", warn = FALSE), collapse = "\n")
check("toggle defaults on", grepl('checkboxInput\\("synth_show_budget".*value = TRUE', src))
check("orange dashed budget line", grepl('#e67e22".*dash = "dash"', src) || grepl('"#e67e22", width = 2, dash = "dash"', src))
check("derived legend key", grepl("synth_budget_derived", src))

copy <- paste(readLines("R/fpa-copy.R", encoding = "UTF-8", warn = FALSE), collapse = "\n")
check("derived sentence", grepl("dérivé du budget du compte de résultat", copy, fixed = TRUE))

cat(sprintf("BUDGET_LINE pass=%d fail=%d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
