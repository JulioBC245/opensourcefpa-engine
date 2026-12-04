# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# The income-statement table opens on the current fiscal year.
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(msg, ok) {
  if (isTRUE(ok)) pass <<- pass + 1L else fail <<- fail + 1L
  cat(if (isTRUE(ok)) "PASS " else "FAIL ", msg, "\n", sep = "")
}

pers <- c(sprintf("2026-%02d", 1:12), sprintf("2027-%02d", 1:12), sprintf("2028-%02d", 1:10))
status <- data.frame(
  periode = pers,
  status = ifelse(pers <= "2026-10", "actual", "forecast"),
  stringsAsFactors = FALSE
)
cfg <- list(company = list(fiscal_year_end_month = 12L))
check("the 12-month window opens on the current fiscal year",
      identical(fpa_pnl_window_start(pers, cfg, status, 12L), "2026-01"))
check("the last 12 months would have started later",
      identical(pers[max(1L, length(pers) - 11L)], "2027-11"))
late <- sprintf("2028-%02d", 1:10)
check("a series that misses the fiscal year keeps its last months",
      identical(fpa_pnl_window_start(late, cfg, NULL, 12L), "2028-01"))

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
if (fail) quit(status = 1L)
