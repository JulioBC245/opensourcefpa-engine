# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# The income-statement cone still has a year when every month is actual.
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(msg, ok) {
  if (isTRUE(ok)) pass <<- pass + 1L else fail <<- fail + 1L
  cat(if (isTRUE(ok)) "PASS " else "FAIL ", msg, "\n", sep = "")
}

base <- data.frame(periode = sprintf("2025-%02d", 1:12), REV = 106000, stringsAsFactors = FALSE)
check("a closed year is the last year on the frame", identical(fpa_pnl_cone_year(base, character()), "2025"))
check("an open month past the frame falls back to the last year", identical(fpa_pnl_cone_year(base, "2026-01"), "2025"))
check("an open month inside the frame keeps that year", identical(fpa_pnl_cone_year(base, "2025-06"), "2025"))
both <- data.frame(
  periode = c(sprintf("2025-%02d", 1:12), sprintf("2026-%02d", 1:6)),
  stringsAsFactors = FALSE
)
check("an open year that the frame contains is the one drawn", identical(fpa_pnl_cone_year(both, "2026-01"), "2026"))
check("an empty frame returns no year", identical(fpa_pnl_cone_year(NULL, character()), ""))
check("an empty year is a missing date", is.na(fpa_cone_year_start("")))
check("a real year starts on 1 January", identical(fpa_cone_year_start("2026"), as.Date("2026-01-01")))
msg <- sprintf(fpa_txt("pnl_cone_closed"), "2025")
check("the closed-year sentence names the year and the voted budget", grepl("2025", msg, fixed = TRUE) && grepl("orange", msg, fixed = TRUE))

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
if (fail) quit(status = 1L)
