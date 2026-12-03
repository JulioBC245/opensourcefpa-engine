# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Synthèse result chart axis, and the last-year explanation when open months have nothing to compare.
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(msg, ok) {
  if (isTRUE(ok)) pass <<- pass + 1L else fail <<- fail + 1L
  cat(if (isTRUE(ok)) "PASS " else "FAIL ", msg, "\n", sep = "")
}

axis <- fpa_synth_oi_axis(c(35900, 39475))
check("fitted axis stays above zero for a 36 k€ result", axis[[1]] > 0 && axis[[1]] < 35900 && axis[[2]] > 39475)
flat <- fpa_synth_oi_axis(c(32000, 32000))
check("a flat result still gets a band around the level", flat[[1]] < 32000 && flat[[2]] > 32000 && flat[[1]] > 0)
check("an empty series does not crash", length(fpa_synth_oi_axis(numeric())) == 2L)

year <- function(y, rev) {
  data.frame(
    periode = paste0(y, "-", sprintf("%02d", 1:12)),
    REV = rev, COGS = rev * 0.35, PAYROLL = rev * 0.25, OPEX_OTHER = rev * 0.08,
    OI = rev * 0.32, NI = rev * 0.25,
    stringsAsFactors = FALSE
  )
}
pnl <- rbind(year(2024, 100000), year(2025, 106000))
status <- data.frame(periode = pnl$periode, status = "actual", stringsAsFactors = FALSE)
rows <- fpa_synth_driver_rows(pnl, status, paste0("2025-", sprintf("%02d", 1:12)))
check("a closed year explains itself against last year", nrow(rows) >= 1L && all(rows$kind == fpa_txt("synth_driver_ly")))
rev <- rows[rows$line == "REV", , drop = FALSE]
check("revenue versus last year is +72 000", nrow(rev) == 1L && abs(rev$effect[[1]] - 12 * 6000) < 1)

mixed <- year(2026, 10000)
mixed$REV[10:12] <- 4000
mixed$OI <- mixed$REV * 0.3
mixed$COGS <- mixed$REV * 0.2
st <- data.frame(periode = mixed$periode, status = c(rep("actual", 9), rep("forecast", 3)), stringsAsFactors = FALSE)
mix <- fpa_synth_driver_rows(mixed, st, mixed$periode)
check("open months inside the year stay on the closed-average reading", nrow(mix) >= 1L && !any(mix$kind == fpa_txt("synth_driver_ly")))

cat(sprintf("check-synthese-hero %d/%d\n", pass, fail))
if (fail) quit(status = 1)
