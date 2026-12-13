# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# A statistical series is priced from the closed months. A formula factor uses the line.
# Run from the engine root: Rscript tests/check-driver-fit-euro.R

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

x <- 1:10
y <- 100 + 2 * x
fit <- fpa_driver_fit_euro(x, y, "OPEX_OTHER")
check("fit status", identical(fit$status, "fit"))
check("fit euro is the signed ten percent gap", abs(fit$eur - (-2.2)) < 1e-8)

short <- fpa_driver_fit_euro(1:4, 1:4, "OPEX_OTHER")
check("short history stays unpriced", identical(short$status, "not_available"))
check("short history says why", grepl("huit mois", short$reason, fixed = TRUE))

wild <- fpa_driver_fit_euro(c(rep(10, 9), 10.01), 1:10 * 1e6, "REV")
check("an unstable line is not priced", identical(wild$status, "not_available") && grepl("instable", wild$reason, fixed = TRUE))

flat <- fpa_driver_fit_euro(rep(3, 10), 1:10, "REV")
check("a flat series says why", identical(flat$status, "not_available") && grepl("ne varie pas", flat$reason, fixed = TRUE))

grades <- data.frame(
  series_id = c("kwh", "qty", "kept"),
  series_name = c("kwh", "quantite", "prix"),
  target_line = c("OPEX_OTHER", "REV", "REV"),
  relation = c("independent", "part_whole", "independent"),
  impact_eur = c(NA, NA, 50),
  impact_status = c("not_available", "not_available", "engine"),
  impact_reason = c("", "", "already"),
  stringsAsFactors = FALSE
)
aligned <- data.frame(
  series_id = rep(c("kwh", "qty"), each = 10),
  driver = c(x, x),
  target = c(y, y),
  stringsAsFactors = FALSE
)
priced <- fpa_driver_price_grades(grades, aligned)
kwh <- priced[priced$series_id == "kwh", , drop = FALSE]
qty <- priced[priced$series_id == "qty", , drop = FALSE]
kept <- priced[priced$series_id == "kept", , drop = FALSE]
check("kwh is a fit", identical(kwh$impact_status, "fit") && abs(kwh$impact_eur - (-2.2)) < 1e-8)
check("quantity uses the formula line", identical(qty$impact_status, "formula") && abs(qty$impact_eur - (0.2 * mean(y))) < 1e-8)
check("an engine shock is left alone", identical(kept$impact_status, "engine") && identical(kept$impact_eur, 50))

copy <- paste(readLines("R/fpa-copy.R", encoding = "UTF-8", warn = FALSE), collapse = "\n")
check("the euro tip names both readings", grepl("droite estimée sur les mois clos", copy, fixed = TRUE))
check("a saved rejection is the past participle", grepl("Écarté. La prévision", copy, fixed = TRUE))

cat(sprintf("FIT_EURO pass=%d fail=%d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
