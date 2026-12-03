# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Matières (copper) card against the website formula. The fixture is written by running the
# website copperScenario.ts COPPER_COMPUTE_JS in node (tests/parity/matieres-web.json); the inputs are test data.
# Run from the opensourcefpa-engine root: Rscript tests/check-matieres-parity.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
same <- function(a, b, tol = 1e-6) {
  a <- as.numeric(unlist(a))
  b <- as.numeric(unlist(b))
  length(a) == length(b) && all(abs(a - b) < tol)
}

fx <- jsonlite::fromJSON("tests/parity/matieres-web.json", simplifyVector = FALSE)
euro <- c("CA", "mat", "cu", "other", "gm", "opex", "ebitda", "CA2", "mat2", "cu2", "other2", "gm2", "opex2", "ebitda2", "dCost", "dRev", "dEbitda", "dMonth")
for (name in names(fx$cases)) {
  cs <- fx$cases[[name]]
  ip <- cs$input
  w <- cs$res
  r <- fpa_copper_compute(ip$ca, ip$matPct, ip$copperTonnes, ip$otherCogsPct, ip$opexPct, ip$dPricePct, ip$passPct, ip$eurPerTonne)
  check(paste(name, "P&L lines today and after, whole euros"), same(r[euro], w[euro], 0.5))
  check(paste(name, "margins, lift and copper share"), same(c(r$m1, r$m2, r$lift, r$cuShare), c(w$m1, w$m2, w$lift, w$cuShare), 1e-9))
  check(paste(name, "margin gap text"), identical(fpa_copper_point_text(r$m2 - r$m1, "fr"), cs$m1fr) && identical(fpa_copper_point_text(r$m2 - r$m1, "en"), cs$m1en))
  check(paste(name, "table ties out"), identical(r$CA2 - r$CA, r$dRev) || abs((r$CA2 - r$CA) - r$dRev) <= 1)
}

site <- fx$cases$site_default$res
check("site example: +5 %, 20 % passed on, EBITDA -25 469 €", identical(as.numeric(site$dEbitda), -25469))

cat(sprintf("\ncheck-matieres-parity: %d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
