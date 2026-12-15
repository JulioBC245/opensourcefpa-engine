# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Headcount with a strong correlation that has not passed the tests gets a
# hollow check. A proved headcount, a reversed headcount, and every other
# series keep the usual mark. Run: Rscript tests/check-headcount-mark.R
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

check("headcount r 0.76 without a pass is hollow",
      isTRUE(fpa_drv_headcount_hollow("effectif", "src-sort-16__effectif", 0.7637, FALSE)))
check("the same series once proved keeps the full check",
      isFALSE(fpa_drv_headcount_hollow("effectif", "src-sort-16__effectif", 0.7637, TRUE)))
check("a reversed headcount is not this mark",
      isFALSE(fpa_drv_headcount_hollow("effectif", "src-sort-11__effectif", -0.677, FALSE)))
check("a weak headcount is not this mark",
      isFALSE(fpa_drv_headcount_hollow("effectif", "src__effectif", 0.4, FALSE)))
check("another series at r 0.90 is unchanged",
      isFALSE(fpa_drv_headcount_hollow("heures_machine", "src-sort-12__heures_machine", 0.90, FALSE)))
check("average cost is not headcount",
      isFALSE(fpa_drv_headcount_hollow("cout_moyen", "src-sort-16__cout_moyen", 0.91, FALSE)))

cat(pass, "pass", fail, "fail\n")
if (fail > 0) quit(status = 1)
