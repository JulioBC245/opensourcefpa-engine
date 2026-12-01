# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Equipment matches the website calculator. The identity inputs are test data only.
# Run from the opensourcefpa-engine root: Rscript tests/check-equipement.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
eq <- function(a, b) is.finite(a) && is.finite(b) && abs(a - b) < 0.005

id <- fpa_equipement_compute(120000, 104000, 4.5, 5, 8, 3500)
id$start_ym <- "2026-12"
check("instalment is 1 938.87", eq(id$instalment, 1938.87))
check("down payment is 16 000 and the loan is 104 000", eq(id$down, 16000) && eq(id$loan, 104000))
check("credit payback is month 15 and cash payback is month 37", identical(id$cross, 15L) && identical(id$cash_cross, 37L))
check("the horizon follows twice the term, with no 120 cap below that", identical(id$H, 120L) && identical(id$n, 60L))

b_id <- fpa_banner("equipement", id)
check("December 2026 names février 2028 and décembre 2029", grepl("f\u00e9vrier 2028", b_id$headline, fixed = TRUE) && grepl("d\u00e9cembre 2029", b_id$addon, fixed = TRUE))
check("the credit headline is month 15", grepl("mois 15", b_id$headline, fixed = TRUE))

slow <- fpa_equipement_compute(120000, 104000, 4.5, 5, 8, 1)
slow$start_ym <- "2026-12"
b_never <- fpa_banner("equipement", slow)
check("no payback within the horizon keeps the template", identical(b_never$template, "equip_main") && identical(b_id$template, "equip_main"))
check("the never headline names the real horizon", identical(b_never$headline, "\u00c9quilibre : non atteint") && grepl("120", b_never$addon, fixed = TRUE) && is.null(slow$cross))

short <- fpa_equipement_compute(120000, 104000, 4.5, 1, 0, 1)
short$start_ym <- "2026-12"
b_short <- fpa_banner("equipement", short)
check("a one-year term uses a 24-month horizon", identical(short$H, 24L) && identical(short$n, 12L))
check("a short horizon does not claim 120 months", identical(b_short$headline, "\u00c9quilibre : non atteint") && grepl("24", b_short$addon, fixed = TRUE) && !grepl("120", b_short$addon, fixed = TRUE))

late <- fpa_equipement_compute(120000, 104000, 4.5, 5, 8, 2500)
late$start_ym <- "2026-12"
b_late <- fpa_banner("equipement", late)
check("a month past 24 keeps the same headline and adds the long flag", identical(b_late$template, b_id$template) && !is.null(late$cross) && late$cross > 24L && grepl("plus de 2 ans", b_late$addon, fixed = TRUE) && grepl("mois", b_late$headline, fixed = TRUE))

mapped <- fpa_equipement_map(list())
check("missing price, rate and margin stay empty", all(is.na(c(mapped$price, mapped$rate, mapped$margin))) && all(c("price", "rate", "margin") %in% mapped$missing))

cfg <- fpa_ensure_fixtures()
built <- fpa_run(cfg, write = FALSE, stop_on_error = FALSE)
ex <- fpa_equipement_map(built)
check("Exemple SAS does not receive the website equipment defaults", all(is.na(c(ex$price, ex$down, ex$rate, ex$margin))) && !(isTRUE(ex$price == 120000) || isTRUE(ex$margin == 3500)))

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
