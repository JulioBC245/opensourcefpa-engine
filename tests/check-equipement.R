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

sav <- fpa_equipement_compute(120000, 104000, 4.5, 5, 8, 0, 3500)
check("savings of 3 500 match the margin identity", identical(sav$cross, 15L) && identical(sav$cash_cross, 37L) && max(abs(sav$cum_in - id$cum_in)) < 0.005)

summed <- fpa_equipement_compute(120000, 104000, 4.5, 5, 8, 2000, 1500)
check("margin 2 000 plus savings 1 500 equals margin 3 500", identical(summed$cross, id$cross) && identical(summed$cash_cross, id$cash_cross) && max(abs(summed$cum_in - id$cum_in)) < 0.005)

id0 <- fpa_equipement_compute(120000, 104000, 4.5, 5, 8, 3500, 0)
check("savings left at 0 keeps the identity", identical(id0$cross, id$cross) && eq(id0$instalment, 1938.87))

nb <- fpa_equipement_compute(120000, 104000, 4.5, 5, 8, 3500, 1500, TRUE)
nb$start_ym <- "2026-12"
b_nb <- fpa_banner("equipement", nb)
note <- fpa_screen("equip_note_cost", fpa_treso_format_money(nb$first_out), fpa_treso_format_money(nb$instalment))
check("neither has no crossing", is.null(nb$cross) && is.null(nb$cash_cross) && max(abs(nb$cum_in)) < 0.005)
check("neither stays on the template with the never headline", identical(b_nb$template, "equip_main") && identical(b_nb$headline, "\u00c9quilibre : non atteint"))
check("neither addon is the cost note and not the horizon", identical(b_nb$addon, note) && !grepl("Sur ", b_nb$addon, fixed = TRUE) && !grepl("Pay\u00e9 comptant", b_nb$addon, fixed = TRUE) && eq(nb$instalment, 1938.87))

cash <- fpa_equipement_compute(120000, 0, 4.5, 5, 0, 0, 0, TRUE)
cash$start_ym <- "2026-12"
b_cash <- fpa_banner("equipement", cash)
once <- fpa_screen("equip_note_cost_once", fpa_treso_format_money(cash$first_out))
check("a cash purchase names only the purchase-month outflow", identical(b_cash$addon, once) && eq(cash$first_out, 120000) && identical(b_cash$headline, "\u00c9quilibre : non atteint"))

zero <- fpa_equipement_compute(120000, 104000, 4.5, 5, 8, 0, 0, FALSE)
zero$start_ym <- "2026-12"
b_zero <- fpa_banner("equipement", zero)
check("a zero benefit still uses the horizon note", is.null(zero$cross) && grepl("120", b_zero$addon, fixed = TRUE) && !grepl("mois d", b_zero$addon, fixed = TRUE))

off <- list(rev = FALSE, cost = FALSE, none = FALSE)
both <- fpa_equipement_ticks(fpa_equipement_ticks(off, "rev", TRUE), "cost", TRUE)
check("revenue and savings can both be ticked", isTRUE(both$rev) && isTRUE(both$cost) && !isTRUE(both$none))
cleared <- fpa_equipement_ticks(both, "none", TRUE)
check("neither clears the other two", !isTRUE(cleared$rev) && !isTRUE(cleared$cost) && isTRUE(cleared$none))
back <- fpa_equipement_ticks(cleared, "cost", TRUE)
check("a benefit tick clears neither", isTRUE(back$cost) && !isTRUE(back$rev) && !isTRUE(back$none))

mapped <- fpa_equipement_map(list())
check("missing price, rate, margin and savings stay empty", all(is.na(c(mapped$price, mapped$rate, mapped$margin, mapped$savings))) && all(c("price", "rate", "margin", "savings") %in% mapped$missing))

cfg <- fpa_ensure_fixtures()
built <- fpa_run(cfg, write = FALSE, stop_on_error = FALSE)
ex <- fpa_equipement_map(built)
check("Exemple SAS does not receive the website equipment defaults", all(is.na(c(ex$price, ex$down, ex$rate, ex$margin, ex$savings))) && !(isTRUE(ex$price == 1200000) || isTRUE(ex$margin == 35000)))

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
