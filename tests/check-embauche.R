# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Hiring matches the website calculator. The demo inputs are test data only.
# Run from the opensourcefpa-engine root: Rscript tests/check-embauche.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
eq <- function(a, b) is.finite(a) && is.finite(b) && abs(a - b) < 0.005
at <- function(res, month) res[[month + 1L]]

r1 <- fpa_embauche_compute(42000, 41, 4, 12000)
check("landing annual cost 59 220", eq(r1$annual_cost, 59220))
check("landing monthly cost 4 935", eq(r1$monthly_cost, 4935))
check("landing salary 3 500 and charges 1 435", eq(r1$salary_month, 3500) && eq(r1$charges_month, 1435))
check("641 plus 645 equals the monthly cost", eq(r1$salary_month + r1$charges_month, r1$monthly_cost))
check("annual 641 plus 645 equals the annual cost", eq(r1$salary_year + r1$charges_year, r1$annual_cost))
check("month-1 margin 3 000", eq(at(r1$margin, 1), 3000))
check("payback month 3 and balance 3 195", identical(r1$payback, 3L) && eq(at(r1$cum, 3), 3195))
check("month-24 balance 151 560", eq(r1$end_balance, 151560))
check("cumulative cost is 24 times the monthly cost", eq(at(r1$cum_cost, 24), r1$monthly_cost * 24))

r_save <- fpa_embauche_compute(42000, 41, 4, 6000)
check("savings 6 000 pays back at month 9", identical(r_save$payback, 9L))
r_none <- fpa_embauche_compute(42000, 41, 4, 0)
check("margin 0 never pays back", is.null(r_none$payback) && eq(r_none$end_balance, -118440))
check("kind none contributes nothing", eq(fpa_embauche_value_of("none", 12000, 6000), 0))
check("kind rev uses the margin and kind cost uses the savings", eq(fpa_embauche_value_of("rev", 12000, 6000), 12000) && eq(fpa_embauche_value_of("cost", 12000, 6000), 6000))

early <- fpa_embauche_default_start(as.POSIXct("2026-12-01 12:00:00", tz = "Europe/Paris"))
late <- fpa_embauche_default_start(as.POSIXct("2026-12-16 12:00:00", tz = "Europe/Paris"))
check("a Paris day on or before the 15th stays in the month", identical(early, "2026-12"))
check("a Paris day after the 15th moves to the next month", identical(late, "2027-01"))
ticks <- fpa_embauche_slider_months("2026-11", 18)
check("the start slider has 18 months", length(ticks) == 18L && identical(ticks[[1]], "2026-11") && identical(ticks[[18]], "2028-04"))

fy <- fpa_embauche_fy_impact(r1, "2026-12")
check("December 2026 start puts one month in 2026", identical(fy$cur$year, 2026L) && identical(fy$cur$months, 1L) && eq(fy$cur$net, -1935))
check("2027 holds 12 months and 2028 holds the remaining 11", identical(fy[["next"]]$months, 12L) && identical(fy$rest$months, 11L))
check("the year split uses the same month amounts as the curve", eq(fy$cur$net + fy[["next"]]$net + fy$rest$net, r1$end_balance))

sug <- fpa_embauche_suggest(42000, 41, 4, 12000, "2026-11")
check("the suggestion for the landing inputs is the earliest month", identical(sug$month, "2026-11") && eq(sug$win_out, -66780))
check("a tie keeps the earliest tick", identical(sug$ticks[[which.min(sug$outs)]], sug$month))
later_only <- fpa_embauche_suggest(42000, 41, 4, 3000, "2026-11")
check("a margin below the cost suggests the first month outside the window", identical(later_only$month, "2027-11"))

g <- fpa_embauche_chart_geom(r1)
check("the chart marker sits on the payback month", isTRUE(g$marker$crossed) && identical(g$marker$month, 3L))
g0 <- fpa_embauche_chart_geom(r_none)
check("no payback marks month 24", !isTRUE(g0$marker$crossed) && identical(g0$marker$month, 24L))

cfg <- fpa_ensure_fixtures()
built <- fpa_run(cfg, write = FALSE, stop_on_error = FALSE)
mapped <- fpa_embauche_map(built)
check("Exemple SAS leaves gross, rate and margin empty", all(is.na(c(mapped$gross, mapped$rate, mapped$margin, mapped$savings))) && !nzchar(mapped$kind))
check("Exemple SAS does not use the website hire defaults", !(isTRUE(mapped$gross == 42000) || isTRUE(mapped$rate == 41) || isTRUE(mapped$margin == 12000)))
check("the payroll hint is 25 000 for 2025", eq(mapped$hint_payroll, 25000) && identical(mapped$hint_year, "2025"))
check("the margin hint comes from 2025 revenue and purchases", eq(mapped$hint_margin_rate, 0.65))
check("missing payroll leaves no hint and no cost", all(is.na(fpa_embauche_map(list(pnl = data.frame(periode = "2025-01", REV = 10)))$hint_payroll)))

r1$start_ym <- "2026-12"
b1 <- fpa_banner("embauche", r1)
b0 <- fpa_banner("embauche", r_none)
unset <- r1
unset$payback <- NULL
unset$kind_unset <- TRUE
bu <- fpa_banner("embauche", unset)
check("one hire headline template", identical(b1$template, "hire_main") && identical(b0$template, b1$template) && identical(bu$template, b1$template))
check("payback names the calendar month", identical(b1$headline, "\u00c9quilibre : mois 3 \u00b7 f\u00e9vrier 2027") && !nzchar(b1$addon))
check("no payback keeps the template and adds a note", identical(b0$headline, "\u00c9quilibre : non atteint") && nzchar(b0$addon))
check("an unset kind is a labelled add-on", identical(bu$headline, b0$headline) && nzchar(bu$addon) && !identical(bu$addon, b0$addon))

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
