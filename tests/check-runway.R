# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Cash runway matches the website calculator, and the mapper does not invent figures.
# Run from the opensourcefpa-engine root: Rscript tests/check-runway.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
eq <- function(a, b) is.finite(a) && is.finite(b) && abs(a - b) < 0.005

comp <- function(bank, flow, floor, dso_cur, dso_new, sales) {
  fpa_treso_compute(bank, flow, floor, dso_cur, dso_new, sales)
}

# T1
r1 <- comp(50000, -8000, 10000, 45, 45, 100000)
check("T1 month-end cash 42 000 to 2 000", all(vapply(seq_along(c(42000, 34000, 26000, 18000, 10000, 2000)), function(i) eq(r1$cash[[i + 1]], c(42000, 34000, 26000, 18000, 10000, 2000)[[i]]), logical(1))))
check("T1 equal to the floor at month 5, below at month 6", eq(r1$cash[[6]], 10000) && r1$cash[[7]] < 10000)
check("T1 runway month 6, nothing released", identical(r1$month, 6L) && eq(r1$release, 0))

# T2
r2 <- comp(50000, -8000, 10000, 45, 30, 100000)
check("T2 release 50 000, start 100 000", eq(r2$release, 50000) && eq(r2$start, 100000))
check("T2 12 000 after 11 months, 4 000 after 12, runway month 12", eq(r2$cash[[12]], 12000) && eq(r2$cash[[13]], 4000) && identical(r2$month, 12L))
check("T2 current days still give month 6", identical(r2$before, 6L))
check("T2 the lever does not change the monthly flow", eq(r2$cash[[3]] - r2$cash[[2]], r2$flow) && eq(r2$flow, -8000))

# T3
r3 <- comp(50000, 2000, 10000, 45, 45, 100000)
check("T3 flow +2 000: no date", is.null(r3$month) && isTRUE(r3$never) && !isTRUE(r3$already))
check("T3 French headline", identical(fpa_copy$runway_never[["fr"]], "Pas de passage sous le seuil à ce rythme"))
check("flow 0 also has no date", isTRUE(comp(50000, 0, 10000, 45, 45, 100000)$never))

r4 <- comp(5000, -8000, 10000, 45, 45, 100000)
check("start below the floor: month 0", identical(r4$month, 0L) && isTRUE(r4$already))
r5 <- comp(5000, -8000, 10000, 45, 30, 100000)
check("a release can lift a start that was below", identical(r5$month, 6L) && !isTRUE(r5$already))
check("longer days tie up 50 000", eq(comp(50000, -8000, 10000, 45, 60, 100000)$release, -50000))

brute <- function(bank, flow, floor, dso_cur, dso_new, sales) {
  c0 <- function(v) fpa_treso_cents(v)
  start <- c0(bank) + c0(sales * dso_cur / 30) - c0(sales * dso_new / 30)
  if (start < c0(floor)) return(0L)
  fc <- c0(flow)
  if (fc >= 0) return(NULL)
  for (t in 1:100000) if (start + t * fc < c0(floor)) return(as.integer(t))
  NULL
}

for (bank in c(0, 12345.67, 50000)) {
  for (flow in c(-8000, -333.33, 0, 2000)) {
    for (floor in c(0, 10000)) {
      for (pair in list(c(45, 45), c(45, 30), c(45, 60), c(0, 0))) {
        for (sales in c(0, 100000, 77777.77)) {
          r <- comp(bank, flow, floor, pair[[1]], pair[[2]], sales)
          tag <- paste(bank, flow, floor, pair[[1]], pair[[2]], sales)
          check(paste("runway month", tag), identical(r$month, brute(bank, flow, floor, pair[[1]], pair[[2]], sales)))
          check(paste("identities", tag), eq(r$release, r$ar_cur - r$ar_new) && eq(r$start, r$bank + r$release))
          check(paste("AR", tag), eq(r$ar_cur, fpa_treso_cents(sales * pair[[1]] / 30) / 100))
          check(paste("cash path", tag), all(abs(r$cash - (r$start + seq(0, r$n) * r$flow)) < 0.005))
          check(paste("table length", tag), r$n >= 12 && r$n <= 120)
          g <- fpa_treso_chart_geom(r)
          same_m <- (is.null(g$point$month) && is.null(r$month)) || (!is.null(g$point$month) && !is.null(r$month) && identical(as.integer(g$point$month), as.integer(r$month)))
          ok_point <- same_m || (isTRUE(r$never) && identical(g$point$kind, "never"))
          check(paste("chart point", tag), ok_point)
        }
      }
    }
  }
}

g1 <- fpa_treso_chart_geom(r1)
check("T1 point is month 6 at a burn of 8 000", identical(g1$point$kind, "runway") && identical(g1$point$month, 6L) && eq(g1$point$burn, 8000))
check("T1 time axis is 12 months", eq(g1$x_max, 12))
land <- comp(50000, -8000, 10000, 45, 40, 100000)
check("first-load offset: 40 days frees 16 666.67 and month 8", eq(land$release, 16666.67) && identical(land$month, 8L) && identical(land$before, 6L))
check("offset constant is -5", identical(FPA_TRESO_DSO_OFFSET, -5))

blank <- fpa_treso_map(list())
check("empty source has no runway inputs", all(is.na(c(blank$bank, blank$flow, blank$sales, blank$dso_cur, blank$floor))) && identical(blank$floor_from, "missing"))
check("empty source does not use the website examples", !(isTRUE(blank$bank == 50000) || isTRUE(blank$flow == -8000) || isTRUE(blank$floor == 10000) || isTRUE(blank$sales == 100000)))
no_cash <- fpa_treso_map(list(opening = c(AR = 10), config = list(mechanisms = list(dso_dpo_dio = TRUE))))
check("no opening CASH leaves the bank empty", is.na(no_cash$bank) && is.na(no_cash$dso_cur))
open_only <- fpa_treso_map(list(opening = c(CASH = 50000)))
check("opening CASH is used only when there is no close", eq(open_only$bank, 50000) && identical(open_only$bank_from, "open") && is.na(open_only$flow))

cfg <- fpa_ensure_fixtures()
built <- fpa_run(cfg, write = FALSE, stop_on_error = FALSE)
mapped <- fpa_treso_map(built)
check("fixture opening cash is 50 000", eq(mapped$opening_cash, 50000))
check("fixture DSO is 45", eq(mapped$dso_cur, 45))
check("fixture closed month is 2025-12", identical(mapped$period, "2025-12"))
check("fixture sales are not the website 100 000", is.finite(mapped$sales) && abs(mapped$sales - 100000) > 1)
if (identical(mapped$period, "2025-12")) check("fixture December 2025 revenue is 111 500", eq(mapped$sales, 111500))
check("unset floor suggests one month of payroll plus external charges", identical(mapped$floor_from, "suggestion") && eq(mapped$floor, 33000) && identical(mapped$period, "2025-12"))
floor_hint <- fpa_screen("runway_floor_suggestion", fpa_treso_format_money(mapped$floor))
check("the floor hint states the rule and then the amount", grepl("1 mois de co", floor_hint, fixed = TRUE) && grepl("33", floor_hint, fixed = TRUE) && grepl("\u20ac", floor_hint, fixed = TRUE))
check("the floor helper still returns 0 when the key is absent", identical(fpa_cash_floor_read(built$config), 0))
check("10 000 is not substituted for the suggestion", !eq(mapped$floor, 10000))
website <- c(50000, -8000, 10000, 45, 100000)
got <- c(mapped$bank, mapped$flow, mapped$floor, mapped$dso_cur, mapped$sales)
check("fixture prefill is not the website example row", !all(abs(got - website) < 0.01))

st <- data.frame(periode = c("2025-10", "2025-11", "2025-12"), status = c("actual", "actual", "actual"), stringsAsFactors = FALSE)
cash_f <- data.frame(periode = st$periode, delta_cash = c(10, 20, 30), cash_close = c(1, 2, 3), stringsAsFactors = FALSE)
ch <- fpa_treso_flow_choices(cash_f, st)
check("last flow is the last closed month", eq(ch$last$value, 30) && identical(ch$last$months, "2025-12"))
check("three closed months average to 20", eq(ch$m3$value, 20) && !isTRUE(ch$m3$short))
short <- fpa_treso_flow_choices(cash_f[1:2, ], st[1:2, ])
check("a short six-month window says so", isTRUE(short$m6$short) && identical(short$m6$n, 2L) && eq(short$m6$value, 15))
later <- fpa_treso_bank_choice(100, "2025-12", 50, "2026-01-15", 0)
check("a later declared balance is the default", identical(later$default, "declared") && isTRUE(later$show_toggle))
older <- fpa_treso_bank_choice(100, "2025-12", 50, "2025-11-01", 0)
check("an older declared balance stays behind the close", identical(older$default, "close") && isTRUE(older$show_toggle))
none <- fpa_treso_bank_choice(100, "2025-12", NA, "", 0)
check("no declared balance means no toggle", !isTRUE(none$show_toggle) && identical(none$default, "close"))
dso_dir <- tempfile("dso")
dir.create(dso_dir)
dso_path <- file.path(dso_dir, "dso-history.csv")
wide <- data.frame(periode = "2025-12", dso = 45, stringsAsFactors = FALSE)
empty_look <- fpa_treso_dso_lookup(NULL, "2025-12", NULL, FALSE, dso_path)
check("no csv and no parameters stay empty", identical(empty_look$source, "manual") && !is.finite(empty_look$value))
param_look <- fpa_treso_dso_lookup(NULL, "2025-12", wide, TRUE, dso_path)
check("parameters fill DSO when the csv is absent", identical(param_look$source, "param") && eq(param_look$value, 45))
check("the estimate is 45 days and is not the field", eq(fpa_treso_dso_estimate(45000, 30000), 45))
fpa_treso_dso_save(dso_path, "2025-11", 40, "a")
fpa_treso_dso_save(dso_path, "2025-12", 42, "b")
fpa_treso_dso_save(dso_path, "2025-12", 44, "c")
saved <- fpa_treso_dso_read(dso_path)
check("csv create then update keeps one row per month", nrow(saved) == 2 && eq(saved$dso[saved$month == "2025-12"], 44))
csv_look <- fpa_treso_dso_lookup(NULL, "2025-12", wide, TRUE, dso_path)
check("csv beats parameters", identical(csv_look$source, "csv") && eq(csv_look$value, 44) && identical(csv_look$month, "2025-12"))
unlink(dso_dir, recursive = TRUE)
big <- fpa_treso_compute(482234.68, 28574.26, 0, 45, 40, 111500)
gbig <- fpa_treso_chart_geom(big)
check("the chart y is burn, with a no-burn band below 0, and x is months", gbig$y_min < 0 && gbig$y_max > 0 && gbig$x_max >= 12 && gbig$y_max < (big$start - big$floor) / 4)
low <- comp(50000, -8000, 0, 45, 40, 100000)
high <- comp(50000, -8000, 33000, 45, 40, 100000)
check("raising the floor moves the runway month and the chart point", !identical(low$month, high$month) && identical(fpa_treso_chart_geom(high)$point$month, high$month))
r1$as_of <- "2025-12"
r4$as_of <- "2025-12"
b_run <- fpa_banner("runway", r1)
b_already <- fpa_banner("runway", r4)
b_never <- fpa_banner("runway", comp(50000, 2000, 10000, 45, 40, 100000))
past <- r1
past$axis_cap <- 4
b_past <- fpa_banner("runway", past)
check("the runway headline template is the same in four states", identical(b_run$template, "runway_main") && identical(b_already$template, b_run$template) && identical(b_never$template, b_run$template) && identical(b_past$template, b_run$template))
check("only the slot and the add-on change", b_run$headline != b_already$headline && b_run$headline != b_never$headline && !nzchar(b_run$addon) && nzchar(b_already$addon) && nzchar(b_never$addon) && nzchar(b_past$addon) && b_past$headline == b_run$headline)
check("month 6 from December 2025 reads juin 2026", identical(b_run$headline, "Passage sous le seuil : mois 6 \u00b7 juin 2026") && grepl("Fin du mois 6 :", b_run$subline, fixed = TRUE))
check("already below names the slot and keeps month 0 in the subline", identical(b_already$headline, "Passage sous le seuil : d\u00e9j\u00e0 atteint") && grepl("Fin du mois 0 :", b_already$subline, fixed = TRUE))
check("no burn names the slot and leaves the subline without a month", identical(b_never$headline, "Passage sous le seuil : non atteint") && grepl("Fin du mois \u2014 :", b_never$subline, fixed = TRUE))
check("a month past the axis keeps the headline and adds the note", grepl("au-del\u00e0", b_past$addon, fixed = TRUE))
options(fpa.lang = "en")
en_run <- fpa_banner("runway", r1)
options(fpa.lang = "fr")
check("the English slot names the month", identical(en_run$headline, "Falls below the floor: month 6 \u00b7 June 2026"))
nb <- "\u202f"
check("482234.68 displays as 482 235 €", identical(fpa_treso_format_money(482234.68), paste0("482", nb, "235 €")))
check("signed 18583.33 displays as +18 583 €", identical(fpa_treso_format_money(18583.33, signed = TRUE), paste0("+18", nb, "583 €")))
check("-0.5 displays as −1 €", identical(fpa_treso_format_money(-0.5), paste0("\u2212", "1 €")))
check("half a euro rounds away from zero", identical(fpa_treso_euro_round(c(0.5, -0.5, 1.5, -1.5)), c(1, -1, 2, -2)))
check("the axis keeps the euro sign on a k abbreviation", identical(fpa_treso_axis_label(40000), "40 k€") && identical(fpa_treso_axis_label(-25000), paste0("\u2212", "25 k€")))

tmp <- tempfile("fpa-floor")
dir.create(tmp)
cfg_tmp <- file.path(tmp, "fpa-config.json")
writeLines("{}", cfg_tmp)
mini <- list(`.config_path` = normalizePath(cfg_tmp, winslash = "/"))
check("absent overlay floor is 0", identical(fpa_cash_floor_read(mini), 0))
check("writing the floor stores it", identical(fpa_cash_floor_write(mini, 2500), 2500) && identical(fpa_cash_floor_read(mini), 2500))
fresh <- list(`.config_path` = file.path(tmp, "other", "fpa-config.json"))
dir.create(dirname(fresh$`.config_path`), recursive = TRUE)
writeLines("{}", fresh$`.config_path`)
check("before any key, the floor is unset", !isTRUE(fpa_cash_floor_stored(fresh)$set))
fpa_cash_floor_write(mini, 0)
stored0 <- fpa_cash_floor_stored(mini)
sug <- fpa_treso_map(list(
  config = mini,
  pnl = data.frame(periode = "2025-12", PAYROLL = 25000, OPEX_OTHER = 8000, REV = 1, stringsAsFactors = FALSE),
  cash = data.frame(periode = "2025-12", delta_cash = -1, cash_close = 10, stringsAsFactors = FALSE),
  period_status = data.frame(periode = "2025-12", status = "actual", stringsAsFactors = FALSE)
))
check("a stored 0 wins over the 33 000 suggestion", isTRUE(stored0$set) && identical(stored0$value, 0) && identical(sug$floor_from, "stored") && identical(sug$floor, 0))
unlink(tmp, recursive = TRUE)

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
