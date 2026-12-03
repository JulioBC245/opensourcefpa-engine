# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Cash runway card against the website formulas. The fixture is written by running the
# website embaucheCalc.ts and tresorerieCalc.ts in node (tests/parity/tresorerie-web.json);
# the inputs are test data.
# Run from the opensourcefpa-engine root: Rscript tests/check-tresorerie-parity.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
num <- function(x) if (is.null(x)) NA_real_ else as.numeric(unlist(x))
same <- function(a, b, tol = 0.005) {
  a <- num(a)
  b <- num(b)
  length(a) == length(b) && all((is.na(a) & is.na(b)) | abs(a - b) < tol)
}
int_or_na <- function(x) if (is.null(x)) NA_integer_ else as.integer(x)
pts <- function(m) if (is.null(m) || !length(m)) numeric(0) else as.numeric(t(m))

fx <- jsonlite::fromJSON("tests/parity/tresorerie-web.json", simplifyVector = FALSE)

for (name in names(fx$cases)) {
  cs <- fx$cases[[name]]
  ip <- cs$input
  w <- cs$res
  res <- fpa_treso_compute(ip$bank, ip$flow, ip$floor, ip$dsoCur, ip$dsoNew, ip$sales)
  check(paste(name, "bank, flow, floor, receivables, release, start"), same(
    c(res$bank, res$flow, res$floor, res$ar_cur, res$ar_new, res$release, res$start),
    c(w$bank, w$flow, w$floor, w$arCur, w$arNew, w$release, w$start)
  ))
  check(paste(name, "month under the floor, before the lever"),
    identical(int_or_na(res$month), int_or_na(w$month)) && identical(int_or_na(res$before), int_or_na(w$before)))
  check(paste(name, "horizon and both cash paths"),
    identical(as.integer(res$n), as.integer(w$N)) && same(res$cash, w$cash) && same(res$cash_before, w$cashBefore))
  check(paste(name, "cash at the month, already, never"),
    same(res$cash_at_month, w$cashAtMonth) && identical(res$already, isTRUE(w$already)) && identical(res$never, isTRUE(w$never)))

  g <- fpa_treso_chart_geom(res)
  wg <- cs$geom
  check(paste(name, "chart axes"), same(c(g$x_max, g$y_min, g$y_max, g$range, g$zero_y), c(wg$xMax, wg$yMin, wg$yMax, wg$R, wg$zeroY)))
  check(paste(name, "chart curve after the lever"), same(pts(g$after), num(wg$after), 1e-6))
  check(paste(name, "chart curve before the lever"),
    if (is.null(wg$before)) is.null(g$before) else same(pts(g$before), num(wg$before), 1e-6))
  check(paste(name, "chart point"), identical(g$point$kind, wg$point$kind) &&
    same(c(g$point$x, g$point$y, g$point$burn), c(wg$point$x, wg$point$y, wg$point$burn), 1e-6) &&
    identical(int_or_na(g$point$month), int_or_na(wg$point$month)))
  check(paste(name, "chart point before the lever"),
    if (is.null(wg$pointBefore)) is.null(g$point_before) else
      same(c(g$point_before$x, g$point_before$y, g$point_before$month), c(wg$pointBefore$x, wg$pointBefore$y, wg$pointBefore$month), 1e-6))
}

# Paul's check: 50 000, -8 000, floor 10 000, 45 days to 40, sales 100 000 -> month 8, release 16 666,67.
site <- fpa_treso_compute(50000, -8000, 10000, 45, 40, 100000)
check("site example: month 8, month 6 before the lever", identical(int_or_na(site$month), 8L) && identical(int_or_na(site$before), 6L))
check("site example: release 16 666,67 to the cent", isTRUE(abs(site$release - 16666.67) < 0.005))

# Banner on the same template as the website. Euro amounts are whole euros.
old_lang <- if (exists("fpa_lang_current")) fpa_lang_current() else "fr"
b <- fpa_banner("runway", utils::modifyList(site, list(as_of = "2026-12")))
check("banner headline, site example", identical(b$headline, "Passage sous le seuil : mois 8 \u00b7 ao\u00fbt 2027"))
check("banner subline, site example", identical(b$subline, "Fin du mois 8 : 2\u202f667 \u20ac, seuil 10\u202f000 \u20ac."))
check("banner add-on, site example", identical(b$addon, ""))
pos <- fpa_treso_compute(50000, 2500, 10000, 45, 40, 100000)
b <- fpa_banner("runway", utils::modifyList(pos, list(as_of = "2026-12")))
check("banner never: slot and note with the monthly flow",
  identical(b$headline, "Passage sous le seuil : non atteint") &&
  identical(b$addon, "\u00c0 noter : pas de passage sous le seuil \u00e0 ce rythme. Le flux mensuel est de +2\u202f500 \u20ac. Aucune date n\u2019est calcul\u00e9e.") &&
  identical(b$tone, "pos"))
low <- fpa_treso_compute(5000, -8000, 10000, 45, 45, 100000)
b <- fpa_banner("runway", utils::modifyList(low, list(as_of = "2026-12")))
check("banner already below the floor",
  identical(b$headline, "Passage sous le seuil : d\u00e9j\u00e0 atteint") &&
  identical(b$addon, "\u00c0 noter : d\u00e9j\u00e0 sous le seuil.") && identical(b$tone, "neg"))
check("release line in whole euros", identical(fpa_treso_format_money(site$release, "fr", signed = TRUE), "+16\u202f667 \u20ac"))

# Scaled example: euro amounts × revenue / 8 000 000, days unchanged.
ex <- fpa_treso_scaled_example(8000000)
check("example at 8 M€ is the website example", same(c(ex$bank, ex$flow, ex$floor, ex$sales, ex$dso_cur, ex$dso_new), c(50000, -8000, 10000, 100000, 45, 40)) && isTRUE(ex$scaled))
ex <- fpa_treso_scaled_example(13380000)
check("example at 13,38 M€: factor 1,6725, whole euros", same(c(ex$bank, ex$flow, ex$floor, ex$sales), c(83625, -13380, 16725, 167250)) && same(ex$factor, 1.6725, 1e-9))
check("example keeps the days", same(c(ex$dso_cur, ex$dso_new), c(45, 40)))
check("example scaled: the same fit as the website example", {
  r <- fpa_treso_compute(ex$bank, ex$flow, ex$floor, ex$dso_cur, ex$dso_new, ex$sales)
  identical(int_or_na(r$month), 8L) && identical(int_or_na(r$before), 6L)
})
ex <- fpa_treso_scaled_example(1234567)
check("example rounds to whole euros", all(c(ex$bank, ex$flow, ex$floor, ex$sales) == round(c(ex$bank, ex$flow, ex$floor, ex$sales))))
ex <- fpa_treso_scaled_example(NA)
check("no revenue: website values, not scaled", same(c(ex$bank, ex$flow, ex$floor, ex$sales), c(50000, -8000, 10000, 100000)) && identical(ex$scaled, FALSE))
check("no revenue note", identical(fpa_treso_example_note(ex, "fr"), fpa_screen("runway_example_plain")))
ex <- fpa_treso_scaled_example(2e10)
check("huge revenue: capped at the field limits and flagged", identical(sort(ex$capped), c("bank", "flow", "sales")) && same(ex$floor, 25000000) &&
  same(c(ex$bank, ex$flow, ex$sales), c(100000000, -10000000, 100000000)))
ex <- fpa_treso_scaled_example(13380000)
check("scaled note names the factor and both revenues", grepl("× 1,67 (chiffre d’affaires 13\u202f380\u202f000 € contre 8\u202f000\u202f000 €", fpa_treso_example_note(ex, "fr"), fixed = TRUE))

# Marker label stays inside the panel: left of the point past the middle of the axis.
check("marker label sits left of a point past mid-axis", identical(fpa_treso_point_textpos(8, 12), "top left") && identical(fpa_treso_point_textpos(12, 12), "top left"))
check("marker label sits right of a point before mid-axis", identical(fpa_treso_point_textpos(0, 12), "top right") && identical(fpa_treso_point_textpos(6, 12), "top right"))
if (requireNamespace("plotly", quietly = TRUE)) {
  pb <- plotly::plotly_build(fpa_treso_plotly(utils::modifyList(site, list(as_of = "2026-12"))))
  marker <- Filter(function(tr) identical(tr$mode, "markers+text"), pb$x$data)
  check("site chart: the month label is drawn left of the point and not clipped",
    length(marker) == 1L && identical(marker[[1]]$textposition, "top left") && identical(marker[[1]]$cliponaxis, FALSE))
}

cat(sprintf("\ncheck-tresorerie-parity: %d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
