# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Copper matches the website calculator. The identity inputs are test data only.
# Run from the opensourcefpa-engine root: Rscript tests/check-matieres.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

id <- fpa_copper_compute(8000000, 40, 58, 25, 27, 5, 20, 10977.83)
id$d_price_pct <- 5
b_id <- fpa_banner("copper", id)
check("EBITDA effect is -25 469 and the month is -2 122", identical(id$dEbitda, -25469) && identical(id$dMonth, -2122))
check("margins display 8,00 and 7,68", identical(fpa_copper_pct_num(id$m1, 2), 8) && identical(fpa_copper_pct_num(id$m2, 2), 7.68))
check("the gap is -0,32 point and the shocked price is 11 527", identical(fpa_copper_point_text(id$m2 - id$m1, "fr"), "\u22120,32 point") && identical(id$shocked, 11527))
check("the headline keeps one template", identical(b_id$template, "copper_main") && grepl("25", b_id$headline, fixed = TRUE) && grepl("f\u00e9vrier", b_id$headline) == FALSE)

zero <- fpa_copper_compute(8000000, 40, 58, 25, 27, 0, 20, 10977.83)
b_zero <- fpa_banner("copper", zero)
check("a 0 % move leaves every effect at zero", identical(zero$dEbitda, 0) && identical(zero$dMonth, 0) && identical(zero$dCost, 0) && identical(zero$dRev, 0))
check("the 0 % note is an add-on on the same headline", identical(b_zero$template, b_id$template) && grepl("\u00c0 noter", b_zero$addon, fixed = TRUE) && grepl("Effet sur", b_zero$headline, fixed = TRUE))

full <- fpa_copper_compute(8000000, 40, 58, 25, 27, 5, 100, 10977.83)
check("full pass-through leaves EBITDA unchanged and still moves the margin", identical(full$dEbitda, 0) && is.finite(full$m2) && abs(full$m2 - full$m1) > 0.01)

down <- fpa_copper_compute(8000000, 40, 58, 25, 27, -5, 20, 10977.83)
check("a price fall raises EBITDA", isTRUE(down$dEbitda > 0))

over <- fpa_copper_compute(1000, 10, 5, 0, 0, 5, 20, 500)
check("copper above materials raises the warning", isTRUE(over$warn) && over$cu > over$mat)
under <- fpa_copper_compute(8000000, 40, 58, 25, 27, 5, 20, 10977.83)
check("the identity case does not warn", !isTRUE(under$warn))

check("the point word is plural from 2", grepl("points", fpa_copper_point_text(2.5, "fr"), fixed = TRUE) && grepl("pts", fpa_copper_point_text(-2.5, "en"), fixed = TRUE))
check("a small gap stays singular and uses the typographic minus", identical(fpa_copper_point_text(-0.32, "fr"), "\u22120,32 point") && identical(fpa_copper_point_text(-0.32, "en"), "\u22120.32 pt"))

mapped_empty <- fpa_copper_map(list())
check("an empty pack leaves the website company defaults out", all(is.na(c(mapped_empty$ca, mapped_empty$tonnes))) && !isTRUE(mapped_empty$ca == 8000000))
check("an empty pack still takes the website LME price", identical(mapped_empty$price, 10977.83) && identical(mapped_empty$price_src, "snapshot"))

cfg <- fpa_ensure_fixtures()
built <- fpa_run(cfg, write = FALSE, stop_on_error = FALSE)
ex <- fpa_copper_map(built)
check("Exemple SAS turnover is the 2025 accounts", identical(fpa_copper_round_euro(ex$ca), 1305000) && identical(ex$year, "2025"))
check("Exemple SAS materials are 35 % and opex is payroll plus external costs", abs(ex$mat_pct - 35) < 0.02 && abs(fpa_copper_pct_num(ex$opex_pct, 2) - 34.48) < 0.001)
check("Exemple SAS gets 58 t x 1 305 000 / 8 000 000 = 9 t, marked as an example, and the LME snapshot price", identical(ex$tonnes, 9) && identical(ex$tonnes_src, "example") && !length(ex$missing) && identical(ex$price, 10977.83) && identical(ex$price_src, "snapshot") && !isTRUE(ex$tonnes_capped))
ex_res <- fpa_copper_compute(ex$ca, ex$mat_pct, ex$tonnes, ex$other_pct, ex$opex_pct, 5, 20, ex$price)
check("at 9 t copper stays under materials, so no warning", !isTRUE(ex_res$warn) && identical(ex_res$cu, 98800) && ex_res$cu < ex_res$mat)
check("at 9 t and +5 % the EBITDA effect is -3 952 and the table ties out", identical(ex_res$dEbitda, -3952) && identical(ex_res$CA2 - ex_res$CA, ex_res$dRev) && identical(ex_res$ebitda2 - ex_res$ebitda, ex_res$dEbitda))
cap <- fpa_copper_scaled_tonnes(8000000, 5, 10977.83)
check("scaled tonnage is capped under the materials line", identical(cap$scaled, 58) && identical(cap$tonnes, 36) && isTRUE(cap$capped) && cap$tonnes * 10977.83 < 8000000 * 0.05 && (cap$tonnes + 1) * 10977.83 >= 8000000 * 0.05)
nocap <- fpa_copper_scaled_tonnes(8000000, 40, 10977.83)
check("the website company keeps its 58 t", identical(nocap$tonnes, 58) && !isTRUE(nocap$capped) && identical(nocap$factor, 1))
check("no revenue gives no example tonnage", is.na(fpa_copper_scaled_tonnes(NA, 40, 10977.83)$tonnes) && is.na(fpa_copper_scaled_tonnes(0, 40, 10977.83)$tonnes))
small <- fpa_copper_scaled_tonnes(60000, 40, 10977.83)
check("a very small company rounds to whole tonnes and stays under materials", identical(small$tonnes, 0) || small$tonnes * 10977.83 < 60000 * 0.4)
own <- built
own$config$company$name <- "Atelier Durand"
ex_own <- fpa_copper_map(own)
check("a user dossier without a saved tonnage also gets the scaled example, labelled", identical(ex_own$tonnes, 9) && identical(ex_own$tonnes_src, "example") && !length(ex_own$missing) && nzchar(fpa_copper_example_lines(ex_own, 9, "fr")$label))
low <- own
pnl_low <- if (!is.null(low$finance)) low$finance$pnl else low$pnl
pnl_low$COGS <- suppressWarnings(as.numeric(pnl_low$REV)) * 0.05
if (!is.null(low$finance)) low$finance$pnl <- pnl_low else low$pnl <- pnl_low
ex_low <- fpa_copper_map(low)
check("a user dossier with low materials gets the example capped under materials, with the note",
  isTRUE(ex_low$tonnes_capped) && identical(ex_low$tonnes_scaled, 9) && ex_low$tonnes * ex_low$price < ex_low$ca * ex_low$mat_pct / 100 &&
  grepl("^\u00c0 noter : ramen\u00e9 \u00e0 5 t pour rester sous les achats de mati\u00e8res \\(9 t avant ce plafond\\)\\.$", fpa_copper_example_lines(ex_low, ex_low$tonnes, "fr")$note))
no_rev <- own
pnl_nr <- if (!is.null(no_rev$finance)) no_rev$finance$pnl else no_rev$pnl
pnl_nr$REV <- 0
if (!is.null(no_rev$finance)) no_rev$finance$pnl <- pnl_nr else no_rev$pnl <- pnl_nr
ex_nr <- fpa_copper_map(no_rev)
check("without revenue no example tonnage is invented", is.na(ex_nr$tonnes) && "tonnes" %in% ex_nr$missing)
lines <- fpa_copper_example_lines(ex, ex$tonnes, "fr")
check("the example label names 9 t, the factor and both revenues", identical(lines$label, "9 t : exemple adapt\u00e9 \u00e0 la taille de l\u2019entreprise (58 t du site \u00d7 0,16, chiffre d\u2019affaires 1\u202f305\u202f000 \u20ac contre 8\u202f000\u202f000 \u20ac pour l\u2019exemple du site). Remplacez-le par votre consommation.") && identical(lines$note, ""))
check("an edited tonnage drops the example label", identical(fpa_copper_example_lines(ex, 12, "fr")$label, ""))
ex_cap <- utils::modifyList(ex, list(tonnes = 36, tonnes_capped = TRUE, tonnes_scaled = 58, tonnes_factor = 1, ca = 8000000))
check("a capped example adds the note with both tonnages", identical(fpa_copper_example_lines(ex_cap, 36, "fr")$note, "\u00c0 noter : ramen\u00e9 \u00e0 36 t pour rester sous les achats de mati\u00e8res (58 t avant ce plafond)."))
csv_price <- tempfile(fileext = ".csv")
fpa_copper_csv_write(csv_price, "2025", "copper", 12, 9000)
ex_cfg <- built
ex_cfg$config$paths$pnl_actuals <- file.path(dirname(csv_price), "pnl.csv")
file.rename(csv_price, file.path(dirname(csv_price), "matieres.csv"))
ex_csv <- fpa_copper_map(ex_cfg)
check("a saved price and tonnage in matieres.csv win over the snapshot and the example", identical(ex_csv$price, 9000) && identical(ex_csv$price_src, "csv") && identical(ex_csv$tonnes, 12) && identical(ex_csv$tonnes_src, "csv"))

snap <- fpa_copper_snapshot()
check("the snapshot carries the website points", identical(nrow(snap$series[["1Y"]]), 254L) && identical(nrow(snap$series[["5Y"]]), 263L) && identical(nrow(snap$series[["10Y"]]), 524L))
check("the last 10-year point is the LME cash of 24 November 2026", identical(tail(snap$series[["10Y"]]$date, 1), "2026-11-24") && identical(tail(snap$series[["10Y"]]$eur_t, 1), 10977.83) && identical(snap$series[["10Y"]]$usd_t[[1]], 5834.5))
px <- fpa_copper_price_lines(snap, NULL, "fr")
check("the price block reads like the website", identical(px$value, "Cuivre LME (cash) : 10\u202f978 \u20ac/t") && grepl("^Cours non actualis\u00e9 \u00b7 dernier cours connu\\. LME cash du 24 novembre 2026 : 12\u202f035,00 USD/t \\(Westmetall\\) \u00b7 BCE du 24 novembre 2026 \\(1 USD = 0,91216 EUR\\)\\.$", px$source) && identical(px$comex, ""))
px_cx <- fpa_copper_price_lines(snap, list(ok = TRUE, eur_per_tonne = 11337.2), "fr")
check("a fetched COMEX price adds the indicative line", identical(px_cx$comex, "COMEX (HG) du jour : 11\u202f337 \u20ac/t (indicatif)."))
px_en <- fpa_copper_price_lines(snap, NULL, "en")
check("the English price block uses the English template", identical(px_en$value, "LME copper (cash): \u20ac10,978/t") && grepl("ECB 24 November 2026 (1 USD = 0.91216 EUR).", px_en$source, fixed = TRUE))
ch10 <- fpa_copper_chart(snap, "10Y", "eur", "fr")
check("the 10-year change is +98,5 % from 5 531 to 10 978 EUR/t", identical(ch10$change, "+98,5\u00a0% sur 10 ans") && identical(length(ch10$values), 524L))
check("the 3-month line is 10 996 EUR/t", identical(ch10$three, "Prix \u00e0 3 mois cot\u00e9 au LME le 24 novembre 2026 : 10\u202f996 \u20ac/t. Prix de march\u00e9, pas une pr\u00e9vision."))
ch1 <- fpa_copper_chart(snap, "1Y", "lb", "fr")
check("the 1-year USD/lb chart ends at 5,459 USD/lb", grepl("5,459 USD/lb", ch1$svg, fixed = TRUE) && grepl("sur 1 an$", ch1$change) && abs(tail(ch1$values, 1) - 12035 / 2204.62262185) < 1e-9)
check("the chart svg has one line, one area and the 3-month marker", identical(lengths(regmatches(ch10$svg, gregexpr("<path ", ch10$svg))), 2L) && grepl("stroke-dasharray", ch10$svg, fixed = TRUE))
check("ticks stay apart on the 10-year range", {
  xs <- as.numeric(sub("\"", "", regmatches(ch10$svg, gregexpr("(?<=<text x=\")[0-9.]+\"(?= y=\"86\")", ch10$svg, perl = TRUE))[[1]]))
  length(xs) >= 5 && all(diff(sort(xs)) > 20)
})
empty_snap <- snap
empty_snap$series[["5Y"]] <- snap$series[["5Y"]][0, ]
check("an empty range says the history is unavailable", identical(fpa_copper_chart(empty_snap, "5Y", "eur", "fr")$change, "Historique indisponible"))
check("an unknown range falls back to 10 years", identical(fpa_copper_chart(snap, "2Y", "eur", "fr")$change, ch10$change))

feed <- tempfile(fileext = ".json")
writeLines('{"lme":{"eurPerTonne":10977.83},"comex":{"usdPerLb":5.582664,"eurPerTonne":11337.2,"priceDate":"2026-12-03"}}', feed)
cx <- fpa_copper_comex_fetch(feed)
check("the fetch reads the website response shape", isTRUE(cx$ok) && identical(cx$eur_per_tonne, 11337.2) && identical(cx$date, "2026-12-03"))
bad <- tempfile(fileext = ".json")
writeLines('{"lme":{}}', bad)
check("a response without COMEX hides the line", identical(fpa_copper_comex_fetch(bad)$ok, FALSE))
check("an unreachable address returns no price", identical(fpa_copper_comex_fetch(file.path(tempdir(), "nothing-here.json"))$ok, FALSE))
old_live <- options(fpa.copper_live = FALSE)
check("the live switch off makes no read", identical(fpa_copper_comex_fetch(feed)$ok, FALSE))
options(old_live)

tmp <- tempfile(fileext = ".csv")
check("a new materials file can be written", isTRUE(fpa_copper_csv_write(tmp, "2025", "copper", 12.5, 8000)))
got <- fpa_copper_csv_read(tmp, "copper")
check("the file reads the last copper row", identical(got$tonnes, 12.5) && identical(got$price, 8000) && identical(got$period, "2025"))
check("an update replaces that period", isTRUE(fpa_copper_csv_write(tmp, "2025", "copper", 14, 8100)) && identical(fpa_copper_csv_read(tmp, "copper")$tonnes, 14))
cloud <- fpa_raw_material_price("copper", "cloud")
check("the cloud source is a stub", identical(cloud$ok, FALSE) && identical(cloud$reason, "stub") && !is.finite(cloud$price))
manual <- fpa_raw_material_price("copper", "manual", manual_tonnes = 3, manual_price = 100)
check("manual entry returns the typed figures", isTRUE(manual$ok) && identical(manual$tonnes, 3) && identical(manual$price, 100))

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
