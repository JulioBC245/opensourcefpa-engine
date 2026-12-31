# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Factory revenue uses quantity and price. Hotel nights and rates stay on a hotel file.
source("tests/helpers.R", encoding = "UTF-8")
root <- fpa_test_bootstrap()
suppressPackageStartupMessages(library(shiny))

exprs <- parse("app.R", encoding = "UTF-8")
for (e in exprs) {
  if (!is.call(e) || !identical(as.character(e[[1]]), "<-") || !is.name(e[[2]])) next
  nm <- as.character(e[[2]])
  rhs <- e[[3]]
  is_fun <- is.call(rhs) && identical(rhs[[1]], as.name("function"))
  if (is_fun || grepl("^fpa_var_", nm)) eval(e, globalenv())
}

factory <- data.frame(
  periode = "2026-01", quantite = 10, prix = 13,
  quantite_budget = 8, prix_budget = 12.5, tarif = 99,
  stringsAsFactors = FALSE
)
hotel <- data.frame(
  periode = "2026-01",
  nuitees_vendues = 10, tarif = 13, nuitees_budget = 8, tarif_budget = 12.5,
  stringsAsFactors = FALSE
)
stopifnot(!isTRUE(fpa_variance_rev_hotel(factory)))
stopifnot(isTRUE(fpa_variance_rev_hotel(hotel)))

rev <- data.frame(
  periode = "2026-01", line_id = "REV",
  actual = 130, budget = 100, variance = 30, unexplained = 0,
  price = 4, volume = 25, mix = 1,
  status = "actual",
  stringsAsFactors = FALSE
)
fac_sl <- fpa_var_split(rev, factory)
stopifnot(!isTRUE(fpa_var_is_hotel(fac_sl)))
hot_sl <- fpa_var_split(rev, hotel)
stopifnot(isTRUE(fpa_var_is_hotel(hot_sl)))

html <- function(x) as.character(htmltools::renderTags(x)$html)
fac_ui <- html(fpa_var_pv_ui(fac_sl))
hot_ui <- html(fpa_var_pv_ui(hot_sl))
stopifnot(grepl("quantit", fac_ui, ignore.case = TRUE))
stopifnot(grepl("prix", fac_ui, ignore.case = TRUE))
stopifnot(!grepl("nuit", fac_ui, ignore.case = TRUE))
stopifnot(!grepl("tarif", fac_ui, ignore.case = TRUE))
stopifnot(!grepl("nights", fac_ui, ignore.case = TRUE))
stopifnot(grepl("nuit", hot_ui, ignore.case = TRUE))
stopifnot(grepl("tarif", hot_ui, ignore.case = TRUE))

fac_src <- html(fpa_var_pv_src_body(list(list(path = "drivers/volumes.csv", role = "Quantit\u00e9 et prix")), hotel = FALSE))
stopifnot(grepl("quantit", fac_src, ignore.case = TRUE))
stopifnot(!grepl("nuit", fac_src, ignore.case = TRUE))
stopifnot(!grepl("tarif", fac_src, ignore.case = TRUE))

parts <- fpa_var_parts(fac_sl)
tips <- vapply(parts, function(p) fpa_screen(p$tip), character(1))
stopifnot(!any(grepl("tarif|nuit|rate|night", tips, ignore.case = TRUE)))

hotel_words <- function(txt) grepl("nuitée|nuitee|tarif", paste(txt, collapse = " "), ignore.case = TRUE)
fac_notes <- c(
  fpa_screen("var_eq_price_qty"), fpa_screen("var_eq_volume_qty"), fpa_screen("var_eq_mix_qty"),
  fpa_screen("var_pt_price_qty"), fpa_screen("var_pt_volume_qty"), fpa_screen("var_pt_mix_qty"),
  fpa_screen("var_pt_phase_qty"), fpa_screen("var_pt_unlinked_qty"),
  fpa_screen("var_plot_vol_budget_qty"), fpa_screen("var_plot_level_vol_qty"),
  fpa_var_say("var_s_phase", FALSE, "1", "2", "3"),
  fpa_var_say("var_s_unlinked", FALSE, "1", "2", "janvier", "3", "4"),
  fpa_var_say("var_plot_vol_budget", FALSE),
  paste(fpa_var_story(fac_sl), collapse = " ")
)
hot_notes <- c(
  fpa_screen("var_eq_price"), fpa_screen("var_eq_volume"), fpa_screen("var_eq_mix"),
  fpa_screen("var_pt_price"), fpa_screen("var_pt_volume"), fpa_screen("var_pt_mix")
)
stopifnot(!hotel_words(fac_notes))
stopifnot(hotel_words(hot_notes))
stopifnot(grepl("prix|quantit", paste(fac_notes, collapse = " "), ignore.case = TRUE))
stopifnot(grepl("l'effet prix", fpa_screen("var_eq_price_qty"), fixed = TRUE))
gap_cols <- paste(fpa_txt("chart_be_gap_cols"), fpa_screen("chart_be_gap_cols"), collapse = " ")
stopifnot(!grepl("tarif", gap_cols, ignore.case = TRUE))
stopifnot(!grepl("tariff|\\brate\\b", gap_cols, ignore.case = TRUE))

source("R/fpa-chart-expert.R", encoding = "UTF-8")
pnl <- data.frame(
  periode = c("2026-01", "2026-02", "2026-03", "2026-04"),
  REV = c(100, 110, 120, 130), OI = c(10, 12, 11, 14),
  stringsAsFactors = FALSE
)
st <- data.frame(periode = pnl$periode, status = "actual", stringsAsFactors = FALSE)
fac_math <- fpa_chart_math_be(pnl, st, factory)
hot_math <- fpa_chart_math_be(pnl, st, hotel)
fac_chart <- paste(c(fac_math$defs, fac_math$gloss("2026-01"), fac_math$gloss("centre")), collapse = " ")
hot_chart <- paste(c(hot_math$defs, hot_math$gloss("2026-01"), hot_math$gloss("centre")), collapse = " ")
stopifnot(!hotel_words(fac_chart))
stopifnot(hotel_words(hot_chart))
late_fac <- factory
late_fac$periode <- "2025-01"
late_hot <- hotel
late_hot$periode <- "2025-01"
stopifnot(!hotel_words(fpa_chart_be_gap(pnl, st, late_fac)))
stopifnot(hotel_words(fpa_chart_be_gap(pnl, st, late_hot)))

message("PASS var factory words")
