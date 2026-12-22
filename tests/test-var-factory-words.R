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

message("PASS var factory words")
