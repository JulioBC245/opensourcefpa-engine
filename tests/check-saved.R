# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Saved hires and investments. The fixture settings file is isolated.
# Run from the opensourcefpa-engine root: Rscript tests/check-saved.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

box <- tempfile("fpa-saved")
dir.create(box)
cfg_path <- file.path(box, "fpa-config.json")
writeLines("{}", cfg_path)
cfg <- list(`.config_path` = normalizePath(cfg_path, winslash = "/"))

equip_id <- function(name) {
  list(
    name = name, price = 120000, down = 16000, rate = 4.5, term = 5, delay = 8,
    rev = TRUE, cost = FALSE, none = FALSE, margin = 3500, savings = 0, start_ym = "2026-12"
  )
}

one <- fpa_saved_put(cfg, "investments", equip_id("Ligne A"))
check("a card round-trips", isTRUE(one$ok) && length(fpa_saved_items(cfg, "investments")) == 1L)
got <- fpa_saved_items(cfg, "investments")[[1]]
check("the saved price and the start month come back", isTRUE(all.equal(as.numeric(got$price), 120000)) && identical(as.character(got$start_ym), "2026-12"))

alone <- fpa_saved_banner("investments", fpa_saved_items(cfg, "investments"))
direct <- fpa_banner("equipement", fpa_saved_equip_res(got))
check("one investment uses the equipment template", identical(alone$template, "equip_main") && identical(alone$headline, direct$headline) && identical(alone$subline, direct$subline))
check("one investment is mois 15, février 2028", grepl("mois 15", alone$headline, fixed = TRUE) && grepl("f\u00e9vrier 2028", alone$headline, fixed = TRUE))
check("one investment shows the 1 939 instalment", grepl("1\u202f939", alone$subline, fixed = TRUE))

empty <- fpa_saved_banner("investments", list())
check("zero cards leave the banner empty", identical(empty$headline, "") && identical(empty$template, ""))

two <- fpa_saved_put(cfg, "investments", equip_id("Ligne B"))
three <- fpa_saved_put(cfg, "investments", equip_id("Ligne C"))
check("three cards are stored", isTRUE(two$ok) && isTRUE(three$ok) && length(fpa_saved_items(cfg, "investments")) == 3L)
group <- fpa_saved_banner("investments", fpa_saved_items(cfg, "investments"))
check("three cards keep the equipment template", identical(group$template, "equip_main"))
check("three cards list one line each", lengths(regmatches(group$addon, gregexpr("Ligne ", group$addon))) == 3L)

frame <- list(
  cash = data.frame(periode = c("2026-12", "2027-01"), cash_close = c(100000, 100000), stringsAsFactors = FALSE),
  pnl = data.frame(periode = c("2026-12", "2027-01"), OI = c(5000, 5000), stringsAsFactors = FALSE)
)
base <- fpa_saved_apply_result(frame, list(), list())
check("zero cards leave cash and operating income unchanged", identical(base$cash$cash_close, frame$cash$cash_close) && identical(base$pnl$OI, frame$pnl$OI))

one_res <- fpa_saved_apply_result(frame, list(), list(got))
series <- fpa_saved_series("investments", got)
check("one card moves December cash by the first month", identical(one_res$cash$cash_close[[1]], 100000 + series$cash[[1]]) && identical(series$cash[[1]], -17939))
three_items <- fpa_saved_items(cfg, "investments")
three_res <- fpa_saved_apply_result(frame, list(), three_items)
check("three cards move cash by the sum", identical(three_res$cash$cash_close[[1]], 100000 + 3 * series$cash[[1]]))
check("the operating income of December includes the three benefits", identical(three_res$pnl$OI[[1]], 5000 + 3 * series$oi[[1]]))

floor_kept <- fpa_cash_floor_write(cfg, 2500)
fpa_impact_rank_write(cfg, c("assum:dso", "line:REV"))
kept <- fpa_saved_put(cfg, "hires", list(name = "Aide", gross = 36000, rate = 42, ramp = 4, kind = "rev", margin = 4000, savings = 0, start_ym = "2026-12"))
check("a hire is saved and the floor stays", isTRUE(kept$ok) && identical(fpa_cash_floor_read(cfg), 2500))
raw <- paste(readLines(fpa_local_overlay_path(cfg), warn = FALSE), collapse = "")
check("the rank stays in the same file", grepl("assum:dso", raw, fixed = TRUE) && grepl("Aide", raw, fixed = TRUE))

renamed <- fpa_saved_put(cfg, "hires", list(id = kept$id, name = "Aide atelier", gross = 36000, rate = 42, ramp = 4, kind = "rev", margin = 4000, savings = 0, start_ym = "2026-12"))
check("the same id renames the card", isTRUE(renamed$ok) && identical(fpa_saved_items(cfg, "hires")[[1]]$name, "Aide atelier") && length(fpa_saved_items(cfg, "hires")) == 1L)
gone <- fpa_saved_delete(cfg, "hires", kept$id)
check("delete removes the card", length(fpa_saved_items(cfg, "hires")) == 0L)

extra <- lapply(seq_len(5), function(i) fpa_saved_put(cfg, "hires", list(name = paste("H", i), gross = 30000, rate = 40, ramp = 3, kind = "none", margin = 0, savings = 0, start_ym = "2027-01")))
sixth <- fpa_saved_put(cfg, "hires", list(name = "H6", gross = 30000, rate = 40, ramp = 3, kind = "none", margin = 0, savings = 0, start_ym = "2027-01"))
check("the sixth hire is refused", all(vapply(extra, function(x) isTRUE(x$ok), logical(1))) && identical(sixth$reason, "full") && length(fpa_saved_items(cfg, "hires")) == 5L)

on <- fpa_saved_on_write(cfg, c(kept$id), c(one$id))
back <- fpa_saved_on_read(cfg)
check("the scenario switches round-trip", identical(back$hires, kept$id) && identical(back$investments, one$id))

fix_box <- file.path(tempdir(), "data", "fixtures", "config")
dir.create(fix_box, recursive = TRUE, showWarnings = FALSE)
fix_cfg_path <- file.path(fix_box, "fpa-config.json")
writeLines("{}", fix_cfg_path)
writeLines('{"cash_floor": 0}', file.path(fix_box, "fpa-config.local.json"))
fix_cfg <- list(`.config_path` = normalizePath(fix_cfg_path, winslash = "/"))
options(fpa.isolate_fixture_overlay = TRUE)
check("a stored 0 beside the fixture is ignored while tests run", !isTRUE(fpa_cash_floor_stored(fix_cfg)$set))
options(fpa.isolate_fixture_overlay = FALSE)
check("the same file is visible when isolation is off", isTRUE(fpa_cash_floor_stored(fix_cfg)$set) && identical(fpa_cash_floor_stored(fix_cfg)$value, 0))
options(fpa.isolate_fixture_overlay = TRUE)

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
