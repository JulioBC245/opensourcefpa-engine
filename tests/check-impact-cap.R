# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Impact search stays within 20 engine runs for 8 drivers.
# Run from the opensourcefpa-engine root: Rscript tests/check-impact-cap.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

plan4 <- fpa_impact_plan(4L)
plan6 <- fpa_impact_plan(6L)
plan8 <- fpa_impact_plan(8L)
check("4 drivers: 5, 4, 2, 2 probes and 3 mixes", identical(plan4$probes, c(5L, 4L, 2L, 2L)) && identical(plan4$n_mixes, 3L) && identical(plan4$mix_evals, 6L))
check("6 drivers: 4, 3, 2, 2, 2, 1 probes and 3 mixes", identical(plan6$probes, c(4L, 3L, 2L, 2L, 2L, 1L)) && identical(plan6$n_mixes, 3L) && identical(plan6$mix_evals, 5L))
check("8 drivers: last lever is left out", identical(plan8$probes, c(4L, 3L, 2L, 2L, 2L, 1L, 1L, 0L)) && identical(plan8$n_mixes, 2L) && identical(plan8$skipped, 8L))
check("the three plans stay inside 20", plan4$total <= 20L && plan6$total <= 20L && plan8$total <= 20L && plan4$total == 20L && plan6$total == 20L && plan8$total == 20L)

ordered <- fpa_impact_order_ids(c("assum:dso", "line:REV", "assum:payroll"), c("line:REV", "assum:payroll"))
check("saved rank moves revenue and payroll ahead of DSO", identical(ordered, c("line:REV", "assum:payroll", "assum:dso")))

dir <- tempfile("impact-rank")
dir.create(dir)
cfg_path <- file.path(dir, "fpa-config.json")
writeLines("{}", cfg_path)
local_cfg <- list(`.config_path` = cfg_path)
fpa_impact_rank_write(local_cfg, c("line:REV", "assum:dso"))
check("rank round-trip keeps the saved order", identical(fpa_impact_rank_read(local_cfg), c("line:REV", "assum:dso")))
check("rank file does not store a cash floor", !grepl("cash_floor", paste(readLines(file.path(dir, "fpa-config.local.json")), collapse = "")))

dir2 <- tempfile("impact-split")
dir.create(dir2)
cfg2 <- file.path(dir2, "fpa-config.json")
writeLines("{}", cfg2)
cfg2l <- list(`.config_path` = cfg2)
fpa_impact_split_write(cfg2l, c("line:REV", "assum:dso"), "line:COGS")
got_split <- fpa_impact_split_read(cfg2l)
check(
  "the order and the ignored split survive save and load",
  identical(got_split$included, c("line:REV", "assum:dso")) && identical(got_split$ignored, "line:COGS")
)
check("the split file does not store a cash floor", !grepl("cash_floor", paste(readLines(file.path(dir2, "fpa-config.local.json")), collapse = "")))
resolved_new <- fpa_impact_split_resolve(c("line:REV", "assum:dso", "line:COGS", "line:PAY"), got_split)
check("a lever missing from the file stays included", identical(resolved_new$included, c("line:REV", "assum:dso", "line:PAY")) && identical(resolved_new$ignored, "line:COGS"))
fpa_impact_split_write(cfg2l, character(0), c("line:REV", "assum:dso"))
empty_res <- fpa_impact_split_resolve(c("line:REV", "assum:dso"), fpa_impact_split_read(cfg2l))
check("an empty included set falls back to every lever", identical(empty_res$included, c("line:REV", "assum:dso")) && !length(empty_res$ignored))
writeLines(
  '{"impact_rank":["line:REV","assum:dso","line:COGS"],"obj_levers":["assum:dso","line:REV"]}',
  file.path(dir2, "fpa-config.local.json")
)
old_checks <- fpa_impact_split_read(cfg2l)
check(
  "an old checkbox list becomes the included set",
  identical(old_checks$included, c("line:REV", "assum:dso")) && identical(old_checks$ignored, "line:COGS")
)

cfg <- fpa_ensure_fixtures()
local_overlay <- file.path(dirname(cfg), "fpa-config.local.json")
if (file.exists(local_overlay)) unlink(local_overlay)
config <- fpa_load_config(cfg)
paths <- fpa_paths(config)
ids <- fpa_enabled_assumption_ids(config)
keys <- fpa_enabled_assumptions(config)
assum <- fpa_read_assumptions(config, paths)
base <- fpa_scenario_base_values(assum$wide, ids)

one <- system.time(fpa_run(cfg, write = FALSE, stop_on_error = FALSE))
cat(sprintf("ONE_RUN %.2f sec\n", one[["elapsed"]]))

fpa_run_budget_begin(2L)
r1 <- fpa_run(cfg, write = FALSE, stop_on_error = FALSE)
r1b <- fpa_run(cfg, write = FALSE, stop_on_error = FALSE)
r2 <- fpa_run(cfg, write = FALSE, stop_on_error = FALSE, line_scale = list(REV = 1.1))
r3 <- fpa_run(cfg, write = FALSE, stop_on_error = FALSE, line_scale = list(REV = 0.9))
n2 <- fpa_run_budget_end()
check("a repeated base run is free and the third distinct call stops", identical(n2, 2L) && !inherits(r1, "fpa_budget_stop") && !inherits(r1b, "fpa_budget_stop") && !inherits(r2, "fpa_budget_stop") && inherits(r3, "fpa_budget_stop") && identical(r1$pnl, r1b$pnl))

names8 <- c("REV", "COGS", "PAY", "OPEX", "RENT", "TAX", "DSO", "PAYROLL")
levers <- lapply(seq_along(names8), function(i) {
  list(id = names8[[i]], kind = if (i <= 4L) "line" else "assum", min = -20, max = 20, step = 10)
})
books <- fpa_run(cfg, write = FALSE, stop_on_error = FALSE)
ye <- as.character(books$cash$periode[[nrow(books$cash)]])
base_cash <- fpa_objectif_read(books, "cash_ye", ye)
elapsed <- system.time(got <- fpa_impact_search(
  cfg, base, keys, levers,
  target = base_cash + 1000, metric = "cash_ye", ye_month = ye,
  tol = 50, cap = 20L
))
cat(sprintf("SEARCH8 %.2f sec runs %s\n", elapsed[["elapsed"]], got$runs))
cat(sprintf("OLD_ESTIMATE %.2f sec for 57 runs\n", one[["elapsed"]] * 57))
check("8 drivers stay at or under 20 calculations", is.finite(got$runs) && got$runs <= 20L && got$runs >= 1L)
check("the lowest ranked driver is named as not tested", "assum:PAYROLL" %in% got$skipped)
check("the search reports a base", is.finite(got$base))

moved_of <- function(res) {
  ids <- c(names(res$deltas$assum), names(res$deltas$lines))
  for (m in res$mixes %||% list()) ids <- c(ids, names(m$deltas$assum), names(m$deltas$lines))
  unique(as.character(ids))
}
elapsed_ign <- system.time(got_ign <- fpa_impact_search(
  cfg, base, keys, levers[c(1L, 7L, 8L)],
  target = base_cash + 1000, metric = "cash_ye", ye_month = ye,
  tol = 50, rank = c("line:REV", "assum:DSO", "assum:PAYROLL"),
  ignored = "assum:PAYROLL", cap = 20L
))
cat(sprintf("SEARCH_IGNORED %.2f sec runs %s\n", elapsed_ign[["elapsed"]], got_ign$runs))
check(
  "an ignored lever is not moved",
  !"PAYROLL" %in% moved_of(got_ign) && !"assum:PAYROLL" %in% as.character(got_ign$skipped) && got_ign$runs <= 20L
)
all_assum <- paste0("assum:", fpa_enabled_assumption_ids(config))
sens_ign <- fpa_impact_sensitivity(cfg, ignored = all_assum, cap = 20L, write = FALSE)
check("sensitivity does not vary an ignored assumption", !nrow(sens_ign$rows) && sens_ign$runs <= 1L)

sens_elapsed <- system.time(sens <- fpa_impact_sensitivity(cfg, rank = c("assum:dso", "line:REV"), cap = 20L, write = FALSE))
cat(sprintf("SENS %.2f sec runs %s\n", sens_elapsed[["elapsed"]], sens$runs))
check("sensitivity stays at or under 20 calculations", is.finite(sens$runs) && sens$runs <= 20L)

check("flat gaps are the empty chart", fpa_scn_deltas_flat(c(0, NA, 0.2)) && !fpa_scn_deltas_flat(c(0, -7765)))
open_books <- fpa_run(cfg, write = FALSE, stop_on_error = FALSE, horizon_months = 18L)
open_pers <- as.character(open_books$cash$periode)
open_info <- fpa_objectif_open_close(
  fpa_year_end_info(config, open_books$period_status, open_pers),
  open_books$period_status, open_pers
)
check("the open close is December 2026", identical(open_info$close, "2026-12") && identical(open_info$measured, "2026-12"))
rev_cut <- fpa_run(cfg, write = FALSE, stop_on_error = FALSE, horizon_months = 18L, line_scale = list(REV = 0.8))
cash_open <- fpa_objectif_read(open_books, "cash_ye", open_info$close)
cash_cut <- fpa_objectif_read(rev_cut, "cash_ye", open_info$close)
check("a revenue cut changes year-end cash", is.finite(cash_open) && is.finite(cash_cut) && abs(cash_cut - cash_open) > 1)
rev_only <- list(list(id = "REV", kind = "line", min = -20, max = 20, step = 10))
got_rev <- fpa_impact_search(
  cfg, base, keys, rev_only,
  target = cash_open - 1000, metric = "cash_ye", ye_month = open_info$close,
  tol = 50, cap = 20L, horizon_months = 18L
)
check(
  "auto does not return a mix that leaves cash unchanged",
  length(got_rev$mixes) >= 1L && all(vapply(got_rev$mixes, function(m) abs(m$value - m$base) > 0.5, logical(1)))
)
got_flat <- fpa_impact_search(
  cfg, base, keys, rev_only,
  target = base_cash + 1000, metric = "cash_ye", ye_month = ye,
  tol = 50, cap = 20L, horizon_months = 18L
)
check("a revenue move on the closed month is not shown as a mix", !length(got_flat$mixes) && got_flat$runs <= 20L)

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
