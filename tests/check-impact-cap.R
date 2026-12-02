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

sens_elapsed <- system.time(sens <- fpa_impact_sensitivity(cfg, rank = c("assum:dso", "line:REV"), cap = 20L, write = FALSE))
cat(sprintf("SENS %.2f sec runs %s\n", sens_elapsed[["elapsed"]], sens$runs))
check("sensitivity stays at or under 20 calculations", is.finite(sens$runs) && sens$runs <= 20L)

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
