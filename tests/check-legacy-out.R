# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# A folder that already ran the published engine keeps its books under _FPA.
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(msg, ok) {
  if (isTRUE(ok)) pass <<- pass + 1L else fail <<- fail + 1L
  cat(if (isTRUE(ok)) "PASS " else "FAIL ", msg, "\n", sep = "")
}

root <- tempfile("fpa-legacy-")
dir.create(file.path(root, "_FPA", "work"), recursive = TRUE)
writeLines("periode,REV\n2026-01,1\n", file.path(root, "_FPA", "work", "pnl-monthly.csv"))
writeLines("{\"cash_floor\":2500}\n", file.path(root, "_FPA", "fpa-config.local.json"))
writeLines("{}\n", file.path(root, "fpa-config.json"))

paths <- fpa_paths(NULL, root = root)
check("legacy books are read from _FPA/work", grepl("/_FPA/work$", paths$work))
check("reports follow the same _FPA folder", grepl("/_FPA/reports$", paths$reports))

cfg <- list(`.config_path` = normalizePath(file.path(root, "fpa-config.json"), winslash = "/", mustWork = TRUE))
overlay <- normalizePath(fpa_local_overlay_natural(cfg), winslash = "/", mustWork = FALSE)
check("the local overlay stays in _FPA", grepl("/_FPA/fpa-config.local.json$", overlay))

dir.create(file.path(root, "work"), recursive = TRUE)
writeLines("periode,REV\n2026-01,2\n", file.path(root, "work", "pnl-monthly.csv"))
paths2 <- fpa_paths(NULL, root = root)
check("a root monthly file wins when both exist", grepl("/work$", paths2$work) && !grepl("/_FPA/", paths2$work))

fresh <- tempfile("fpa-fresh-")
dir.create(fresh, recursive = TRUE)
paths3 <- fpa_paths(NULL, root = fresh)
check("a new folder stays on work/", grepl("/work$", paths3$work) && !grepl("/_FPA/", paths3$work))

unlink(root, recursive = TRUE)
unlink(fresh, recursive = TRUE)

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
if (fail) quit(status = 1L)
