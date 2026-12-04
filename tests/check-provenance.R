# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# A run records the engine, the config and the drivers. A later edit is visible.
# Run from the opensourcefpa-engine root: Rscript tests/check-provenance.R
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

dir <- tempfile("prov-")
dir.create(dir)
dir.create(file.path(dir, "drivers"))
dir.create(file.path(dir, "work"))
assum <- file.path(dir, "drivers", "parametres.csv")
writeLines("driver,value\ndso,76", assum)
writeLines("engine-a", file.path(dir, "fpa-engine.R"))
writeLines("app-a", file.path(dir, "app.R"))
cfg <- file.path(dir, "fpa-config.json")
writeLines("{}", cfg)
config <- list(paths = list(
  assumptions = assum,
  working_root_hint = dir
))
paths <- list(work = file.path(dir, "work"), working = dir)

stamp <- fpa_provenance_write(config, paths, cfg)
check("stamp names the engine", identical(names(stamp$files), names(stamp$files)) && "engine" %in% names(stamp$files))
check("stamp names the config", "config" %in% names(stamp$files))
check("stamp names the assumptions", "assumptions" %in% names(stamp$files))
check("stamp names the driver file", "drivers:parametres.csv" %in% names(stamp$files))

fresh <- fpa_provenance_status(config, paths, cfg)
check("a fresh stamp is recorded", isTRUE(fresh$recorded))
check("a fresh stamp is not stale", !isTRUE(fresh$stale))

writeLines("engine-b", file.path(dir, "fpa-engine.R"))
moved <- fpa_provenance_status(config, paths, cfg)
check("an edited engine is stale", isTRUE(moved$stale))
check("the changed name is engine", "engine" %in% moved$changed)

writeLines("periode,REV\n2026-01,10", file.path(paths$work, "pnl-monthly.csv"))
v <- fpa_save_vintage(paths, "check", config = config, config_path = cfg)
check("a vintage keeps the input hashes", is.list(v$inputs) && "engine" %in% names(v$inputs))
check("a vintage still keeps the pnl hash", nzchar(as.character(v$pnl_md5 %||% "")))

bare <- fpa_provenance_status(config, list(work = tempfile("none-"), working = dir), cfg)
check("no stamp is unrecorded", !isTRUE(bare$recorded) && isTRUE(bare$stale))

cat("RESULT", pass, "passed", fail, "failed\n")
if (fail) quit(status = 1)
