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

bundle <- tempfile("bundle-")
dir.create(file.path(bundle, "drivers"), recursive = TRUE)
dir.create(file.path(bundle, "work"))
writeLines("driver,value\ndso,76", file.path(bundle, "drivers", "parametres.csv"))
writeLines("app-bundle", file.path(bundle, "app.R"))
writeLines("engine-bundle", file.path(bundle, "fpa-engine.R"))
bundle_cfg <- file.path(bundle, "fpa-config.json")
writeLines("{}", bundle_cfg)
kept <- tempfile("kept-")
writeLines("real-file", kept)
decoy <- file.path(bundle, basename(kept))
writeLines("decoy", decoy)
bundle_config <- list(paths = list(
  assumptions = "C:/does/not/exist/MyFactory/drivers/parametres.csv",
  decisions = kept,
  working_root_hint = "C:/does/not/exist/MyFactory"
))
bundle_paths <- list(
  root = bundle,
  working = bundle,
  input = file.path(bundle, "input"),
  fixtures = file.path(bundle, "fixtures"),
  work = file.path(bundle, "work")
)
hit <- fpa_resolve_path(bundle_config, "assumptions", bundle_paths)
check("a missing laptop path resolves beside the app",
      identical(normalizePath(hit, winslash = "/", mustWork = FALSE),
                normalizePath(file.path(bundle, "drivers", "parametres.csv"), winslash = "/", mustWork = FALSE)))
kept_hit <- fpa_resolve_path(bundle_config, "decisions", bundle_paths)
check("a path that exists is not replaced by a file beside the app",
      identical(normalizePath(kept_hit, winslash = "/", mustWork = FALSE),
                normalizePath(kept, winslash = "/", mustWork = FALSE)))
bundle_stamp <- fpa_provenance_write(bundle_config, bundle_paths, bundle_cfg)
bundle_fresh <- fpa_provenance_status(bundle_config, bundle_paths, bundle_cfg)
check("a bundle stamp records the assumptions file",
      !identical(bundle_stamp$files$assumptions, "missing"))
check("a bundle stamp is not stale", isTRUE(bundle_fresh$recorded) && !isTRUE(bundle_fresh$stale))

cat("RESULT", pass, "passed", fail, "failed\n")
if (fail) quit(status = 1)
