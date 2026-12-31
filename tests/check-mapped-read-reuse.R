# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Mapped financial reads are reused within one process until the source changes.
# Run from the opensourcefpa-engine root: Rscript tests/check-mapped-read-reuse.R

source("tests/helpers.R", encoding = "UTF-8")
root <- fpa_test_bootstrap()
fpa_ensure_fixtures(root)

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) {
    pass <<- pass + 1L
    cat("PASS", label, "\n")
  } else {
    fail <<- fail + 1L
    cat("FAIL", label, "\n")
  }
}

e2e_root <- tempfile("fpa-mapped-read-")
dir.create(file.path(e2e_root, "input"), recursive = TRUE)
fix_in <- file.path(root, "data", "fixtures", "input")
for (nm in list.files(fix_in)) {
  file.copy(file.path(fix_in, nm), file.path(e2e_root, "input", nm), overwrite = TRUE)
}
cfg <- jsonlite::fromJSON(fpa_fixture_config(), simplifyVector = FALSE)
cfg$paths$working_root_hint <- e2e_root
cfg$paths$pnl_actuals <- file.path(e2e_root, "input", "pnl.csv")
cfg$paths$opening_bs <- file.path(e2e_root, "input", "bs-opening.csv")
cfg$paths$budget <- file.path(e2e_root, "input", "budget.csv")
cfg$paths$assumptions <- file.path(e2e_root, "input", "parametres.csv")
cfg_path <- file.path(e2e_root, "fpa-config.json")
jsonlite::write_json(cfg, cfg_path, auto_unbox = TRUE, pretty = TRUE, null = "null")
config <- fpa_load_config(cfg_path)
paths <- fpa_paths(config)
fpa_mapped_read_reset()

first <- fpa_read_financial_source(config, "pnl_actuals", paths)
miss1 <- .fpa_mapped_read_stats$misses
hit0 <- .fpa_mapped_read_stats$hits
second <- fpa_read_financial_source(config, "pnl_actuals", paths)
check("the first mapped read is a miss", miss1 == 1L && hit0 == 0L)
check("the second mapped read of the same source is a hit", .fpa_mapped_read_stats$hits == 1L && .fpa_mapped_read_stats$misses == 1L)
check("a reused mapped read returns the same rows", isTRUE(first$ok) && isTRUE(second$ok) && identical(first$mapped, second$mapped))

pnl_path <- fpa_resolve_path(config, "pnl_actuals", paths)
Sys.setFileTime(pnl_path, Sys.time() + 120)
third <- fpa_read_financial_source(config, "pnl_actuals", paths)
check("changing the source file misses the mapped-read cache", .fpa_mapped_read_stats$misses == 2L)
check("the read after a source change still returns mapped rows", isTRUE(third$ok) && nrow(third$mapped) > 0L)
Sys.setFileTime(pnl_path, Sys.time())

config2 <- config
if (!is.null(config2$line_map) && length(config2$line_map)) {
  nms <- names(config2$line_map)
  config2$line_map[[nms[[1]]]] <- paste0(as.character(config2$line_map[[nms[[1]]]]), "")
}
# Force a different line map even when the fixture stores the map on the source.
src <- fpa_source_for_role(config, "pnl_actuals")
if (!is.null(config$data_sources) || TRUE) {
  config_changed <- config
  config_changed$line_map <- c(config$line_map, "___batch2_probe___" = "IGNORE")
}
fourth <- fpa_read_financial_source(config_changed, "pnl_actuals", paths)
check("changing the line map misses the mapped-read cache", .fpa_mapped_read_stats$misses >= 3L)
check("the read after a line-map change still returns a result", is.list(fourth) && !is.null(fourth$ok))

bs1 <- fpa_read_financial_source(config, "opening_bs", paths)
bs2 <- fpa_read_financial_source(config, "opening_bs", paths)
check("opening balance reads are reused too", isTRUE(bs1$ok) && identical(bs1$mapped, bs2$mapped) && .fpa_mapped_read_stats$hits >= 2L)

unlink(e2e_root, recursive = TRUE)

cat("\nPASS", pass, "FAIL", fail, "\n")
if (fail > 0L) quit(status = 1)
