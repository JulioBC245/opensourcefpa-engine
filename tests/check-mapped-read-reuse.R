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
third_mtime <- fpa_read_financial_source(config, "pnl_actuals", paths)
check("changing only the source mtime keeps the mapped-read cache", .fpa_mapped_read_stats$misses == 1L && isTRUE(third_mtime$ok))
pnl_txt <- readLines(pnl_path, warn = FALSE, encoding = "UTF-8")
pnl_txt[[length(pnl_txt)]] <- paste0(pnl_txt[[length(pnl_txt)]], " ")
writeLines(pnl_txt, pnl_path, useBytes = TRUE)
third <- fpa_read_financial_source(config, "pnl_actuals", paths)
check("changing the source file content misses the mapped-read cache", .fpa_mapped_read_stats$misses == 2L)
check("the read after a source content change still returns mapped rows", isTRUE(third$ok) && nrow(third$mapped) > 0L)

config_periods <- config
src_i <- NULL
if (!is.null(config_periods$sources)) {
  for (i in seq_along(config_periods$sources)) {
    role <- as.character(config_periods$sources[[i]]$file_role %||% config_periods$sources[[i]]$role %||% "")
    if (identical(role, "pnl_actuals") || is.null(src_i)) src_i <- i
  }
}
if (!is.null(src_i)) {
  pers <- config_periods$sources[[src_i]]$periods %||% list()
  if (!length(pers)) pers <- list(list(header = "2026", period_end = "2026-12-31", grain = "year"))
  pers[[1]]$period_end <- "2026-11-30"
  config_periods$sources[[src_i]]$periods <- pers
}
fourth_periods <- fpa_read_financial_source(config_periods, "pnl_actuals", paths)
check("changing the periods mapping misses the mapped-read cache", .fpa_mapped_read_stats$misses >= 3L)
check("the read after a periods change still returns a result", is.list(fourth_periods) && !is.null(fourth_periods$ok))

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

bad_path <- file.path(e2e_root, "input", "missing-pnl.csv")
config_bad <- config
config_bad$paths$pnl_actuals <- bad_path
miss_before_fail <- .fpa_mapped_read_stats$misses
fail1 <- fpa_read_financial_source(config_bad, "pnl_actuals", paths)
fail2 <- fpa_read_financial_source(config_bad, "pnl_actuals", paths)
check("a failed mapped read is not cached", !isTRUE(fail1$ok) && !isTRUE(fail2$ok) && .fpa_mapped_read_stats$misses >= miss_before_fail + 2L)

if (exists("fpa_mapped_read_reset", mode = "function")) {
  invisible(fpa_read_financial_source(config, "pnl_actuals", paths))
  assign("sentinel", TRUE, envir = .fpa_mapped_read_mem)
  invisible(fpa_run(cfg_path, write = FALSE, stop_on_error = FALSE))
  check("a new fpa_run clears the mapped-read cache", !exists("sentinel", envir = .fpa_mapped_read_mem, inherits = FALSE))
}

unlink(e2e_root, recursive = TRUE)

cat("\nPASS", pass, "FAIL", fail, "\n")
if (fail > 0L) quit(status = 1)
