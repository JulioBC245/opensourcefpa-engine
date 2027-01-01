# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Runway mapping waits until Simulations is first shown, then is not remapped on return.
# Run from the opensourcefpa-engine root: Rscript tests/check-defer-runway.R

source("tests/helpers.R", encoding = "UTF-8")
root <- fpa_test_bootstrap()
fpa_ensure_fixtures(root)

pass <- 0L
fail <- 0L

app_dir <- Sys.getenv("FPA_TEST_APP", unset = "")
built_tmp <- FALSE
if (!nzchar(app_dir)) {
  app_dir <- tempfile("fpa-runway-app-")
  dir.create(app_dir, recursive = TRUE)
  built_tmp <- TRUE
  file.copy(file.path(root, "app.R"), file.path(app_dir, "app.R"))
  file.copy(file.path(root, "engine-modules.txt"), file.path(app_dir, "engine-modules.txt"))
  dir.create(file.path(app_dir, "R"), recursive = TRUE)
  file.copy(list.files(file.path(root, "R"), full.names = TRUE), file.path(app_dir, "R"))
  if (dir.exists(file.path(root, "www"))) {
    dir.create(file.path(app_dir, "www"), recursive = TRUE)
    www_files <- list.files(file.path(root, "www"), recursive = TRUE, full.names = TRUE)
    for (wf in www_files) {
      rel <- substring(wf, nchar(file.path(root, "www")) + 2L)
      dest <- file.path(app_dir, "www", rel)
      dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
      file.copy(wf, dest)
    }
  }
  dir.create(file.path(app_dir, "input"), recursive = TRUE)
  fix_in <- file.path(root, "data", "fixtures", "input")
  for (nm in list.files(fix_in)) {
    file.copy(file.path(fix_in, nm), file.path(app_dir, "input", nm), overwrite = TRUE)
  }
  cfg <- jsonlite::fromJSON(fpa_fixture_config(root), simplifyVector = FALSE)
  cfg$paths$working_root_hint <- app_dir
  cfg$paths$pnl_actuals <- file.path(app_dir, "input", "pnl.csv")
  cfg$paths$opening_bs <- file.path(app_dir, "input", "bs-opening.csv")
  cfg$paths$budget <- file.path(app_dir, "input", "budget.csv")
  cfg$paths$assumptions <- file.path(app_dir, "input", "parametres.csv")
  cfg$paths$decisions <- file.path(app_dir, "input", "investissements-emprunts.csv")
  cfg$paths$ops_other <- file.path(app_dir, "input", "volumes.csv")
  jsonlite::write_json(cfg, file.path(app_dir, "fpa-config.json"), auto_unbox = TRUE, pretty = TRUE, null = "null")
  invisible(fpa_run(file.path(app_dir, "fpa-config.json"), write = TRUE, stop_on_error = TRUE))
}

child <- file.path(app_dir, "_runway_testserver.R")
writeLines(c(
  "pass <- 0L",
  "fail <- 0L",
  "check <- function(label, ok) {",
  "  if (isTRUE(ok)) { pass <<- pass + 1L; cat('PASS', label, '\\n') }",
  "  else { fail <<- fail + 1L; cat('FAIL', label, '\\n') }",
  "}",
  "source('app.R', encoding = 'UTF-8')",
  "if (!requireNamespace('shiny', quietly = TRUE)) {",
  "  check('shiny is available for the runway testServer', FALSE)",
  "} else {",
  "  shiny::testServer(server, {",
  "    session$setInputs(main_nav = 'Synthèse')",
  "    session$flushReact()",
  "    maps0 <- session$userData$runway_maps %||% 0L",
  "    check('runway is not mapped before Simulations is visited', identical(as.integer(maps0), 0L))",
  "    t0 <- Sys.time()",
  "    session$setInputs(main_nav = 'Simulations')",
  "    session$flushReact()",
  "    maps1 <- session$userData$runway_maps %||% 0L",
  "    open_s <- as.numeric(difftime(Sys.time(), t0, units = 'secs'))",
  "    cat('SIMULATIONS_FIRST_OPEN_S=', round(open_s, 2), '\\n')",
  "    check('runway is mapped on the first Simulations visit', as.integer(maps1) >= 1L)",
  "    session$setInputs(main_nav = 'Synthèse')",
  "    session$flushReact()",
  "    session$setInputs(main_nav = 'Simulations')",
  "    session$flushReact()",
  "    maps2 <- session$userData$runway_maps %||% 0L",
  "    check('returning to Simulations does not remap the runway', identical(as.integer(maps2), as.integer(maps1)))",
  "  })",
  "}",
  "cat('\\nPASS', pass, 'FAIL', fail, '\\n')",
  "if (fail > 0L) quit(status = 1)"
), child, useBytes = TRUE)

rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
old <- getwd()
setwd(app_dir)
on.exit(setwd(old), add = TRUE)
out <- suppressWarnings(system2(rscript, shQuote(child), stdout = TRUE, stderr = TRUE))
code <- attr(out, "status")
if (is.null(code)) code <- 0L
cat(paste(out, collapse = "\n"), "\n")
for (line in out) {
  if (grepl("^PASS ", line) && !grepl("^PASS [0-9]", line)) pass <- pass + 1L
  if (grepl("^FAIL ", line) && !grepl("^FAIL [0-9]", line)) fail <- fail + 1L
}
if (!identical(as.integer(code), 0L) && fail == 0L) {
  fail <- fail + 1L
  cat("FAIL child testServer exited", code, "\n")
}
if (built_tmp) unlink(app_dir, recursive = TRUE)
cat("\nPASS", pass, "FAIL", fail, "\n")
if (fail > 0L) quit(status = 1)
