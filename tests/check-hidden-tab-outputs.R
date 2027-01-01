# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Hidden-tab outputs wait for the first visit, then stay after leaving and returning.
# Run from the opensourcefpa-engine root: Rscript tests/check-hidden-tab-outputs.R

source("tests/helpers.R", encoding = "UTF-8")
root <- fpa_test_bootstrap()
fpa_ensure_fixtures(root)

pass <- 0L
fail <- 0L

app_dir <- Sys.getenv("FPA_TEST_APP", unset = "")
built_tmp <- FALSE
if (!nzchar(app_dir)) {
  app_dir <- tempfile("fpa-hidden-app-")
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

child <- file.path(app_dir, "_hidden_tab_testserver.R")
writeLines(c(
  "pass <- 0L",
  "fail <- 0L",
  "check <- function(label, ok) {",
  "  if (isTRUE(ok)) { pass <<- pass + 1L; cat('PASS', label, '\\n') }",
  "  else { fail <<- fail + 1L; cat('FAIL', label, '\\n') }",
  "}",
  "html_text <- function(x) paste(as.character(x), collapse = ' ')",
  "silent <- function(x) {",
  "  txt <- html_text(x)",
  "  !nzchar(txt) || grepl('shiny-silent|silent', txt, ignore.case = TRUE)",
  "}",
  "source('app.R', encoding = 'UTF-8')",
  "if (!requireNamespace('shiny', quietly = TRUE)) {",
  "  check('shiny is available for the hidden-tab testServer', FALSE)",
  "} else {",
  "  shiny::testServer(server, {",
  "    session$setInputs(main_nav = 'Synthèse')",
  "    session$flushReact()",
  "    before_close <- tryCatch(html_text(output$close_fact_steps), error = function(e) '')",
  "    before_cmp <- tryCatch(html_text(output$close_fact_cmp), error = function(e) '')",
  "    before_hero <- tryCatch(html_text(output$var_fact_hero), error = function(e) '')",
  "    check('Clôture steps stay empty before the first visit', silent(before_close))",
  "    check('Clôture compare fact stays empty before the first visit', silent(before_cmp))",
  "    check('Écarts hero stays empty before the first visit', silent(before_hero))",
  "    session$setInputs(main_nav = 'Clôture')",
  "    session$flushReact()",
  "    close_visit <- html_text(output$close_fact_steps)",
  "    cmp_visit <- html_text(output$close_fact_cmp)",
  "    check('Clôture steps render on the first visit', nzchar(close_visit) && !silent(close_visit))",
  "    check('Clôture compare fact renders on the first visit', nzchar(cmp_visit) && !silent(cmp_visit))",
  "    session$setInputs(main_nav = 'Synthèse')",
  "    session$flushReact()",
  "    close_left <- html_text(output$close_fact_steps)",
  "    cmp_left <- html_text(output$close_fact_cmp)",
  "    check('leaving Clôture keeps the steps output', identical(close_left, close_visit))",
  "    check('leaving Clôture keeps the compare fact', identical(cmp_left, cmp_visit))",
  "    session$setInputs(main_nav = 'Clôture')",
  "    session$flushReact()",
  "    close_back <- html_text(output$close_fact_steps)",
  "    check('returning to Clôture keeps the same steps output', identical(close_back, close_visit))",
  "    session$setInputs(main_nav = 'Écarts')",
  "    session$flushReact()",
  "    hero_visit <- html_text(output$var_fact_hero)",
  "    check('Écarts cards render on the first visit', nzchar(hero_visit) && !silent(hero_visit))",
  "    session$setInputs(main_nav = 'Synthèse')",
  "    session$flushReact()",
  "    check('leaving Écarts keeps the hero card', identical(html_text(output$var_fact_hero), hero_visit))",
  "    session$setInputs(main_nav = 'Scénarios')",
  "    session$flushReact()",
  "    partner_visit <- html_text(output$pnl_partner)",
  "    drivers_visit <- html_text(output$pnl_drivers)",
  "    ranges_visit <- html_text(output$pnl_ranges)",
  "    check('Scénarios folds render on the first visit', (nzchar(partner_visit) && !silent(partner_visit)) || (nzchar(drivers_visit) && !silent(drivers_visit)) || (nzchar(ranges_visit) && !silent(ranges_visit)))",
  "    session$setInputs(main_nav = 'Synthèse')",
  "    session$flushReact()",
  "    check('leaving Scénarios keeps the partner output', identical(html_text(output$pnl_partner), partner_visit))",
  "    check('leaving Scénarios keeps the drivers output', identical(html_text(output$pnl_drivers), drivers_visit))",
  "    check('leaving Scénarios keeps the ranges output', identical(html_text(output$pnl_ranges), ranges_visit))",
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
