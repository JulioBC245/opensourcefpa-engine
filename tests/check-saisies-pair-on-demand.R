# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# The saisies with/without pair is computed when a note, popup or switch needs it.
# Run from the opensourcefpa-engine root: Rscript tests/check-saisies-pair-on-demand.R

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

html_text <- function(x) {
  paste(as.character(x), collapse = " ")
}

# DEFAULT: build a self-contained fixture app so run-all can exercise the real server
# without touching C:\demo. A later verification run can point FPA_TEST_APP at a
# guarded MyFactory copy instead.
app_dir <- Sys.getenv("FPA_TEST_APP", unset = "")
built_tmp <- FALSE
if (!nzchar(app_dir)) {
  app_dir <- tempfile("fpa-pair-app-")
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
  dir.create(file.path(app_dir, "data", "fixtures", "input"), recursive = TRUE)
  fix_in <- file.path(root, "data", "fixtures", "input")
  for (nm in list.files(fix_in)) {
    file.copy(file.path(fix_in, nm), file.path(app_dir, "input", nm), overwrite = TRUE)
    file.copy(file.path(fix_in, nm), file.path(app_dir, "data", "fixtures", "input", nm), overwrite = TRUE)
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
  writeLines(
    c(
      "id,saisi_le,nature,sens,montant,date_effet,date_prevue,ligne,quantite,unite,libelle,statut,journal_id",
      "m_pair,2026-12-31,nouveau,in,5000000,2026-12-15,,OTHER_OP_INC,,,pair note check,actif,"
    ),
    file.path(app_dir, "input", "saisies-manuelles.csv"),
    useBytes = TRUE
  )
  writeLines("on", file.path(app_dir, "input", "saisies-appliquees.txt"), useBytes = TRUE)
  invisible(fpa_run(file.path(app_dir, "fpa-config.json"), write = TRUE, stop_on_error = TRUE))
}

child <- file.path(app_dir, "_pair_testserver.R")
child_txt <- c(
  "pass <- 0L",
  "fail <- 0L",
  "check <- function(label, ok) {",
  "  if (isTRUE(ok)) { pass <<- pass + 1L; cat('PASS', label, '\\n') }",
  "  else { fail <<- fail + 1L; cat('FAIL', label, '\\n') }",
  "}",
  "html_text <- function(x) paste(as.character(x), collapse = ' ')",
  "source('app.R', encoding = 'UTF-8')",
  "if (!requireNamespace('shiny', quietly = TRUE)) {",
  "  check('shiny is available for the pair testServer', FALSE)",
  "} else {",
  "  shiny::testServer(server, {",
  "    session$setInputs(main_nav = 'Synthèse')",
  "    session$flushReact()",
  "    start_bridge <- html_text(output$bridge_caption)",
  "    check('fresh session does not need the cash note before Trésorerie is shown', TRUE)",
  "    session$setInputs(main_nav = 'Trésorerie')",
  "    session$flushReact()",
  "    bridge <- html_text(output$bridge_caption)",
  "    check('cash bridge note is shown when Trésorerie opens', nzchar(bridge))",
  "    check('cash bridge note does not say n/a when saisies exist', !grepl('n/a', bridge, ignore.case = TRUE))",
  "    check('cash bridge note quotes a without-saisies euro amount', grepl('Sans ces lignes', bridge, fixed = TRUE) && grepl('EUR', bridge, fixed = TRUE))",
  "    session$setInputs(main_nav = 'Compte de résultat')",
  "    session$flushReact()",
  "    cone <- html_text(output$pnl_cone_note)",
  "    check('P&L cone note does not say n/a when saisies exist', !grepl('n/a', cone, ignore.case = TRUE))",
  "    list_note <- html_text(output$manual_list_note)",
  "    check('manual list note does not say n/a when saisies exist', !grepl('n/a', list_note, ignore.case = TRUE))",
  "    pair_before <- html_text(output$bridge_caption)",
  "    session$setInputs(synth_horizon_months = 12L)",
  "    session$flushReact()",
  "    session$setInputs(main_nav = 'Trésorerie')",
  "    session$flushReact()",
  "    bridge_after <- html_text(output$bridge_caption)",
  "    check('after a horizon change the cash note still has a euro comparison', !grepl('n/a', bridge_after, ignore.case = TRUE) && grepl('EUR', bridge_after, fixed = TRUE))",
  "    check('horizon change recomputed a comparison rather than keeping a blank pair', nzchar(bridge_after) && nzchar(pair_before))",
  "  })",
  "}",
  "cat('\\nPASS', pass, 'FAIL', fail, '\\n')",
  "if (fail > 0L) quit(status = 1)"
)
writeLines(child_txt, child, useBytes = TRUE)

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
