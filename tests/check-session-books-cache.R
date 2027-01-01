# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Session-ready books are cached with the startup fingerprint.
# Run from the opensourcefpa-engine root: Rscript tests/check-session-books-cache.R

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

cache_dir <- tempfile("fpa-session-cache-")
dir.create(cache_dir, recursive = TRUE)
options(fpa.excel.cache = TRUE, fpa.excel.cache_dir = cache_dir, fpa.excel.cache_stats = NULL)

e2e_root <- tempfile("fpa-session-e2e-")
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
cfg$paths$decisions <- file.path(e2e_root, "input", "investissements-emprunts.csv")
cfg$paths$ops_other <- file.path(e2e_root, "input", "volumes.csv")
cfg_path <- file.path(e2e_root, "fpa-config.json")
jsonlite::write_json(cfg, cfg_path, auto_unbox = TRUE, pretty = TRUE, null = "null")
invisible(fpa_run(cfg_path, write = TRUE, stop_on_error = TRUE))

fp1 <- fpa_session_ready_fingerprint(cfg_path)
check("session fingerprint is not empty", nzchar(fp1))
check("session fingerprint includes the engine code hash", grepl(fpa_engine_code_hash(), fp1, fixed = TRUE))
old_run_file <- .fpa_engine_run_file
old_root_opt <- getOption("fpa.engine_code_root")
.fpa_engine_run_file <- ""
app_root <- root
check("Shiny can still find the engine root from app_root when ofile is missing", identical(
  normalizePath(fpa_engine_code_root(), winslash = "/", mustWork = FALSE),
  normalizePath(root, winslash = "/", mustWork = FALSE)
))
check("startup cache stays ready when ofile is missing and app_root is set", isTRUE(fpa_startup_cache_ready()))
rm(app_root)
options(fpa.engine_code_root = root)
check("Shiny can still find the engine root from the app.R option when ofile is missing", identical(
  normalizePath(fpa_engine_code_root(), winslash = "/", mustWork = FALSE),
  normalizePath(root, winslash = "/", mustWork = FALSE)
))
check("startup cache stays ready when ofile is missing and the engine-root option is set", isTRUE(fpa_startup_cache_ready()))
options(fpa.engine_code_root = NULL)
check("missing ofile does not fall back to the working directory", !nzchar(fpa_engine_code_root()))
.fpa_engine_run_file <- old_run_file
options(fpa.engine_code_root = old_root_opt)

# Shiny autoload eval()s R/fpa-run.R and leaves ofile empty.
if (requireNamespace("shiny", quietly = TRUE)) {
  shiny_env <- new.env(parent = globalenv())
  shiny_env$..stacktraceon.. <- function(x) x
  shiny_file <- file.path(root, "R", "fpa-run.R")
  source_utf8 <- get("sourceUTF8", envir = asNamespace("shiny"))
  helpers <- sort(list.files(file.path(root, "R"), pattern = "\\.[Rr]$", full.names = TRUE))
  for (f in helpers) source_utf8(f, envir = shiny_env)
  check("Shiny sourceUTF8 still records the fpa-run.R path", identical(
    normalizePath(shiny_env$.fpa_engine_run_file, winslash = "/", mustWork = FALSE),
    normalizePath(shiny_file, winslash = "/", mustWork = FALSE)
  ))
  check("Shiny sourceUTF8 leaves the startup cache ready", isTRUE(shiny_env$fpa_startup_cache_ready()))
} else {
  check("Shiny sourceUTF8 still records the fpa-run.R path", FALSE)
  check("Shiny sourceUTF8 leaves the startup cache ready", FALSE)
}
check("app.R records the engine root option", grepl("options(fpa.engine_code_root = app_root)", paste(readLines(file.path(root, "app.R"), encoding = "UTF-8", warn = FALSE), collapse = "\n"), fixed = TRUE))

apply_path <- fpa_manual_apply_path(fpa_load_config(cfg_path))
dir.create(dirname(apply_path), showWarnings = FALSE, recursive = TRUE)
writeLines("on", apply_path, useBytes = TRUE)
fp_on <- fpa_session_ready_fingerprint(cfg_path)
Sys.sleep(1.1)
writeLines("on", apply_path, useBytes = TRUE)
fp_on_again <- fpa_session_ready_fingerprint(cfg_path)
check("rewriting the saisies flag with the same value keeps the session fingerprint", identical(fp_on, fp_on_again))

writeLines("off", apply_path, useBytes = TRUE)
fp_off <- fpa_session_ready_fingerprint(cfg_path)
check("changing the saisies flag changes the session fingerprint", !identical(fp_on, fp_off))
writeLines(c("on", "later-line-change"), apply_path, useBytes = TRUE)
fp_later <- fpa_session_ready_fingerprint(cfg_path)
check("changing a later line of saisies-appliquees.txt misses the session fingerprint", !identical(fp_on, fp_later))
writeLines("on", apply_path, useBytes = TRUE)

pnl_in <- file.path(e2e_root, "input", "pnl.csv")
Sys.setFileTime(pnl_in, Sys.time() + 120)
fp_pnl <- fpa_session_ready_fingerprint(cfg_path)
check("changing an input file changes the session fingerprint", !identical(fp_on, fp_pnl))
Sys.setFileTime(pnl_in, Sys.time())

cfg2 <- jsonlite::fromJSON(cfg_path, simplifyVector = FALSE)
cfg2$currency <- "EUR "
jsonlite::write_json(cfg2, cfg_path, auto_unbox = TRUE, pretty = TRUE, null = "null")
fp_cfg <- fpa_session_ready_fingerprint(cfg_path)
check("changing the config changes the session fingerprint", !identical(fpa_session_ready_fingerprint(cfg_path), fp_on) || !identical(fp_cfg, fp_on))
# Restore a readable config for the load checks.
jsonlite::write_json(cfg, cfg_path, auto_unbox = TRUE, pretty = TRUE, null = "null")

check("a missing session cache entry is a miss", is.null(fpa_session_ready_get(fp1)))
payload <- list(ok = TRUE, marker = "session-books")
fpa_session_ready_put(fp1, payload)
hit <- fpa_session_ready_get(fp1)
check("a stored session pack is read back", is.list(hit) && identical(hit$marker, "session-books"))
check("a different fingerprint misses the session pack", is.null(fpa_session_ready_get(fp_off)))

pair <- list(books = list(on = 1, off = 2), pair = list(with = 10, without = 9))
fpa_session_pair_put(fp1, pair)
pair_hit <- fpa_session_pair_get(fp1)
check("a stored saisies pair is read back", is.list(pair_hit) && identical(pair_hit$pair$with, 10))
check("a changed saisies flag misses the stored pair", is.null(fpa_session_pair_get(fp_off)))

txt <- paste(readLines(file.path(root, "app.R"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
check("app.R loads session books through the cache", grepl("hit <- tryCatch(fpa_session_ready_get(fp)", txt, fixed = TRUE))
check("the saisies pair observer restores a cached pair", grepl("cached_pair <- if (nzchar(fp)) tryCatch(fpa_session_pair_get(fp)", txt, fixed = TRUE))
check("a cached pair still applies a pending switch", grepl("if (is.list(cached_pair) && is.list(cached_pair$books) && is.list(cached_pair$pair))", txt, fixed = TRUE) && grepl("pending <- shiny::isolate(manual_want())", txt, fixed = TRUE))
check("the saisies pair observer stores a computed pair", grepl("fpa_session_pair_put(fp, list(books = books, pair = pair))", txt, fixed = TRUE) && grepl("pair_ready", txt, fixed = TRUE))

unlink(e2e_root, recursive = TRUE)
unlink(cache_dir, recursive = TRUE)

cat("\nPASS", pass, "FAIL", fail, "\n")
if (fail > 0L) quit(status = 1)
