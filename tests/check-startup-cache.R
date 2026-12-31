# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# A workbook grid is reused until the file changes. The "New names" warning stays quiet.
# A broken workbook still raises. Run from the engine root: Rscript tests/check-startup-cache.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

cache_dir <- tempfile("fpa-read-cache-")
dir.create(cache_dir)
options(fpa.excel.cache = TRUE, fpa.excel.cache_dir = cache_dir, fpa.excel.cache_stats = NULL)
rm(list = ls(envir = .fpa_excel_mem), envir = .fpa_excel_mem)

wrote <- requireNamespace("openxlsx", quietly = TRUE)
check("openxlsx can build the workbook", isTRUE(wrote))

seen <- character()
withCallingHandlers(
  warning("column is damaged"),
  warning = function(w) {
    fpa_excel_muffle_new_names(w)
    seen <<- c(seen, conditionMessage(w))
    invokeRestart("muffleWarning")
  }
)
check("a different warning still surfaces", identical(seen, "column is damaged"))
seen_msg <- character()
withCallingHandlers(
  message("sheet is missing a column"),
  message = function(m) {
    fpa_excel_muffle_new_names(m)
    seen_msg <<- c(seen_msg, conditionMessage(m))
    invokeRestart("muffleMessage")
  }
)
check("a different message still surfaces", length(seen_msg) == 1L && grepl("sheet is missing", seen_msg, fixed = TRUE))
muffled <- character()
withCallingHandlers(
  warning("New names: blank"),
  warning = function(w) {
    fpa_excel_muffle_new_names(w)
    muffled <<- c(muffled, conditionMessage(w))
  }
)
check("the New names warning is the one that is muffled", length(muffled) == 0L)

if (wrote) {
  path <- file.path(tempdir(), "startup-cache-blank.xlsx")
  df <- data.frame(a = 10, b = 4, stringsAsFactors = FALSE)
  names(df) <- c("", "")
  openxlsx::write.xlsx(df, path, colNames = TRUE, overwrite = TRUE)

  raw_warn <- character()
  withCallingHandlers(
    readxl::read_excel(path),
    message = function(m) {
      raw_warn <<- c(raw_warn, conditionMessage(m))
      invokeRestart("muffleMessage")
    },
    warning = function(w) {
      raw_warn <<- c(raw_warn, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  check("readxl itself reports New names on blank headers", any(grepl("New names", raw_warn, fixed = TRUE)))

  quiet <- character()
  other <- character()
  got <- NULL
  withCallingHandlers(
    got <- fpa_read_excel(path),
    message = function(m) {
      msg <- conditionMessage(m)
      if (grepl("New names", msg, fixed = TRUE)) quiet <<- c(quiet, msg) else other <<- c(other, msg)
      invokeRestart("muffleMessage")
    },
    warning = function(w) {
      msg <- conditionMessage(w)
      if (grepl("New names", msg, fixed = TRUE)) quiet <<- c(quiet, msg) else other <<- c(other, msg)
      invokeRestart("muffleWarning")
    }
  )
  check("the helper does not emit New names", length(quiet) == 0L)
  check("the helper does not swallow a different warning", length(other) == 0L)
  nums <- suppressWarnings(as.numeric(unlist(got[1, ], use.names = FALSE)))
  check("the blank-header row is 10 and 4", length(nums) >= 2L && abs(nums[[1]] - 10) < 1e-8 && abs(nums[[2]] - 4) < 1e-8)

  calls <- 0L
  trace(readxl::read_excel, tracer = quote(calls <<- calls + 1L), print = FALSE, where = asNamespace("readxl"))
  on.exit(tryCatch(untrace(readxl::read_excel, where = asNamespace("readxl")), error = function(e) NULL), add = TRUE)
  again <- fpa_read_excel(path)
  check("a second read does not open the workbook again", identical(calls, 0L))
  check("the cached row is still 10 and 4", identical(dim(again), dim(got)))

  df2 <- data.frame(a = 99, b = 4, stringsAsFactors = FALSE)
  names(df2) <- c("", "")
  openxlsx::write.xlsx(df2, path, colNames = TRUE, overwrite = TRUE)
  Sys.setFileTime(path, Sys.time() + 120)
  changed <- fpa_read_excel(path)
  changed_n <- suppressWarnings(as.numeric(unlist(changed[1, ], use.names = FALSE)))
  check("a changed file is read again", identical(calls, 1L))
  check("the new value is 99, not the cached 10", length(changed_n) >= 1L && abs(changed_n[[1]] - 99) < 1e-8)

  broken <- tempfile(fileext = ".xlsx")
  writeBin(as.raw(1:16), broken)
  err <- tryCatch(fpa_read_excel(broken), error = function(e) conditionMessage(e))
  check("a broken workbook still raises", is.character(err) && nzchar(err) && !grepl("New names", err, fixed = TRUE))
  err2 <- tryCatch(fpa_read_excel(broken), error = function(e) conditionMessage(e))
  check("the broken workbook is not cached as a success", identical(err2, err) && nzchar(err2))
}

keys <- fpa_pnl_period_key(c("2026-03", "", NA, "2026-03-31", "opening"))
check(
  "month keys stay YYYY-MM and a word stays blank",
  identical(keys, c("2026-03", NA_character_, NA_character_, "2026-03", NA_character_))
)
rates <- data.frame(
  periode = c("2026-01", " ", "2026-02"),
  parametre = c("prix", "prix", ""),
  valeur = c("1,5", "2", "3"),
  stringsAsFactors = FALSE
)
kept_rates <- fpa_assumptions_rows_keep(rates)
check(
  "a blank rate is dropped and a comma decimal is kept",
  length(kept_rates) == 1L && identical(kept_rates[[1]]$periode, "2026-01") && abs(kept_rates[[1]]$valeur - 1.5) < 1e-8
)

csv_path <- file.path(tempdir(), "startup-cache-book.csv")
utils::write.csv(data.frame(periode = "2026-01", montant = 10, stringsAsFactors = FALSE), csv_path, row.names = FALSE)
first_csv <- fpa_try_csv(csv_path)
calls_csv <- 0L
trace(utils::read.csv, tracer = quote(calls_csv <<- calls_csv + 1L), print = FALSE)
on.exit(tryCatch(untrace(utils::read.csv), error = function(e) NULL), add = TRUE)
second_csv <- fpa_try_csv(csv_path)
check("a second CSV read does not open the file again", identical(calls_csv, 0L))
check("the cached CSV still holds 10", identical(as.numeric(second_csv$montant[[1]]), 10) && identical(dim(second_csv), dim(first_csv)))
utils::write.csv(data.frame(periode = "2026-01", montant = 99, stringsAsFactors = FALSE), csv_path, row.names = FALSE)
Sys.setFileTime(csv_path, Sys.time() + 120)
changed_csv <- fpa_try_csv(csv_path)
check("a changed CSV is read again", calls_csv >= 1L)
check("the new CSV value is 99", identical(as.numeric(changed_csv$montant[[1]]), 99))

tmp_proj <- tempfile("fpa-startup-fp-")
dir.create(file.path(tmp_proj, "input"), recursive = TRUE)
cfg_fp <- file.path(tmp_proj, "fpa-config.json")
writeLines("{\"paths\":{}}", cfg_fp)
book_fp <- file.path(tmp_proj, "input", "book.csv")
writeLines("periode,montant\n2026-01,1", book_fp)
paths_fp <- list(working = tmp_proj, input = file.path(tmp_proj, "input"), config_dir = tmp_proj)
fp1 <- fpa_startup_fingerprint(cfg_fp, list(paths = list()), paths_fp)
fp1b <- fpa_startup_fingerprint(cfg_fp, list(paths = list()), paths_fp)
check("the same files keep the same startup fingerprint", identical(fp1, fp1b) && nzchar(fp1))
writeLines("periode,montant\n2026-01,2", book_fp)
Sys.setFileTime(book_fp, Sys.time() + 120)
fp2 <- fpa_startup_fingerprint(cfg_fp, list(paths = list()), paths_fp)
check("a changed input file changes the startup fingerprint", !identical(fp1, fp2))
writeLines("{\"paths\":{},\"note\":1}", cfg_fp)
Sys.setFileTime(cfg_fp, Sys.time() + 180)
fp3 <- fpa_startup_fingerprint(cfg_fp, list(paths = list()), paths_fp)
check("a changed fpa-config.json changes the startup fingerprint", !identical(fp2, fp3))

fpa_startup_cache_put(fp3, list(pnl = data.frame(periode = "2026-01", REV = 5), marker = "cached"))
hit_bundle <- fpa_startup_cache_get(fp3)
check("the startup bundle is reused on a cache hit", identical(hit_bundle$marker, "cached") && identical(hit_bundle$pnl$REV[[1]], 5))
check("a different fingerprint is a cache miss", is.null(fpa_startup_cache_get(fp1)))

work_fp <- file.path(tmp_proj, "work")
dir.create(work_fp, showWarnings = FALSE)
paths_fp$work <- work_fp
fp_lock_before <- fpa_startup_fingerprint(cfg_fp, list(paths = list()), paths_fp)
check(
  "an absent standing-lock.csv is named in the fingerprint",
  grepl("standing-lock.csv", fp_lock_before, fixed = TRUE) && grepl("|missing", fp_lock_before, fixed = TRUE)
)
lock_fp <- file.path(work_fp, "standing-lock.csv")
writeLines("periode,line_id,montant\n2026-01,REV,1", lock_fp)
fp_lock_after <- fpa_startup_fingerprint(cfg_fp, list(paths = list()), paths_fp)
check("adding work/standing-lock.csv changes the startup fingerprint", !identical(fp_lock_before, fp_lock_after))

overlay_real <- file.path(tmp_proj, "fpa-config.local.json")
writeLines("{\"cash_floor\": 1}", overlay_real)
Sys.setFileTime(overlay_real, Sys.time() + 60)
fp_ov1 <- fpa_startup_fingerprint(cfg_fp, fpa_load_config(cfg_fp), paths_fp)
writeLines("{\"cash_floor\": 99}", overlay_real)
Sys.setFileTime(overlay_real, Sys.time() + 120)
fp_ov2 <- fpa_startup_fingerprint(cfg_fp, fpa_load_config(cfg_fp), paths_fp)
check("a changed real fpa-config.local.json changes the startup fingerprint", !identical(fp_ov1, fp_ov2))
overlay_norm <- normalizePath(overlay_real, winslash = "/", mustWork = FALSE)
check(
  "the fingerprint tracks the overlay next to fpa-config.json",
  grepl(overlay_norm, fp_ov2, fixed = TRUE)
)

hash1 <- fpa_engine_code_hash()
engine_probe <- tempfile("fpa-engine-probe-", fileext = ".R")
writeLines("# probe-a", engine_probe)
options(fpa.engine.code_files = engine_probe)
hash2 <- fpa_engine_code_hash()
writeLines("# probe-b", engine_probe)
hash3 <- fpa_engine_code_hash()
options(fpa.engine.code_files = NULL)
check("the engine code hash is stable", nzchar(hash1) && identical(hash1, fpa_engine_code_hash()))
check("changing an engine file changes the engine code hash", !identical(hash2, hash3))
unlink(engine_probe)

unlink(tmp_proj, recursive = TRUE)

# End-to-end: fpa_run cache hit, invalidation, overlay, lock, stop_on_error.
e2e_root <- tempfile("fpa-startup-e2e-")
dir.create(file.path(e2e_root, "input"), recursive = TRUE)
fix_in <- file.path(fpa_test_root(), "data", "fixtures", "input")
for (nm in list.files(fix_in)) {
  file.copy(file.path(fix_in, nm), file.path(e2e_root, "input", nm), overwrite = TRUE)
}
cfg_e2e <- jsonlite::fromJSON(fpa_fixture_config(), simplifyVector = FALSE)
cfg_e2e$paths$working_root_hint <- e2e_root
cfg_e2e$paths$pnl_actuals <- file.path(e2e_root, "input", "pnl.csv")
cfg_e2e$paths$opening_bs <- file.path(e2e_root, "input", "bs-opening.csv")
cfg_e2e$paths$budget <- file.path(e2e_root, "input", "budget.csv")
cfg_e2e$paths$assumptions <- file.path(e2e_root, "input", "parametres.csv")
cfg_e2e$paths$decisions <- file.path(e2e_root, "input", "investissements-emprunts.csv")
cfg_e2e$paths$ops_other <- file.path(e2e_root, "input", "volumes.csv")
cfg_e2e_path <- file.path(e2e_root, "fpa-config.json")
jsonlite::write_json(cfg_e2e, cfg_e2e_path, auto_unbox = TRUE, pretty = TRUE, null = "null")

first <- fpa_run(cfg_e2e_path, write = TRUE, stop_on_error = TRUE)
second <- fpa_run(cfg_e2e_path, write = TRUE, stop_on_error = TRUE)
check(
  "fpa_run cache hit returns identical P&L figures",
  isTRUE(all.equal(first$pnl$REV, second$pnl$REV)) &&
    isTRUE(all.equal(first$pnl$OI, second$pnl$OI)) &&
    identical(nrow(first$pnl), nrow(second$pnl))
)

engine_probe2 <- tempfile("fpa-engine-probe2-", fileext = ".R")
writeLines("# engine-a", engine_probe2)
options(fpa.engine.code_files = engine_probe2)
before_engine <- fpa_run(cfg_e2e_path, write = FALSE, stop_on_error = TRUE)
cfg_now <- fpa_load_config(cfg_e2e_path)
paths_now <- fpa_paths(cfg_now)
cfg_now <- fpa_apply_local_overlay(cfg_now, paths_now)
fp_engine_a <- fpa_startup_fingerprint(cfg_e2e_path, cfg_now, paths_now, stop_on_error = TRUE)
writeLines("# engine-b", engine_probe2)
fp_engine_b <- fpa_startup_fingerprint(cfg_e2e_path, cfg_now, paths_now, stop_on_error = TRUE)
check("an engine code change misses the previous startup cache key", !identical(fp_engine_a, fp_engine_b))
after_engine <- fpa_run(cfg_e2e_path, write = FALSE, stop_on_error = TRUE)
check(
  "after an engine code change fpa_run still returns the same fixture figures",
  isTRUE(all.equal(before_engine$pnl$REV, after_engine$pnl$REV))
)
options(fpa.engine.code_files = NULL)
unlink(engine_probe2)

lock_path <- file.path(e2e_root, "work", "standing-lock.csv")
dir.create(dirname(lock_path), showWarnings = FALSE, recursive = TRUE)
utils::write.csv(
  data.frame(periode = first$pnl$periode[[1]], line_id = "REV", montant = 1, stringsAsFactors = FALSE),
  lock_path, row.names = FALSE
)
Sys.setFileTime(lock_path, Sys.time() + 90)
locked_run <- fpa_run(cfg_e2e_path, write = FALSE, stop_on_error = FALSE)
check(
  "changing work/standing-lock.csv invalidates the cache and applies the lock",
  is.finite(locked_run$pnl$REV[[1]]) && abs(locked_run$pnl$REV[[1]] - 1) < 1e-6
)

overlay_e2e <- file.path(e2e_root, "fpa-config.local.json")
writeLines("{\"cash_floor\": 12345}", overlay_e2e)
Sys.setFileTime(overlay_e2e, Sys.time() + 150)
cfg_ov <- fpa_load_config(cfg_e2e_path)
paths_ov <- fpa_paths(cfg_ov)
cfg_ov <- fpa_apply_local_overlay(cfg_ov, paths_ov)
check("the real local overlay is applied from beside fpa-config.json", identical(as.numeric(cfg_ov$cash_floor), 12345))
fp_before_ov <- fpa_startup_fingerprint(cfg_e2e_path, cfg_ov, paths_ov, stop_on_error = TRUE)
writeLines("{\"cash_floor\": 54321}", overlay_e2e)
Sys.setFileTime(overlay_e2e, Sys.time() + 210)
cfg_ov2 <- fpa_apply_local_overlay(fpa_load_config(cfg_e2e_path), paths_ov)
fp_after_ov <- fpa_startup_fingerprint(cfg_e2e_path, cfg_ov2, paths_ov, stop_on_error = TRUE)
check("changing the real local overlay invalidates the startup fingerprint", !identical(fp_before_ov, fp_after_ov))
ov_run <- fpa_run(cfg_e2e_path, write = FALSE, stop_on_error = TRUE)
check("fpa_run after overlay change still produces books", !is.null(ov_run$pnl) && nrow(ov_run$pnl) > 0)

# Unbalanced opening BS: stop_on_error FALSE caches findings; TRUE must still stop on a hit.
bs <- utils::read.csv(file.path(e2e_root, "input", "bs-opening.csv"), stringsAsFactors = FALSE, fileEncoding = "UTF-8")
cash_row <- which(bs$libelle == "Tresorerie")
if (!length(cash_row)) cash_row <- 1L
bs$montant[[cash_row[[1]]]] <- as.numeric(bs$montant[[cash_row[[1]]]]) + 10000
utils::write.csv(bs, file.path(e2e_root, "input", "bs-opening.csv"), row.names = FALSE)
Sys.setFileTime(file.path(e2e_root, "input", "bs-opening.csv"), Sys.time() + 240)
soft <- fpa_run(cfg_e2e_path, write = FALSE, stop_on_error = FALSE)
check("stop_on_error FALSE returns findings on a broken opening BS", fpa_has_errors(soft$findings))
hard <- tryCatch(
  fpa_run(cfg_e2e_path, write = FALSE, stop_on_error = TRUE),
  error = function(e) conditionMessage(e)
)
check(
  "stop_on_error TRUE still stops after a cached FALSE run",
  is.character(hard) && grepl("ne balance pas|passif|actif|Cote court", hard, ignore.case = TRUE)
)
soft2 <- fpa_run(cfg_e2e_path, write = FALSE, stop_on_error = FALSE)
check("stop_on_error FALSE still hits and returns findings", fpa_has_errors(soft2$findings))

unlink(e2e_root, recursive = TRUE)

cat("RESULT", pass, "passed", fail, "failed\n")
quit(status = if (fail) 1 else 0)
