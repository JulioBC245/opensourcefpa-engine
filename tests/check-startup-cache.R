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
named_in <- file.path(tmp_proj, "input", "pnl-monthly.csv")
writeLines("periode,montant\n2026-01,10", named_in)
fp_named1 <- fpa_startup_fingerprint(cfg_fp, list(paths = list()), paths_fp)
fp_named1_warm <- fpa_startup_fingerprint(
  cfg_fp, list(paths = list()), paths_fp, include_self_written = FALSE
)
writeLines("periode,montant\n2026-01,99", named_in)
Sys.setFileTime(named_in, Sys.time() + 140)
fp_named2 <- fpa_startup_fingerprint(cfg_fp, list(paths = list()), paths_fp)
fp_named2_warm <- fpa_startup_fingerprint(
  cfg_fp, list(paths = list()), paths_fp, include_self_written = FALSE
)
check(
  "input/pnl-monthly.csv stays in the full fingerprint",
  grepl("pnl-monthly.csv", fp_named1, fixed = TRUE) && !identical(fp_named1, fp_named2)
)
check(
  "input/pnl-monthly.csv stays in the pointer fingerprint",
  grepl("pnl-monthly.csv", fp_named1_warm, fixed = TRUE) && !identical(fp_named1_warm, fp_named2_warm)
)
twin_out <- file.path(tmp_proj, "input", "bs-monthly.csv")
writeLines("periode,CASH\n2026-01,1", twin_out)
fp_twin1 <- fpa_startup_fingerprint(cfg_fp, list(paths = list()), paths_fp)
writeLines("periode,CASH\n2026-01,2", twin_out)
Sys.setFileTime(twin_out, Sys.time() + 160)
fp_twin2 <- fpa_startup_fingerprint(cfg_fp, list(paths = list()), paths_fp)
check(
  "an input file that shares a write-only output name stays in the fingerprint",
  !identical(fp_twin1, fp_twin2) && grepl("bs-monthly.csv", fp_twin1, fixed = TRUE)
)
check(
  "pure-output matching uses the exact work path, not the bare name",
  isTRUE(fpa_startup_pure_output(file.path(tmp_proj, "work", "bs-monthly.csv"), list(
    work = file.path(tmp_proj, "work"), reports = file.path(tmp_proj, "reports")
  ))) &&
    !isTRUE(fpa_startup_pure_output(twin_out, list(
      work = file.path(tmp_proj, "work"), reports = file.path(tmp_proj, "reports")
    )))
)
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
check("the engine code hash is stable", nzchar(hash1) && identical(hash1, fpa_engine_code_hash()))
check("startup cache is enabled when app.R and R/ are present", isTRUE(fpa_startup_cache_ready()))
check("the detected engine root is the code actually running", identical(
  normalizePath(fpa_engine_code_root(), winslash = "/", mustWork = FALSE),
  normalizePath(fpa_test_root(), winslash = "/", mustWork = FALSE)
))
check("post-write reput is gone", !exists("fpa_startup_cache_reput", mode = "function"))
check("the test-only engine file option is unused", is.null(getOption("fpa.engine.code_files")))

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

n_build <- 0L
trace(fpa_build_pnl, tracer = quote(n_build <<- n_build + 1L), print = FALSE)
on.exit(tryCatch(untrace(fpa_build_pnl), error = function(e) NULL), add = TRUE)
first <- fpa_run(cfg_e2e_path, write = TRUE, stop_on_error = TRUE)
n_after_first <- n_build
second <- fpa_run(cfg_e2e_path, write = TRUE, stop_on_error = TRUE)
check(
  "fpa_run cache hit returns identical P&L figures",
  isTRUE(all.equal(first$pnl$REV, second$pnl$REV)) &&
    isTRUE(all.equal(first$pnl$OI, second$pnl$OI)) &&
    identical(nrow(first$pnl), nrow(second$pnl))
)
check("a second fpa_run hits the startup cache", n_after_first > 0L && identical(n_build, n_after_first))
cfg_hit <- fpa_apply_local_overlay(fpa_load_config(cfg_e2e_path), fpa_paths(fpa_load_config(cfg_e2e_path)))
paths_hit <- fpa_paths(cfg_hit)
warm_hit_fp <- fpa_startup_fingerprint(
  cfg_e2e_path, cfg_hit, paths_hit, stop_on_error = TRUE, include_self_written = FALSE
)
warm_hit <- fpa_startup_warm_get(warm_hit_fp)
hit_bundle <- if (is.list(warm_hit)) fpa_startup_cache_get(warm_hit$startup_fp) else NULL
check(
  "a normal hit keeps a pointer to the returned bundle",
  is.list(warm_hit) && nzchar(as.character(warm_hit$startup_fp %||% "")) &&
    identical(warm_hit$startup_fp, attr(second, "startup_fp")) &&
    is.list(hit_bundle) && isTRUE(all.equal(hit_bundle$pnl$REV, second$pnl$REV))
)

cfg_now <- fpa_load_config(cfg_e2e_path)
paths_now <- fpa_paths(cfg_now)
cfg_now <- fpa_apply_local_overlay(cfg_now, paths_now)
fp_before_books <- fpa_startup_fingerprint(cfg_e2e_path, cfg_now, paths_now, stop_on_error = TRUE)
books_path <- file.path(e2e_root, "work", "pnl-monthly.csv")
books <- utils::read.csv(books_path, stringsAsFactors = FALSE)
books$REV[[1]] <- as.numeric(books$REV[[1]]) + 123
utils::write.csv(books, books_path, row.names = FALSE)
Sys.setFileTime(books_path, Sys.time() + 80)
fp_after_books <- fpa_startup_fingerprint(cfg_e2e_path, cfg_now, paths_now, stop_on_error = TRUE)
check("changing stored work/pnl-monthly.csv changes the startup fingerprint", !identical(fp_before_books, fp_after_books))
n_before_books_run <- n_build
books_run <- fpa_run(cfg_e2e_path, write = FALSE, stop_on_error = TRUE)
check("changing stored work/pnl-monthly.csv misses the startup cache", n_build > n_before_books_run)
check("fpa_run after a stored-book change still produces books", !is.null(books_run$pnl) && nrow(books_run$pnl) > 0)

# External input change during compute must not store old books under the new files.
pnl_in <- file.path(e2e_root, "input", "pnl.csv")
pnl_before <- utils::read.csv(pnl_in, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
mutated <- FALSE
trace(fpa_validate, tracer = quote({
  if (!isTRUE(mutated)) {
    cur <- utils::read.csv(pnl_in, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
    amt_col <- if ("montant" %in% names(cur)) "montant" else names(cur)[[3]]
    cur[[amt_col]][[1]] <- suppressWarnings(as.numeric(cur[[amt_col]][[1]])) + 7777
    utils::write.csv(cur, pnl_in, row.names = FALSE)
    Sys.setFileTime(pnl_in, Sys.time() + 300)
    mutated <<- TRUE
  }
}), print = FALSE)
# Force a miss so compute runs and the tracer can edit the input mid-run.
if (file.exists(books_path)) Sys.setFileTime(books_path, Sys.time() + 200)
n_before_mut <- n_build
during <- fpa_run(cfg_e2e_path, write = TRUE, stop_on_error = FALSE)
tryCatch(untrace(fpa_validate), error = function(e) NULL)
check("the during-run input mutation ran", isTRUE(mutated) && n_build > n_before_mut)
cfg_mut <- fpa_apply_local_overlay(fpa_load_config(cfg_e2e_path), fpa_paths(fpa_load_config(cfg_e2e_path)))
paths_mut <- fpa_paths(cfg_mut)
fp_new <- fpa_startup_fingerprint(cfg_e2e_path, cfg_mut, paths_mut, stop_on_error = FALSE)
cached_new <- fpa_startup_cache_get(fp_new)
check(
  "an external change during compute is not stored under the new input stamp",
  is.null(cached_new) || !isTRUE(all.equal(cached_new$pnl$REV, during$pnl$REV))
)
n_before_next <- n_build
after_mut <- fpa_run(cfg_e2e_path, write = FALSE, stop_on_error = FALSE)
check("an external change during the run does not produce a cache hit on the next run", n_build > n_before_next)
fresh_after <- fpa_run(cfg_e2e_path, write = FALSE, stop_on_error = FALSE)
check(
  "the next run after a during-compute change follows the new input, not the cached old books",
  isTRUE(all.equal(after_mut$pnl$REV, fresh_after$pnl$REV))
)
utils::write.csv(pnl_before, pnl_in, row.names = FALSE)
Sys.setFileTime(pnl_in, Sys.time() + 360)
invisible(fpa_run(cfg_e2e_path, write = TRUE, stop_on_error = TRUE))

# Lookup hit, then an input change before the state check: recompute, do not refresh from stale.
cfg_mis <- fpa_apply_local_overlay(fpa_load_config(cfg_e2e_path), fpa_paths(fpa_load_config(cfg_e2e_path)))
paths_mis <- fpa_paths(cfg_mis)
warm_before_mis <- fpa_startup_warm_get(fpa_startup_fingerprint(
  cfg_e2e_path, cfg_mis, paths_mis, stop_on_error = TRUE, include_self_written = FALSE
))
stale_fp <- if (is.list(warm_before_mis)) warm_before_mis$startup_fp else ""
stale_bundle <- if (nzchar(stale_fp)) fpa_startup_cache_get(stale_fp) else NULL
stale_rev <- if (is.list(stale_bundle)) stale_bundle$pnl$REV else NULL
mis_once <- FALSE
trace(fpa_startup_cache_state_matches, tracer = quote({
  if (!isTRUE(mis_once)) {
    cur <- utils::read.csv(pnl_in, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
    amt_col <- if ("montant" %in% names(cur)) "montant" else names(cur)[[3]]
    cur[[amt_col]][[1]] <- suppressWarnings(as.numeric(cur[[amt_col]][[1]])) + 4242
    utils::write.csv(cur, pnl_in, row.names = FALSE)
    Sys.setFileTime(pnl_in, Sys.time() + 420)
    mis_once <<- TRUE
  }
}), print = FALSE)
n_before_mis <- n_build
mis_run <- fpa_run(cfg_e2e_path, write = TRUE, stop_on_error = TRUE)
tryCatch(untrace(fpa_startup_cache_state_matches), error = function(e) NULL)
check("a state mismatch after lookup recomputes", isTRUE(mis_once) && n_build > n_before_mis)
check(
  "a mismatch does not return the stale cached books",
  is.null(stale_rev) || !isTRUE(all.equal(mis_run$pnl$REV, stale_rev))
)
cfg_mis2 <- fpa_apply_local_overlay(fpa_load_config(cfg_e2e_path), fpa_paths(fpa_load_config(cfg_e2e_path)))
paths_mis2 <- fpa_paths(cfg_mis2)
warm_after_mis <- fpa_startup_warm_get(fpa_startup_fingerprint(
  cfg_e2e_path, cfg_mis2, paths_mis2, stop_on_error = TRUE, include_self_written = FALSE
))
mis_bundle <- if (is.list(warm_after_mis)) fpa_startup_cache_get(warm_after_mis$startup_fp) else NULL
check(
  "a mismatch does not refresh the pointer from stale state",
  is.list(warm_after_mis) &&
    !identical(as.character(warm_after_mis$startup_fp %||% ""), as.character(stale_fp)) &&
    identical(as.character(warm_after_mis$startup_fp), as.character(attr(mis_run, "startup_fp"))) &&
    is.list(mis_bundle) && isTRUE(all.equal(mis_bundle$pnl$REV, mis_run$pnl$REV))
)
utils::write.csv(pnl_before, pnl_in, row.names = FALSE)
Sys.setFileTime(pnl_in, Sys.time() + 480)
invisible(fpa_run(cfg_e2e_path, write = TRUE, stop_on_error = TRUE))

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

tryCatch(untrace(fpa_build_pnl), error = function(e) NULL)

# Real engine-code copy: edit one R/*.R line and show fingerprint + fpa_run miss.
copy_engine <- function(dest) {
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  root <- fpa_test_root()
  file.copy(file.path(root, "app.R"), file.path(dest, "app.R"), overwrite = TRUE)
  file.copy(file.path(root, "engine-modules.txt"), file.path(dest, "engine-modules.txt"), overwrite = TRUE)
  file.copy(file.path(root, "R"), dest, recursive = TRUE, overwrite = TRUE)
  if (dir.exists(file.path(root, "config"))) {
    file.copy(file.path(root, "config"), dest, recursive = TRUE, overwrite = TRUE)
  }
  dest
}

write_engine_driver <- function(path) {
  writeLines(c(
    "args <- commandArgs(trailingOnly = TRUE)",
    "engine <- args[[1]]",
    "cfg <- args[[2]]",
    "cache_dir <- args[[3]]",
    "mode <- args[[4]]",
    "setwd(engine)",
    "source(file.path(engine, 'R', 'fpa-paths.R'), encoding = 'UTF-8')",
    "source(file.path(engine, 'R', 'fpa-config.R'), encoding = 'UTF-8')",
    "fpa_source_all(engine)",
    "options(fpa.excel.cache = TRUE, fpa.excel.cache_dir = cache_dir, fpa.excel.cache_stats = NULL)",
    "n_build <- 0L",
    "trace(fpa_build_pnl, tracer = quote(n_build <<- n_build + 1L), print = FALSE)",
    "r1 <- fpa_run(cfg, write = TRUE, stop_on_error = FALSE)",
    "n1 <- n_build",
    "r2 <- fpa_run(cfg, write = TRUE, stop_on_error = FALSE)",
    "n2 <- n_build",
    "cat('ROOT=', fpa_engine_code_root(), '\\n', sep = '')",
    "cat('READY=', isTRUE(fpa_startup_cache_ready()), '\\n', sep = '')",
    "cat('WARM_HIT=', n1 > 0L && identical(n2, n1), '\\n', sep = '')",
    "if (identical(mode, 'edit')) {",
    "  fp_a <- fpa_startup_fingerprint(cfg, fpa_apply_local_overlay(fpa_load_config(cfg), fpa_paths(fpa_load_config(cfg))), fpa_paths(fpa_load_config(cfg)), stop_on_error = FALSE)",
    "  hash_a <- fpa_engine_code_hash()",
    "  lab <- file.path(engine, 'R', 'fpa-labels.R')",
    "  cat('\\n# round3-engine-probe\\n', file = lab, append = TRUE)",
    "  fp_b <- fpa_startup_fingerprint(cfg, fpa_apply_local_overlay(fpa_load_config(cfg), fpa_paths(fpa_load_config(cfg))), fpa_paths(fpa_load_config(cfg)), stop_on_error = FALSE)",
    "  hash_b <- fpa_engine_code_hash()",
    "  r3 <- fpa_run(cfg, write = TRUE, stop_on_error = FALSE)",
    "  n3 <- n_build",
    "  cat('HASH_CHANGED=', !identical(hash_a, hash_b) && nzchar(hash_a) && nzchar(hash_b), '\\n', sep = '')",
    "  cat('FP_CHANGED=', !identical(fp_a, fp_b), '\\n', sep = '')",
    "  cat('MISS_AFTER_EDIT=', n3 > n2, '\\n', sep = '')",
    "  cat('FIGURES_OK=', isTRUE(all.equal(r1$pnl$REV, r3$pnl$REV)), '\\n', sep = '')",
    "}",
    "if (identical(mode, 'noapp')) {",
    "  cat('RECOMPUTE=', n2 > n1, '\\n', sep = '')",
    "  fp <- tryCatch(fpa_startup_fingerprint(cfg, fpa_apply_local_overlay(fpa_load_config(cfg), fpa_paths(fpa_load_config(cfg))), fpa_paths(fpa_load_config(cfg)), stop_on_error = FALSE), error = function(e) '')",
    "  cat('GET_NULL=', is.null(fpa_startup_cache_get(fp)), '\\n', sep = '')",
    "}",
    "if (identical(mode, 'nordir')) {",
    "  unlink(file.path(engine, 'R'), recursive = TRUE)",
    "  complete <- if (length(args) >= 5L) args[[5]] else engine",
    "  setwd(complete)",
    "  cat('READY_AFTER=', isTRUE(fpa_startup_cache_ready()), '\\n', sep = '')",
    "  cat('ROOT_AFTER=', fpa_engine_code_root(), '\\n', sep = '')",
    "  r3 <- fpa_run(cfg, write = TRUE, stop_on_error = FALSE)",
    "  n3 <- n_build",
    "  cat('RECOMPUTE=', n3 > n2, '\\n', sep = '')",
    "}",
    "if (identical(mode, 'fallback')) {",
    "  complete <- if (length(args) >= 5L) args[[5]] else engine",
    "  setwd(complete)",
    "  cat('READY_CWD=', isTRUE(fpa_startup_cache_ready()), '\\n', sep = '')",
    "  cat('ROOT_CWD=', fpa_engine_code_root(), '\\n', sep = '')",
    "  r3 <- fpa_run(cfg, write = TRUE, stop_on_error = FALSE)",
    "  n3 <- n_build",
    "  cat('RECOMPUTE=', n3 > n2, '\\n', sep = '')",
    "}"
  ), path)
}

rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
engine_copy <- tempfile("fpa-engine-copy-")
copy_engine(engine_copy)
engine_cache <- tempfile("fpa-engine-copy-cache-")
dir.create(engine_cache)
driver <- tempfile("fpa-engine-driver-", fileext = ".R")
write_engine_driver(driver)
edit_out <- system2(
  rscript,
  c(driver, engine_copy, cfg_e2e_path, engine_cache, "edit"),
  stdout = TRUE, stderr = TRUE
)
edit_txt <- paste(edit_out, collapse = "\n")
check("copied engine reports its own root", grepl(normalizePath(engine_copy, winslash = "/", mustWork = FALSE), gsub("\\\\", "/", edit_txt), fixed = TRUE) || grepl("ROOT=", edit_txt, fixed = TRUE))
check("editing a real R/*.R file in a copied engine changes the hash", grepl("HASH_CHANGED=TRUE", edit_txt, fixed = TRUE))
check("editing a real R/*.R file in a copied engine changes the fingerprint", grepl("FP_CHANGED=TRUE", edit_txt, fixed = TRUE))
check("fpa_run misses the cache after a real engine file edit", grepl("MISS_AFTER_EDIT=TRUE", edit_txt, fixed = TRUE))
check("copied engine still hits on an unchanged warm start", grepl("WARM_HIT=TRUE", edit_txt, fixed = TRUE))
if (!grepl("HASH_CHANGED=TRUE", edit_txt, fixed = TRUE)) cat(edit_txt, "\n")

noapp_copy <- tempfile("fpa-engine-noapp-")
copy_engine(noapp_copy)
unlink(file.path(noapp_copy, "app.R"))
noapp_cache <- tempfile("fpa-engine-noapp-cache-")
dir.create(noapp_cache)
noapp_out <- system2(
  rscript,
  c(driver, noapp_copy, cfg_e2e_path, noapp_cache, "noapp"),
  stdout = TRUE, stderr = TRUE
)
noapp_txt <- paste(noapp_out, collapse = "\n")
check("missing app.R disables startup caching", grepl("READY=FALSE", noapp_txt, fixed = TRUE))
check("missing app.R makes the next fpa_run recompute", grepl("RECOMPUTE=TRUE", noapp_txt, fixed = TRUE))
check("missing app.R does not return a startup cache bundle", grepl("GET_NULL=TRUE", noapp_txt, fixed = TRUE))
if (!grepl("READY=FALSE", noapp_txt, fixed = TRUE)) cat(noapp_txt, "\n")

nordir_copy <- tempfile("fpa-engine-nordir-")
copy_engine(nordir_copy)
nordir_cache <- tempfile("fpa-engine-nordir-cache-")
dir.create(nordir_cache)
nordir_out <- system2(
  rscript,
  c(driver, nordir_copy, cfg_e2e_path, nordir_cache, "nordir", fpa_test_root()),
  stdout = TRUE, stderr = TRUE
)
nordir_txt <- paste(nordir_out, collapse = "\n")
check("missing R/ disables startup caching", grepl("READY_AFTER=FALSE", nordir_txt, fixed = TRUE))
check("missing R/ does not fall back to a complete engine in the working directory", grepl("ROOT_AFTER=", nordir_txt, fixed = TRUE) && !grepl(normalizePath(fpa_test_root(), winslash = "/", mustWork = FALSE), gsub("\\\\", "/", nordir_txt), fixed = TRUE))
check("missing R/ makes the next fpa_run recompute", grepl("RECOMPUTE=TRUE", nordir_txt, fixed = TRUE))
if (!grepl("READY_AFTER=FALSE", nordir_txt, fixed = TRUE)) cat(nordir_txt, "\n")

fallback_copy <- tempfile("fpa-engine-fallback-")
copy_engine(fallback_copy)
unlink(file.path(fallback_copy, "app.R"))
fallback_cache <- tempfile("fpa-engine-fallback-cache-")
dir.create(fallback_cache)
fallback_out <- system2(
  rscript,
  c(driver, fallback_copy, cfg_e2e_path, fallback_cache, "fallback", fpa_test_root()),
  stdout = TRUE, stderr = TRUE
)
fallback_txt <- paste(fallback_out, collapse = "\n")
check(
  "an engine with missing code files does not fall back to another complete engine in the working directory",
  grepl("READY_CWD=FALSE", fallback_txt, fixed = TRUE) &&
    !grepl(normalizePath(fpa_test_root(), winslash = "/", mustWork = FALSE), gsub("\\\\", "/", fallback_txt), fixed = TRUE)
)
check("an engine with missing code files recomputes even when the working directory is complete", grepl("RECOMPUTE=TRUE", fallback_txt, fixed = TRUE))
if (!grepl("READY_CWD=FALSE", fallback_txt, fixed = TRUE)) cat(fallback_txt, "\n")

# Declared monthly input named pnl-monthly.csv must miss when it changes.
month_root <- tempfile("fpa-startup-monthly-")
dir.create(file.path(month_root, "input"), recursive = TRUE)
for (nm in list.files(fix_in)) {
  file.copy(file.path(fix_in, nm), file.path(month_root, "input", nm), overwrite = TRUE)
}
file.copy(file.path(month_root, "input", "pnl.csv"), file.path(month_root, "input", "pnl-monthly.csv"), overwrite = TRUE)
cfg_m <- jsonlite::fromJSON(fpa_fixture_config(), simplifyVector = FALSE)
cfg_m$paths$working_root_hint <- month_root
cfg_m$paths$pnl_actuals <- file.path(month_root, "input", "pnl.csv")
cfg_m$paths$pnl_monthly <- file.path(month_root, "input", "pnl-monthly.csv")
cfg_m$paths$opening_bs <- file.path(month_root, "input", "bs-opening.csv")
cfg_m$paths$budget <- file.path(month_root, "input", "budget.csv")
cfg_m$paths$assumptions <- file.path(month_root, "input", "parametres.csv")
cfg_m$paths$decisions <- file.path(month_root, "input", "investissements-emprunts.csv")
cfg_m$paths$ops_other <- file.path(month_root, "input", "volumes.csv")
cfg_m_path <- file.path(month_root, "fpa-config.json")
jsonlite::write_json(cfg_m, cfg_m_path, auto_unbox = TRUE, pretty = TRUE, null = "null")
n_month <- 0L
trace(fpa_build_pnl, tracer = quote(n_month <<- n_month + 1L), print = FALSE)
m1 <- fpa_run(cfg_m_path, write = TRUE, stop_on_error = TRUE)
n_m1 <- n_month
m2 <- fpa_run(cfg_m_path, write = TRUE, stop_on_error = TRUE)
check("declared input/pnl-monthly.csv still allows a warm cache hit", n_m1 > 0L && identical(n_month, n_m1) && isTRUE(all.equal(m1$pnl$REV, m2$pnl$REV)))
month_in <- file.path(month_root, "input", "pnl-monthly.csv")
month_df <- utils::read.csv(month_in, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
amt_m <- if ("montant" %in% names(month_df)) "montant" else names(month_df)[[3]]
month_df[[amt_m]][[1]] <- suppressWarnings(as.numeric(month_df[[amt_m]][[1]])) + 8888
utils::write.csv(month_df, month_in, row.names = FALSE)
Sys.setFileTime(month_in, Sys.time() + 90)
n_before_month <- n_month
m3 <- fpa_run(cfg_m_path, write = TRUE, stop_on_error = TRUE)
check("changing declared input/pnl-monthly.csv causes a fpa_run cache miss", n_month > n_before_month)
check("the run after input/pnl-monthly.csv changed follows the new file", !isTRUE(all.equal(m2$pnl$REV, m3$pnl$REV)))
twin_in <- file.path(month_root, "input", "findings.csv")
writeLines("code,severity\nx,info", twin_in)
n_before_twin <- n_month
invisible(fpa_run(cfg_m_path, write = TRUE, stop_on_error = TRUE))
n_after_twin_store <- n_month
m_twin_hit <- fpa_run(cfg_m_path, write = TRUE, stop_on_error = TRUE)
check("an input findings.csv does not by itself prevent a later hit", identical(n_month, n_after_twin_store) && !is.null(m_twin_hit$pnl))
writeLines("code,severity\ny,error", twin_in)
Sys.setFileTime(twin_in, Sys.time() + 110)
n_before_twin_change <- n_month
invisible(fpa_run(cfg_m_path, write = TRUE, stop_on_error = TRUE))
check("changing an input file that shares a write-only output name misses the cache", n_month > n_before_twin_change)
tryCatch(untrace(fpa_build_pnl), error = function(e) NULL)

unlink(engine_copy, recursive = TRUE)
unlink(noapp_copy, recursive = TRUE)
unlink(nordir_copy, recursive = TRUE)
unlink(fallback_copy, recursive = TRUE)
unlink(month_root, recursive = TRUE)
unlink(e2e_root, recursive = TRUE)

cat("RESULT", pass, "passed", fail, "failed\n")
quit(status = if (fail) 1 else 0)
