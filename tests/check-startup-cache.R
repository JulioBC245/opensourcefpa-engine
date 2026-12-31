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

unlink(tmp_proj, recursive = TRUE)

cat("RESULT", pass, "passed", fail, "failed\n")
quit(status = if (fail) 1 else 0)
