# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# A MyFactory-style folder has pnl-monthly-2026.csv at the root and no input/pnl*.csv.
# Driver tests must stay on months marked actual. Forecast months must not enter.
# Run from the opensourcefpa-engine root: Rscript tests/check-driver-actual-months.R

root <- if (file.exists("app.R")) "." else ".."
source(file.path(root, "tests", "helpers.R"), encoding = "UTF-8")
invisible(fpa_test_bootstrap())
options(fpa.skip_main = TRUE)

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

src <- "C:/Users/Utilisateur/code/fpa-mf-sandbox-horizon"
if (!file.exists(file.path(src, "fpa-config.json"))) {
  cat("SKIP MyFactory-style sandbox is not on this machine\n")
  quit(status = 0)
}

input_pnl <- list.files(file.path(src, "input"), pattern = "pnl.*\\.csv$", ignore.case = TRUE)
check("the source folder has no input/pnl*.csv", length(input_pnl) == 0L)
check("monthly pnl sits at the folder root", file.exists(file.path(src, "pnl-monthly-2026.csv")))

tmp <- tempfile("mf-style-")
dir.create(tmp, recursive = TRUE)
copy_rel <- c("fpa-config.json", "pnl-monthly-2026.csv", "budget-2026.csv", "MyFactory Financials.xls")
for (rel in copy_rel) {
  ok <- file.copy(file.path(src, rel), file.path(tmp, rel), overwrite = TRUE)
  if (!isTRUE(ok)) stop("copy failed: ", rel)
}
for (dir_name in c("drivers", "input")) {
  from <- file.path(src, dir_name)
  to <- file.path(tmp, dir_name)
  if (!dir.exists(from)) next
  dir.create(to, recursive = TRUE, showWarnings = FALSE)
  files <- list.files(from, recursive = TRUE, full.names = TRUE)
  for (f in files) {
    rel <- substring(f, nchar(from) + 2L)
    dest <- file.path(to, rel)
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    file.copy(f, dest, overwrite = TRUE)
  }
}
check("the temp folder has no input/pnl*.csv",
      length(list.files(file.path(tmp, "input"), pattern = "pnl.*\\.csv$", ignore.case = TRUE)) == 0L)

cfg_path <- file.path(tmp, "fpa-config.json")
txt <- readLines(cfg_path, warn = FALSE, encoding = "UTF-8")
json_esc <- function(path) {
  win <- normalizePath(path, winslash = "\\", mustWork = TRUE)
  gsub("\\", "\\\\", win, fixed = TRUE)
}
txt <- gsub(json_esc(src), json_esc(tmp), txt, fixed = TRUE)
txt <- gsub(normalizePath(src, winslash = "/", mustWork = TRUE),
            normalizePath(tmp, winslash = "/", mustWork = TRUE), txt, fixed = TRUE)
if (any(grepl("fpa-mf-sandbox-horizon", txt, fixed = TRUE))) {
  stop("temp config still points at the sandbox")
}
writeLines(txt, cfg_path, useBytes = TRUE)

res <- fpa_run(cfg_path, write = TRUE, stop_on_error = FALSE)
actual <- as.character(res$period_status$periode[as.character(res$period_status$status) == "actual"])
actual <- sort(unique(actual[nzchar(actual)]))
check("the run marks 2026-01 to 2026-10 as actual",
      identical(actual, sprintf("2026-%02d", 1:10)))
check("the result book is longer than the actuals",
      nrow(res$pnl) > length(actual))

pass_drv <- fpa_driver_pass(cfg_path, res = res, write = TRUE, n_perm = 30L)
aligned_path <- file.path(fpa_paths(fpa_load_config(cfg_path))$work, "drivers", "aligned-series.csv")
check("aligned-series.csv was written in the temp folder", file.exists(aligned_path) && !grepl("fpa-mf-sandbox", aligned_path, fixed = TRUE))
aligned <- utils::read.csv(aligned_path, stringsAsFactors = FALSE)
periods <- sort(unique(as.character(aligned$periode)))
check("aligned-series covers only 2026-01 to 2026-10",
      identical(periods, sprintf("2026-%02d", 1:10)))

want <- c(kwh = "kwh", machine = "heures_machine", tonnes = "tonnes", quantite = "quantite")
grades <- pass_drv$grades
for (nm in want) {
  hit <- grades[as.character(grades$series_name) == nm, , drop = FALSE]
  r <- if (nrow(hit)) suppressWarnings(as.numeric(hit$evidence_r)) else NA_real_
  check(paste(nm, "has a finite correlation"), nrow(hit) >= 1L && length(r) >= 1L && all(is.finite(r)))
}

cat(pass, "passed,", fail, "failed\n")
quit(status = if (fail) 1L else 0L)
