# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Startup files stay untouched when their content is unchanged.
# Run from the opensourcefpa-engine root: Rscript tests/check-unchanged-writes.R

`%||%` <- function(a, b) if (is.null(a)) b else a
root <- if (file.exists("R/fpa-manual.R")) "." else ".."
source(file.path(root, "tests", "helpers.R"), encoding = "UTF-8")
fpa_test_bootstrap()
source(file.path(root, "R", "fpa-report.R"), encoding = "UTF-8")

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

stamp <- function(path) {
  info <- file.info(path)
  list(
    hash = unname(tools::md5sum(path)),
    mtime = info$mtime[[1]],
    size = info$size[[1]]
  )
}

box <- tempfile("unchanged-writes-")
dir.create(file.path(box, "input"), recursive = TRUE)
dir.create(file.path(box, "work"), recursive = TRUE)
cfg_path <- file.path(box, "fpa-config.json")
writeLines("{}", cfg_path)
config <- list(working_root_hint = box, `.config_path` = cfg_path)

flag <- file.path(box, "input", "saisies-appliquees.txt")
writeLines("on", flag, useBytes = TRUE)
Sys.sleep(1.2)
before <- stamp(flag)
fpa_manual_set_applied(config, TRUE)
after_same <- stamp(flag)
check("same saisies flag keeps hash", identical(before$hash, after_same$hash))
check("same saisies flag keeps mtime", identical(before$mtime, after_same$mtime))
fpa_manual_set_applied(config, FALSE)
after_off <- stamp(flag)
raw_off <- tolower(trimws(readLines(flag, n = 1L, warn = FALSE, encoding = "UTF-8")[[1]]))
check("saisies off writes the new value", identical(raw_off, "off"))
check("saisies off changes hash", !identical(before$hash, after_off$hash))
Sys.sleep(1.2)
before_off <- stamp(flag)
fpa_manual_set_applied(config, FALSE)
after_off_same <- stamp(flag)
check("same off flag keeps mtime", identical(before_off$mtime, after_off_same$mtime))
fpa_manual_set_applied(config, TRUE)
raw_on <- tolower(trimws(readLines(flag, n = 1L, warn = FALSE, encoding = "UTF-8")[[1]]))
check("saisies on writes the new value", identical(raw_on, "on"))

sel <- fpa_rep_sel_default()
sel$title <- "Revue mensuelle"
check("composer first write succeeds", isTRUE(fpa_rep_sel_write(cfg_path, sel)))
comp <- fpa_rep_sel_path(cfg_path)
Sys.sleep(1.2)
before_comp <- stamp(comp)
check("composer rewrite of the same selection succeeds", isTRUE(fpa_rep_sel_write(cfg_path, sel)))
after_comp <- stamp(comp)
check("same composer selection keeps hash", identical(before_comp$hash, after_comp$hash))
check("same composer selection keeps mtime", identical(before_comp$mtime, after_comp$mtime))
sel$title <- "Revue annuelle"
check("changed composer selection writes", isTRUE(fpa_rep_sel_write(cfg_path, sel)))
got <- fpa_rep_sel_read(cfg_path)
check("changed composer title is stored", identical(got$title, "Revue annuelle"))
check("changed composer selection changes hash", !identical(before_comp$hash, stamp(comp)$hash))

hist <- data.frame(periode = c("2026-01", "2026-02"), heures = c(1, 2), stringsAsFactors = FALSE)
roll <- data.frame(periode = c("2026-02", "2026-03"), heures = c(20, 30), stringsAsFactors = FALSE)
hist_csv <- file.path(box, "history.csv")
roll_csv <- file.path(box, "rolling.csv")
utils::write.csv(hist, hist_csv, row.names = FALSE)
utils::write.csv(roll, roll_csv, row.names = FALSE)
pair_cfg <- list(
  sources = list(
    list(source_id = "src-h", source_name = "Passe", file_role = "ops_other",
         feed_shape = "split", pair_id = "pair-hours", pair_role = "history"),
    list(source_id = "src-r", source_name = "Suivi", file_role = "ops_other",
         feed_shape = "split", pair_id = "pair-hours", pair_role = "rolling")
  ),
  extra_files = list(
    list(source_id = "src-h", path = hist_csv),
    list(source_id = "src-r", path = roll_csv)
  )
)
paths <- list(work = file.path(box, "work"), root = box, input = file.path(box, "input"))
groups <- fpa_driver_groups(pair_cfg)
pair <- groups[[1]]
first <- fpa_driver_join_split(pair_cfg, pair, paths)
joined <- file.path(box, "work", "driver-pair-hours.csv")
check("joined pair file is written", isTRUE(first$ok) && file.exists(joined))
Sys.sleep(1.2)
before_join <- stamp(joined)
second <- fpa_driver_join_split(pair_cfg, pair, paths)
after_join <- stamp(joined)
check("second join succeeds", isTRUE(second$ok))
check("unchanged join keeps hash", identical(before_join$hash, after_join$hash))
check("unchanged join keeps mtime", identical(before_join$mtime, after_join$mtime))
roll$heures[[2]] <- 99
utils::write.csv(roll, roll_csv, row.names = FALSE)
third <- fpa_driver_join_split(pair_cfg, pair, paths)
check("changed source rewrites the join", isTRUE(third$ok) && !identical(before_join$hash, stamp(joined)$hash))
kept_hash <- stamp(joined)$hash
kept_txt <- paste(readLines(joined, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

# Simulate a failed rename after the temp file is written. The joined file must stay.
real_rename <- base::file.rename
unlockBinding("file.rename", baseenv())
assign("file.rename", function(from, to) FALSE, envir = baseenv())
lockBinding("file.rename", baseenv())
roll$heures[[2]] <- 77
utils::write.csv(roll, roll_csv, row.names = FALSE)
fourth <- tryCatch(
  withCallingHandlers(
    fpa_driver_join_split(pair_cfg, pair, paths),
    warning = function(w) invokeRestart("muffleWarning")
  ),
  error = function(e) e
)
unlockBinding("file.rename", baseenv())
assign("file.rename", real_rename, envir = baseenv())
lockBinding("file.rename", baseenv())
check("failed rename still returns a joined result", is.list(fourth) && isTRUE(fourth$ok))
check("failed rename leaves the joined file in place", file.exists(joined))
after_fail <- paste(readLines(joined, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check("failed rename writes the new joined content", grepl("77", after_fail, fixed = TRUE) && !identical(after_fail, kept_txt))
check("failed rename does not keep the previous hash", !identical(stamp(joined)$hash, kept_hash))

unlink(box, recursive = TRUE)
cat("\nPASS", pass, "FAIL", fail, "\n")
if (fail > 0L) quit(status = 1)
