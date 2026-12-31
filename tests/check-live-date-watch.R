# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Midnight delay, input-folder fingerprint ignore rules, and banner visibility.
# Run from the engine root: Rscript tests/check-live-date-watch.R

root <- if (file.exists("R/fpa-health.R")) "." else ".."
source(file.path(root, "R", "fpa-config.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-health.R"), encoding = "UTF-8")

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

paris_now <- as.POSIXct("2026-12-31 23:59:59", tz = "Europe/Paris")
ms_late <- fpa_ms_until_midnight(paris_now, tz = "Europe/Paris", margin_ms = 1000)
check("one second before midnight waits about two seconds", ms_late >= 2000L && ms_late <= 2500L)

paris_mid <- as.POSIXct("2026-12-31 00:00:00", tz = "Europe/Paris")
ms_mid <- fpa_ms_until_midnight(paris_mid, tz = "Europe/Paris", margin_ms = 1000)
check("midnight waits almost a full day plus the margin", ms_mid >= 86401000L && ms_mid <= 86402000L)

paris_noon <- as.POSIXct("2026-06-15 12:00:00", tz = "Europe/Paris")
ms_noon <- fpa_ms_until_midnight(paris_noon, tz = "Europe/Paris", margin_ms = 1000)
check("noon waits twelve hours plus the margin", ms_noon >= 43201000L && ms_noon <= 43202000L)

check("the delay never lands before midnight", ms_late > 1000L && ms_mid > 1000L)
check("Paris today is a Date", inherits(fpa_local_today(paris_noon), "Date") && identical(fpa_local_today(paris_noon), as.Date("2026-06-15")))

proj <- "C:/proj"
check("a work file under _FPA is ignored", isTRUE(fpa_watch_ignore_path("C:/proj/_FPA/work/pnl-monthly.csv", proj)))
check("a report under _FPA is ignored", isTRUE(fpa_watch_ignore_path("C:/proj/_FPA/reports/note.txt", proj)))
check("a backups folder is ignored", isTRUE(fpa_watch_ignore_path("C:/proj/backups/old.csv", proj)))
check("a hidden file is ignored", isTRUE(fpa_watch_ignore_path("C:/proj/input/.~lock.csv", proj)))
check("a temp file is ignored", isTRUE(fpa_watch_ignore_path("C:/proj/input/draft.tmp", proj)))
check("an input csv is watched", isFALSE(fpa_watch_ignore_path("C:/proj/input/pnl.csv", proj)))
check("root work is ignored", isTRUE(fpa_watch_ignore_path("C:/proj/work/pnl-monthly.csv", proj)))
nested <- "C:/x/work/proj"
check("a project stored under a folder named work still watches input", isFALSE(fpa_watch_ignore_path("C:/x/work/proj/input/pnl.csv", nested)))
check("work inside that project is ignored", isTRUE(fpa_watch_ignore_path("C:/x/work/proj/work/out.csv", nested)))
check("_FPA/work inside that project is ignored", isTRUE(fpa_watch_ignore_path("C:/x/work/proj/_FPA/work/x.csv", nested)))

tmp <- tempfile("fpa-watch-")
dir.create(file.path(tmp, "input"), recursive = TRUE)
dir.create(file.path(tmp, "_FPA", "work"), recursive = TRUE)
dir.create(file.path(tmp, "_FPA", "reports"), recursive = TRUE)
dir.create(file.path(tmp, "backups"), recursive = TRUE)
writeLines("a", file.path(tmp, "input", "book.csv"))
writeLines("out", file.path(tmp, "_FPA", "work", "pnl-monthly.csv"))
writeLines("rep", file.path(tmp, "_FPA", "reports", "note.txt"))
writeLines("bak", file.path(tmp, "backups", "old.csv"))
writeLines("hid", file.path(tmp, "input", ".secret.csv"))
cfg <- file.path(tmp, "fpa-config.json")
writeLines("{}", cfg)
paths <- list(working = tmp, input = file.path(tmp, "input"))
fp1 <- fpa_watch_fingerprint(cfg, paths, list())
check("the first fingerprint is not empty", nzchar(fp1))
writeLines("changed-output", file.path(tmp, "_FPA", "work", "pnl-monthly.csv"))
Sys.sleep(1.1)
fp_out <- fpa_watch_fingerprint(cfg, paths, list())
check("changing _FPA/work does not change the fingerprint", identical(fp1, fp_out))
writeLines("b", file.path(tmp, "input", "book.csv"))
Sys.sleep(1.1)
fp2 <- fpa_watch_fingerprint(cfg, paths, list())
check("changing an input file changes the fingerprint", !identical(fp1, fp2))

check("the banner stays hidden on first load", isFALSE(fpa_files_banner_visible(fp1, fp1, TRUE)))
check("the banner stays hidden before load", isFALSE(fpa_files_banner_visible(fp1, fp2, FALSE)))
check("the banner shows after a later change", isTRUE(fpa_files_banner_visible(fp1, fp2, TRUE)))
check("an empty initial fingerprint does not raise the banner", isFALSE(fpa_files_banner_visible("", fp2, TRUE)))
check("both banners unify", identical(fpa_banner_unify(TRUE, TRUE), "both"))
check("files only stays the files banner", identical(fpa_banner_unify(TRUE, FALSE), "files"))
check("stale only stays the provenance banner", identical(fpa_banner_unify(FALSE, TRUE), "stale"))
check("neither banner stays hidden", identical(fpa_banner_unify(FALSE, FALSE), "none"))
check("an app-set date is not a user edit", isFALSE(fpa_date_user_changed(as.Date("2027-01-01"), as.Date("2027-01-01"))))
check("a different incoming date is a user edit", isTRUE(fpa_date_user_changed(as.Date("2026-12-15"), as.Date("2026-12-31"))))

if (requireNamespace("shiny", quietly = TRUE)) {
  today_val <- as.Date("2026-12-31")
  shiny::testServer(
    function(input, output, session) {
      today <- shiny::reactive(as.Date(input$sim_today %||% "2026-12-31"))
      bound <- fpa_bind_live_dates(input, session, today)
      output$asof_set <- shiny::renderText(as.character(bound$app_set$out_asof %||% ""))
      output$when_in <- shiny::renderText(as.character(input$out_when %||% ""))
      output$when_set <- shiny::renderText(as.character(bound$app_set$out_when %||% ""))
      output$prevue_set <- shiny::renderText(as.character(bound$app_set$out_prevue %||% ""))
      output$touched_when <- shiny::renderText(as.character(isTRUE(bound$touched$out_when)))
      output$touched_asof <- shiny::renderText(as.character(isTRUE(bound$touched$out_asof)))
    },
    {
      session$setInputs(
        sim_today = "2026-12-31",
        out_asof = as.Date("2026-12-31"),
        out_when = as.Date("2026-12-31"),
        out_prevue = as.Date("2026-12-31")
      )
      session$setInputs(out_when = as.Date("2026-12-15"))
      session$setInputs(sim_today = "2027-01-01")
      check("after the first midnight untouched dates roll forward", identical(output$asof_set, "2027-01-01") && identical(output$prevue_set, "2027-01-01"))
      check("after the first midnight a user-edited date stays", identical(output$when_in, "2026-12-15") && identical(output$touched_when, "TRUE") && !identical(output$when_set, "2027-01-01"))
      check("the app midnight update does not mark untouched dates as edited", identical(output$touched_asof, "FALSE"))
      session$setInputs(sim_today = "2027-01-02")
      check("after the second midnight untouched dates keep rolling", identical(output$asof_set, "2027-01-02") && identical(output$prevue_set, "2027-01-02"))
      check("after the second midnight the user-edited date still stays", identical(output$when_in, "2026-12-15") && identical(output$touched_when, "TRUE"))
    }
  )
} else {
  check("shiny is available for the two-midnight test", FALSE)
}

unlink(tmp, recursive = TRUE)
cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
