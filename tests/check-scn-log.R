# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Scenario list: a repeated slider set is not added twice, and a row can be removed.
# Run from the opensourcefpa-engine root: Rscript tests/check-scn-log.R

root <- if (file.exists("app.R")) "." else ".."
source(file.path(root, "tests", "helpers.R"), encoding = "UTF-8")
suppressPackageStartupMessages(library(shiny))
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-impact.R"), encoding = "UTF-8")

exprs <- parse(file.path(root, "app.R"), encoding = "UTF-8")
for (e in exprs) {
  if (!is.call(e) || !identical(as.character(e[[1]]), "<-") || !is.name(e[[2]])) next
  rhs <- e[[3]]
  if (is.call(rhs) && (identical(rhs[[1]], as.name("function")) || identical(rhs[[1]], as.name("new.env")))) {
    eval(e, globalenv())
  }
}

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

deltas <- list(assum = list(dso = -14, dpo = 14), lines = list(REV = 5))
other <- list(assum = list(dso = -7, dpo = 0), lines = list(REV = 0))
entry <- function(d, gap) list(
  at = "2026-12-07 13:05:59", moves = "test",
  cash_close = 100, cash_delta = gap,
  oi = 1, oi_delta = 1, oi_fy = 1, oi_fy_delta = 1,
  oi_last = 1, oi_last_delta = 1,
  deltas = d
)
one <- fpa_shiny_scn_log_add(list(), entry(deltas, 77156961))
check("a new slider set is added", isTRUE(one$added) && length(one$log) == 1L)
again <- fpa_shiny_scn_log_add(one$log, entry(deltas, 77156961))
check("the same slider set is not added again", !isTRUE(again$added) && length(again$log) == 1L)
two <- fpa_shiny_scn_log_add(one$log, entry(other, 1000))
check("a different slider set is added", isTRUE(two$added) && length(two$log) == 2L)
dropped <- fpa_shiny_scn_log_drop(two$log, 1L)
check("removing the first row leaves the second", length(dropped) == 1L && identical(dropped[[1]]$deltas, other))
check("a bad index leaves the list", length(fpa_shiny_scn_log_drop(two$log, 9L)) == 2L)

html <- as.character(htmltools::renderTags(fpa_shiny_scn_log_ui(two$log, NULL, NULL))$html)
check("the list offers Retirer on each row and Tout effacer",
      lengths(regmatches(html, gregexpr("fpa-scn-drop", html, fixed = TRUE))) == 4L &&
        grepl("Tout effacer", html, fixed = TRUE))
check("the list anchor is present", grepl("id=\"scn-log\"", html, fixed = TRUE))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
