# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Below 520 px each driver series is a block. The cells carry the column names
# the narrow layout prints. Run from the engine root: Rscript tests/check-driver-cards.R

`%||%` <- function(a, b) if (is.null(a)) b else a
root <- if (file.exists("app.R")) "." else ".."
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-driver-map.R"), encoding = "UTF-8")
suppressPackageStartupMessages(library(shiny))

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
html <- function(x) as.character(htmltools::renderTags(x)$html)

grades <- data.frame(
  series_id = "src__tarif",
  series_name = "tarif",
  target_line = "REV",
  verdict = "Keep",
  relation = "independent",
  tier = "confirmed",
  state_used = TRUE,
  state_failed = FALSE,
  state_proved = TRUE,
  state_stat = TRUE,
  state_configured = TRUE,
  evidence_r = 0.94,
  evidence_sig = TRUE,
  permutation_rank = 0,
  lag_status = "",
  independence_status = "not_available",
  independence_r = NA,
  bottom_r = NA,
  bottom_rank = NA,
  bottom_sig = FALSE,
  n = 10,
  causal_lag = 0,
  stringsAsFactors = FALSE
)

shown <- html(fpa_shiny_driver_work(grades, list(), "", NULL))
check("the result cell carries its question", grepl('data-label="Pèse-t-elle sur le résultat ?"', shown, fixed = TRUE))
check("the overall cell carries its column name", grepl('data-label="Bilan"', shown, fixed = TRUE))
check("the row still offers Voir", grepl(">Voir<", shown, fixed = TRUE))

css <- paste(readLines(file.path(root, "app.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check("the narrow layout is a block per series",
      grepl("@media (max-width: 520px)", css, fixed = TRUE) &&
        grepl(".fpa-drv-work .fpa-work tr { display:block;", css, fixed = TRUE))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
