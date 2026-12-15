# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Tableau technique under the Carte des liens: the Impact cell shows the same short word as the
# driver table, the full engine sentence stays in the tooltip, and an unknown long reason wraps.
# Run from the opensourcefpa-engine root: Rscript tests/check-link-reasons.R

`%||%` <- function(a, b) if (is.null(a)) b else a
root <- if (file.exists("app.R")) "." else ".."
suppressPackageStartupMessages(library(shiny))
options(fpa.lang = "fr")
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-driver-map.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-driver-grade.R"), encoding = "UTF-8")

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

fr <- function(k) unname(fpa_copy[[k]][["fr"]])
long_unknown <- "Une raison nouvelle du moteur, assez longue pour ne pas tenir sur une seule ligne du tableau."
grades <- data.frame(
  series_id = paste0("s", 1:6),
  series_name = c("prix", "material price", "headcount", "utilisation", "nouveau", "capacité"),
  target_line = c("REV", "COGS", "OPEX_OTHER", "REV", "REV", "REV"),
  tier = "watch", verdict = "watch", score = 0.5, flag = "", driver_class = "explanatory",
  evidence_r = 0.5, causal_lag = 0, independence_r = NA_real_, oos_skill = NA_real_, usable_horizon_days = NA_real_,
  impact_status = c("not_available", "not_available", "not_available", "not_available", "not_available", "engine"),
  impact_reason = c(fr("drv_eur_unstable"), fr("drv_eur_flat"), fr("drv_eur_short"), fr("drv_eur_noline"), long_unknown, ""),
  impact_eur = c(NA, NA, NA, NA, NA, 15948452),
  stringsAsFactors = FALSE
)
html <- tryCatch(as.character(fpa_shiny_driver_review(grades, list(driver_bindings = list()), "")), error = function(e) paste("ERROR", conditionMessage(e)))
check("the technical table renders", !startsWith(html, "ERROR"))
cell_of <- function(word) {
  m <- regmatches(html, regexpr(paste0("<td[^>]*>\\s*", word, "\\s*</td>"), html))
  if (length(m)) m else ""
}
for (k in c("drv_eur_unstable", "drv_eur_flat", "drv_eur_short", "drv_eur_noline")) {
  word <- fr(paste0(k, "_lbl"))
  cell <- cell_of(word)
  check(sprintf("%s shows « %s »", k, word), nzchar(cell))
  check(sprintf("%s keeps the full sentence in the tooltip", k), grepl(fr(k), gsub("&#39;", "'", cell), fixed = TRUE))
}
check("no engine sentence is printed as cell text",
      !any(vapply(c("drv_eur_unstable", "drv_eur_flat", "drv_eur_short", "drv_eur_noline"), function(k) grepl(paste0(">", fr(k)), gsub("&#39;", "'", html), fixed = TRUE), logical(1))))
eur_cell <- cell_of("15 948 452 EUR")
check("a euro amount still shows in full, without a tooltip", nzchar(eur_cell) && !grepl("title=", eur_cell, fixed = TRUE))
unk <- cell_of(long_unknown)
check("an unknown long reason stays readable and wraps", nzchar(unk) && grepl("white-space:normal", unk, fixed = TRUE))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
