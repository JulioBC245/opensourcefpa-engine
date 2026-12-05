# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Pèse sur le résultat shows an engine euro, or says none is available.
# Run from the opensourcefpa-engine root: Rscript tests/check-driver-euro.R

`%||%` <- function(a, b) if (is.null(a)) b else a
root <- if (file.exists("app.R")) "." else ".."
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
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

row <- function(eur, status, reason = "", r = NA_real_) {
  data.frame(
    series_name = "prix",
    target_line = "REV",
    impact_eur = eur,
    impact_status = status,
    impact_reason = reason,
    evidence_r = r,
    bottom_r = r,
    stringsAsFactors = FALSE
  )
}

none <- fpa_drv_pillars(row(NA_real_, "not_available", r = 0.69), NULL)
check("a correlation is not printed as euros", identical(none$result$num, "Aucun euro disponible"))
check("the refusal says no priced move exists",
      grepl("n’est disponible", none$result$tip, fixed = TRUE) && grepl("0,69", none$result$tip, fixed = TRUE))

priced <- fpa_drv_pillars(row(31999.6, "engine", "Ecart calcule par le moteur"), NULL)
check("the cell shows the engine figure in whole euros", identical(priced$result$num, "32 000 €"))
check("the tip names the engine move and keeps the stored reason",
      grepl("32 000", priced$result$tip, fixed = TRUE) && grepl("Ecart calcule par le moteur.", priced$result$tip, fixed = TRUE))

down <- fpa_shiny_euro_move(row(-2500.4, "engine"))
check("a negative engine figure keeps its sign", identical(down$num, "-2 500 €"))

blank <- fpa_shiny_euro_move(data.frame(series_name = "prix", stringsAsFactors = FALSE))
check("a row with no impact columns says none is available", identical(blank$num, "Aucun euro disponible"))

src <- paste(readLines(file.path(root, "app.R"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
check("the alignment slider is labelled as a screen setting",
      grepl("drv_lag_label", src, fixed = TRUE) && grepl("drv_lag_screen", src, fixed = TRUE))

cat("RESULT", pass, "pass", fail, "fail\n")
quit(status = if (fail == 0L) 0L else 1L)
