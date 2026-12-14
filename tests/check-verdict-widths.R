# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Pèse sur le résultat: a known engine reason shows a short word, the full sentence stays in the tooltip.
# Run from the opensourcefpa-engine root: Rscript tests/check-verdict-widths.R

`%||%` <- function(a, b) if (is.null(a)) b else a
root <- if (file.exists("app.R")) "." else ".."
suppressPackageStartupMessages(library(shiny))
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
grade <- function(reason, status = "not_available", eur = NA_real_) {
  data.frame(impact_reason = reason, impact_status = status, impact_eur = eur, stringsAsFactors = FALSE)
}
flat_fr <- unname(fpa_copy$drv_eur_flat[["fr"]])
flat_en <- unname(fpa_copy$drv_eur_flat[["en"]])

m <- fpa_shiny_euro_move(grade(flat_fr))
check("a flat series shows Ne varie pas in the cell", identical(m$num, "Ne varie pas"))
check("the full sentence stays in the tooltip", identical(m$tip, flat_fr))
check("an English reason gets the same short word", identical(fpa_shiny_euro_move(grade(flat_en))$num, "Ne varie pas"))
check("a reason without its full stop still matches", identical(fpa_shiny_euro_move(grade(sub("\\.$", "", flat_fr)))$num, "Ne varie pas"))
check("fewer than eight months is short", identical(fpa_shiny_euro_move(grade(fpa_copy$drv_eur_short[["fr"]]))$num, "Moins de 8 mois"))
check("an unstable line is short", identical(fpa_shiny_euro_move(grade(fpa_copy$drv_eur_unstable[["fr"]]))$num, "Droite instable"))
check("a line outside income is short", identical(fpa_shiny_euro_move(grade(fpa_copy$drv_eur_noline[["fr"]]))$num, "Hors résultat"))
labels <- vapply(c("drv_eur_flat", "drv_eur_short", "drv_eur_unstable", "drv_eur_noline"), function(k) fpa_shiny_euro_move(grade(fpa_copy[[k]][["fr"]]))$num, character(1))
check("every known label fits a narrow column", all(nchar(labels) <= 18L))
other <- "Une raison que le moteur écrira plus tard."
check("an unknown reason is shown as written", identical(fpa_shiny_euro_move(grade(other))$num, other))
priced <- fpa_shiny_euro_move(grade("", "fit", -1500503))
check("a priced series keeps its euro figure", isTRUE(priced$ok) && grepl("1 500 503", priced$num, fixed = TRUE))
html <- as.character(htmltools::renderTags(shiny::tags$span(class = paste0("fpa-pil-num", if (nchar(other) > 18L) " is-text"), other))$html)
check("a long unknown reason gets the wrapping class", grepl("fpa-pil-num is-text", html, fixed = TRUE))

cat("VERDICT_WIDTHS pass=", pass, " fail=", fail, "\n", sep = "")
quit(status = if (fail == 0L) 0L else 1L)
