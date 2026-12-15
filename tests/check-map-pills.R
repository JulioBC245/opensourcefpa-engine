# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Carte des liens: an edge pill fits the gap between the series cards and the line boxes
# (compact euros, then without the extras), the full label stays in the tooltip, and pills
# are drawn after the boxes so none is hidden.
# Run from the opensourcefpa-engine root: Rscript tests/check-map-pills.R

`%||%` <- function(a, b) if (is.null(a)) b else a
root <- if (file.exists("app.R")) "." else ".."
exprs <- parse(file.path(root, "app.R"), encoding = "UTF-8")
for (e in exprs) {
  if (!is.call(e) || !identical(as.character(e[[1]]), "<-") || !is.name(e[[2]])) next
  if (as.character(e[[2]]) %in% c("fpa_shiny_eur_compact", "fpa_driver_map_shrink_eur", "fpa_driver_map_fit_label")) eval(e, globalenv())
}
pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
width <- function(s) nchar(s) * 6.4 + 16
gap <- 380 - 12 - 196 - 12

check("full euros become compact", identical(fpa_driver_map_shrink_eur("r +1,00 \u00b7 15 948 595 EUR"), "r +1,00 \u00b7 +15,9 M EUR"))
check("a negative amount keeps its sign", identical(fpa_driver_map_shrink_eur("r +0,99 \u00b7 -2 158 493 EUR"), "r +0,99 \u00b7 \u22122,2 M EUR"))
check("a label without euros is left alone", identical(fpa_driver_map_shrink_eur("constante"), "constante"))

short <- fpa_driver_map_fit_label("constante", gap)
check("a short label is shown as it is", identical(short$shown, "constante") && identical(short$full, "constante"))
mech <- fpa_driver_map_fit_label("r +1,00 \u00b7 15 948 595 EUR", gap, " \u00b7 attendu")
check("a mechanism pill drops « attendu » and compacts the euros to fit", identical(mech$shown, "r +1,00 \u00b7 +15,9 M EUR"))
check("the full mechanism label is kept for the tooltip", identical(mech$full, "r +1,00 \u00b7 15 948 595 EUR \u00b7 attendu"))
noise <- fpa_driver_map_fit_label("bruit \u00b7 71 mois \u00b7 -1 826 934 EUR", gap)
check("a noise pill keeps « bruit » and the euro amount", identical(noise$shown, "bruit \u00b7 \u22121,8 M EUR"))
for (lab in c("r +0,99 \u00b7 -2 158 493 EUR", "r +0,98 \u00b7 21 084 156 EUR", "bruit \u00b7 71 mois \u00b7 -1 826 934 EUR")) {
  check(sprintf("« %s » fits the %d px gap", lab, gap), width(fpa_driver_map_fit_label(lab, gap)$shown) <= gap)
}
wide <- fpa_driver_map_fit_label("r +0,99 \u00b7 -2 158 493 EUR", 400)
check("with room the full amount is shown", identical(wide$shown, "r +0,99 \u00b7 -2 158 493 EUR"))
line <- fpa_driver_map_fit_label("88 540 810 EUR", 58)
check("a line amount in a narrow gap falls back to the compact form", identical(line$shown, "+88,5 M EUR"))

src <- paste(readLines(file.path(root, "app.R"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
order_hit <- regmatches(src, regexpr("svg_edges, final_edges[^)]*", src))
pos <- function(x) regexpr(x, order_hit, fixed = TRUE)[[1]]
check("pills are drawn after the cards and the line boxes",
      length(order_hit) == 1L && pos("svg_euros") > pos("left_nodes") && pos("final_tags") > pos("right_nodes") && pos("chain_tags") > pos("gate_nodes"))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
