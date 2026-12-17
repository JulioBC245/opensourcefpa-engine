# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# The home journey names the four steps, shows a status only when the engine
# has one, and turns a step green only when that count is zero.
# Run from the engine root: Rscript tests/check-journey.R
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()
if (!requireNamespace("shiny", quietly = TRUE)) stop("shiny missing")

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

html <- function(status) paste(as.character(fpa_journey_page(status)), collapse = "")
busy <- html(list(anomalies = 2, drivers = 4, close = "décembre", ready = TRUE))
quiet <- html(list(anomalies = 0, drivers = 0, close = "", ready = TRUE))
cold <- html(list(ready = FALSE))

check("the title and the four steps are on the page",
      grepl("Votre parcours", busy, fixed = TRUE) &&
        !grepl("Votre parcours financier", busy, fixed = TRUE) &&
        grepl("Construire", busy, fixed = TRUE) &&
        grepl("Revue mensuelle", busy, fixed = TRUE) &&
        grepl("Décider", busy, fixed = TRUE) &&
        grepl("Clôturer et partager", busy, fixed = TRUE))
check("a live count is shown and a zero count is not",
      grepl("2 à éclaircir", busy, fixed = TRUE) &&
        grepl("4 à revoir", busy, fixed = TRUE) &&
        !grepl("à éclaircir", quiet, fixed = TRUE))
check("an open month is named and a finished close is not",
      grepl("décembre à clôturer", busy, fixed = TRUE) &&
        !grepl("à clôturer", quiet, fixed = TRUE))
check("a clear step is marked and a loaded step is not",
      grepl("is-clear", quiet, fixed = TRUE) &&
        !grepl("is-clear", busy, fixed = TRUE))
check("nothing is marked clear before the engine has loaded",
      !grepl("is-clear", cold, fixed = TRUE) && !grepl("à éclaircir", cold, fixed = TRUE))
check("the analyst tile stays on the page",
      grepl("Analyste", busy, fixed = TRUE))
bits <- strsplit(busy, "<section class=\"fpa-j-step", fixed = TRUE)[[1]]
ord <- function(html) {
  keys <- c("Synthèse", "fpa-j-books", "Compte de résultat", "Bilan", "Trésorerie", "Écarts", "Santé", "Anomalies")
  pos <- vapply(keys, function(k) regexpr(k, html, fixed = TRUE), integer(1))
  all(pos > 0L) && !is.unsorted(pos)
}
check("the three statements sit together, in order, under one continuous heading",
      grepl("fpa-j-books", bits[[3]], fixed = TRUE) &&
        grepl("Les 3 états financiers", bits[[3]], fixed = TRUE) &&
        grepl("en continu", bits[[3]], fixed = TRUE) &&
        ord(bits[[3]]))
build_pos <- vapply(
  c("Cartographie", "Drivers", "Scénarios"),
  function(k) regexpr(k, bits[[2]], fixed = TRUE),
  integer(1)
)
check("Scénarios sits in Construire, under Cartographie and Drivers",
      length(bits) >= 5L &&
        all(build_pos > 0L) && !is.unsorted(build_pos) &&
        !grepl("Scénarios", bits[[4]], fixed = TRUE) &&
        !grepl("Simulations", bits[[2]], fixed = TRUE))
check("Décider keeps Simulations and Impact",
      !grepl("Impact", bits[[3]], fixed = TRUE) &&
        grepl("Simulations", bits[[4]], fixed = TRUE) &&
        grepl("Impact", bits[[4]], fixed = TRUE) &&
        !grepl("Cartographie", bits[[4]], fixed = TRUE))
check("the page draws four neighbourhoods and the step bar",
      grepl("journey-1-construire.jpg", busy, fixed = TRUE) &&
        grepl("journey-4-cloturer.jpg", busy, fixed = TRUE) &&
        grepl("journey-5-atelier.jpg", busy, fixed = TRUE) &&
        !grepl("journey-b1.jpg", busy, fixed = TRUE) &&
        grepl("fpa-j-join", busy, fixed = TRUE) &&
        grepl("fpa-j-bar", busy, fixed = TRUE) &&
        grepl("Mois suivant", busy, fixed = TRUE) &&
        !grepl("fpa-j-land", busy, fixed = TRUE))

cat(pass, "pass", fail, "fail\n")
if (fail > 0) quit(status = 1)
