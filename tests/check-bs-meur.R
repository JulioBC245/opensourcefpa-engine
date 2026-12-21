# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Balance-sheet bridge amounts stay in millions from 1 M€, in thousands below
# that, and in euros under 1 000 €. A rounded zero carries no sign.
# Run from the opensourcefpa-engine root: Rscript tests/check-bs-meur.R

`%||%` <- function(a, b) if (is.null(a)) b else a
root <- if (file.exists("app.R")) "." else ".."
source(file.path(root, "tests", "helpers.R"), encoding = "UTF-8")
suppressPackageStartupMessages(library(shiny))
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")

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

check("a million stays one decimal in M €", identical(fpa_shiny_bs_meur(2400000), "2,4 M €"))
check("a signed million keeps the plus", identical(fpa_shiny_bs_meur(2400000, signed = TRUE), "+2,4 M €"))
check("a signed fall uses the minus", identical(fpa_shiny_bs_meur(-2400000, signed = TRUE), "\u22122,4 M €"))
check("thousands are a rounded k€", identical(fpa_shiny_bs_meur(47000), "47 k€"))
check("a signed thousand keeps the sign", identical(fpa_shiny_bs_meur(-47000, signed = TRUE), "\u221247 k€"))
check("a large thousand uses the space separator", identical(fpa_shiny_bs_meur(103000, signed = TRUE), "+103 k€"))
check("just under a million stays in k€", identical(fpa_shiny_bs_meur(999400), "999 k€"))
check("euros under a thousand are whole euros", identical(fpa_shiny_bs_meur(420, signed = TRUE), "+420 €"))
check("a small fall in euros", identical(fpa_shiny_bs_meur(-85, signed = TRUE), "\u221285 €"))
check("zero is 0 € with no sign", identical(fpa_shiny_bs_meur(0, signed = TRUE), "0 €") && identical(fpa_shiny_bs_meur(0), "0 €"))
check("a fraction that rounds to zero has no sign", identical(fpa_shiny_bs_meur(0.4, signed = TRUE), "0 €") && identical(fpa_shiny_bs_meur(-0.4, signed = TRUE), "0 €"))
check("NA and non-finite stay a dash", identical(fpa_shiny_bs_meur(NA_real_), "–") && identical(fpa_shiny_bs_meur(NA_real_, TRUE), "–") && identical(fpa_shiny_bs_meur(Inf), "–") && identical(fpa_shiny_bs_meur(NaN, TRUE), "–"))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail) quit(status = 1)
