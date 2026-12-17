# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Compte de résultat lands on the variance and the chart. The sources stay, folded.
# Run from the engine root: Rscript tests/check-pnl-cfo.R
src <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
start <- regexpr('value = "Compte de résultat"', src, fixed = TRUE)
stop <- regexpr('value = "Bilan"', src, fixed = TRUE)
panel <- substr(src, start, stop)
pos <- function(needle) regexpr(needle, panel, fixed = TRUE)
order <- c(
  'uiOutput("pnl_headline")',
  'uiOutput("pnl_band")',
  'uiOutput("pnl_year_picks")',
  'plotlyOutput("pnl_cone"',
  'uiOutput("pnl_season")',
  'id = "pnl-tie"',
  'uiOutput("source_sheet_line_pnl")',
  "fpa-sim-link"
)
at <- vapply(order, pos, integer(1))
check("the chart comes before the budget years, the sources and the Simulations link",
      all(at > 0) && all(diff(at) > 0))
tie <- substr(panel, at[['id = "pnl-tie"']], at[['id = "pnl-tie"']] + 180L)
check("the sources block starts closed", !grepl("open", tie, fixed = TRUE))
check("app.R parses", isTRUE(tryCatch({ parse("app.R"); TRUE }, error = function(e) FALSE)))
cat(pass, "pass", fail, "fail\n")
if (fail > 0) quit(status = 1)
