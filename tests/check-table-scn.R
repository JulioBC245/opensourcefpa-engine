# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# The P&L table and the cash table put Scenarios above the table, on the left, as the charts do.
# Run from the opensourcefpa-engine root: Rscript tests/check-table-scn.R

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

src <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check("the P&L table host sits above the table", grepl('fpa_scn_host("grid", dock_above = TRUE', src, fixed = TRUE))
check("the cash table host sits above the table", grepl('fpa_scn_host("cashtable", dock_above = TRUE', src, fixed = TRUE))
check("a table dock above is left aligned", grepl(".fpa-scn-bar.fpa-scn-dock-above .fpa-scn-dock", src, fixed = TRUE) && grepl("justify-content:flex-start", src, fixed = TRUE))
parsed <- tryCatch({ parse("app.R"); TRUE }, error = function(e) FALSE)
check("app.R parses", isTRUE(parsed))

cat("RESULT", pass, "passed", fail, "failed\n")
quit(status = if (fail) 1L else 0L)
