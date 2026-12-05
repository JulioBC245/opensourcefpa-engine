# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# At 420 px the two balance-sheet cards stack, so a line name is not cut off
# by a four-column squeeze. Wide screens keep two cards on one row.
# Run from the opensourcefpa-engine root: Rscript tests/check-bs-420.R

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

src <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check("wide and mid widths keep two balance-sheet cards on a row", grepl("@media (max-width: 1100px) { .fpa-bs-maps, .fpa-bs-maps.is-side { grid-template-columns:1fr 1fr; } }", src, fixed = TRUE))
check("a narrow page stacks the balance-sheet cards", grepl(".fpa-bs-maps, .fpa-bs-maps.is-side { grid-template-columns:1fr; }", src, fixed = TRUE) && grepl("@media (max-width: 520px)", src, fixed = TRUE))
check("a narrow page gives a short label the full column", grepl(".fpa-bs-tag { flex-direction:column; align-items:flex-start; gap:0; }", src, fixed = TRUE))
parsed <- tryCatch({ parse("app.R"); TRUE }, error = function(e) FALSE)
check("app.R parses", isTRUE(parsed))

cat("RESULT", pass, "passed", fail, "failed\n")
quit(status = if (fail) 1L else 0L)
