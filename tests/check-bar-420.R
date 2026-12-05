# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# At 420 px the top controls take their own row, so a long menu label cannot push them off the page.
# Run from the opensourcefpa-engine root: Rscript tests/check-bar-420.R

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

src <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check("narrow portrait puts the tools on their own row", grepl("grid-template-areas: 'brand menu' 'tools tools' 'year year'", src, fixed = TRUE))
check("the tools row stretches instead of hanging off the right", grepl("justify-self: stretch !important", src, fixed = TRUE))
check("the year still has its own row and the day phrase stays hidden", grepl(".fpa-year-left, .fpa-year-track { display: none !important; }", src, fixed = TRUE))
parsed <- tryCatch({ parse("app.R"); TRUE }, error = function(e) FALSE)
check("app.R parses", isTRUE(parsed))

cat("RESULT", pass, "passed", fail, "failed\n")
quit(status = if (fail) 1L else 0L)
