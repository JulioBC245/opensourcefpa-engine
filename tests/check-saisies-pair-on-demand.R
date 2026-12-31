# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# The saisies with/without pair is computed when the popup or the switch needs it.
# Run from the opensourcefpa-engine root: Rscript tests/check-saisies-pair-on-demand.R

root <- if (file.exists("app.R")) "." else ".."
pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) {
    pass <<- pass + 1L
    cat("PASS", label, "\n")
  } else {
    fail <<- fail + 1L
    cat("FAIL", label, "\n")
  }
}

txt <- paste(readLines(file.path(root, "app.R"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
check("app.R defines manual_ensure_books", grepl("manual_ensure_books <- function()", txt, fixed = TRUE))
check("popup computes the pair on demand", grepl("manual_ensure_books()\n    p <- pack()\n    pair <- manual_pair()", txt, fixed = TRUE))
check("switch still records a pending want", grepl("manual_want(want)", txt, fixed = TRUE))
check("switch computes the pair when books are missing", grepl("manual_want(want)\n      manual_ensure_books()", txt, fixed = TRUE))

# The old session observer ran the opposite books as soon as pack() was ready.
old_obs <- grepl("shiny::observe({\n    p <- pack()\n    if (!isTRUE(p$ok) || !is.null(shiny::isolate(manual_books()))) return()", txt, fixed = TRUE)
check("session start no longer runs the opposite saisies books", !old_obs)

# The pending switch is still applied inside the pair computation.
check("pending switch still updates the books", grepl("pending <- shiny::isolate(manual_want())", txt, fixed = TRUE))

cat("\nPASS", pass, "FAIL", fail, "\n")
if (fail > 0L) quit(status = 1)
