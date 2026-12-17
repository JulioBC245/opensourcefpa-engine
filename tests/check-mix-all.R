# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Auto mode can save every proposed mix in one click, and each card's button
# stays in the same grid cell.
# Run from the engine root: Rscript tests/check-mix-all.R
app <- paste(readLines("app.R", encoding = "UTF-8", warn = FALSE), collapse = "\n")
copy <- paste(readLines("R/fpa-copy.R", encoding = "UTF-8", warn = FALSE), collapse = "\n")
pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
check("the copy names one control for every mix",
      grepl("Tout ajouter aux scénarios", copy, fixed = TRUE) &&
        grepl("Add all to scenarios", copy, fixed = TRUE))
check("the mixes offer that control and keep each card button",
      grepl("obj_apply_all", app, fixed = TRUE) &&
        grepl("obj_apply_mix", app, fixed = TRUE) &&
        grepl("observeEvent(input$obj_apply_all", app, fixed = TRUE))
check("each mix button sits in the same grid cell",
      grepl("grid-template-areas:'lab moves val btn' 'why why why btn'", app, fixed = TRUE) &&
        grepl("grid-area:btn", app, fixed = TRUE) &&
        grepl("grid-template-areas:'lab btn' 'moves moves' 'val val' 'why why'", app, fixed = TRUE))
cat(pass, "pass", fail, "fail\n")
if (fail > 0) quit(status = 1)
