# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Grouped assets and claims draw two comparison cards. By date stays two cards.
# Run from the engine root: Rscript tests/check-bs-bridge.R
src <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
check("grouped sides use the bridge, by date keeps the two cards",
      grepl("fpa_shiny_bs_bridge(cmp, \"asset\"", src, fixed = TRUE) &&
        grepl("fpa_shiny_bs_bridge(cmp, \"claim\"", src, fixed = TRUE) &&
        grepl("fpa_shiny_bs_map_card", src, fixed = TRUE))
check("the bridge draws a dotted connector",
      grepl("stroke-dasharray", src, fixed = TRUE) &&
        grepl("fpa-bs-bridge-pill", src, fixed = TRUE))
check("app.R parses", isTRUE(tryCatch({ parse("app.R"); TRUE }, error = function(e) FALSE)))
cat(pass, "pass", fail, "fail\n")
if (fail > 0) quit(status = 1)
