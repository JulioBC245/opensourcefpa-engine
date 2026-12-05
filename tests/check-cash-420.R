# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# At 420 px the cash chart follows the opening sentence, and the window
# controls follow the chart. A wide page keeps the original order.
# Run from the opensourcefpa-engine root: Rscript tests/check-cash-420.R

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

src <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check("a narrow page puts the cash chart after the opening sentence", grepl(".fpa-cash-path { order:1; }", src, fixed = TRUE) && grepl(".fpa-cash .fpa-scn-plot { order:2; }", src, fixed = TRUE))
check("the window controls follow the chart on a narrow page", grepl(".fpa-cash-later { order:3; }", src, fixed = TRUE))
check("the narrow chart is shorter than the wide chart", grepl(".fpa-cash #plot_bridge, .fpa-cash .js-plotly-plot, .fpa-cash .plot-container { height:380px !important; }", src, fixed = TRUE))
check("the opening sentence keeps its own class", grepl("class = \"fpa-cash-path\"", src, fixed = TRUE))
parsed <- tryCatch({ parse("app.R"); TRUE }, error = function(e) FALSE)
check("app.R parses", isTRUE(parsed))

cat("RESULT", pass, "passed", fail, "failed\n")
quit(status = if (fail) 1L else 0L)
