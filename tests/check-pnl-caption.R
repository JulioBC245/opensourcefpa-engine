# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# The range slider sits under the month labels, and the year legend wraps instead of colliding.
# Run from the opensourcefpa-engine root: Rscript tests/check-pnl-caption.R

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

src <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check("the income-statement chart box matches its slider",
  grepl('plotlyOutput("pnl_cone", height = "400px")', src, fixed = TRUE))
check("the cash chart box matches its slider",
  grepl('plotlyOutput("plot_cash_line", height = "440px")', src, fixed = TRUE))
check("the bottom margin holds a normal slider, not a blank band",
  grepl("margin = list(t = 60, b = 80, l = 64, r = 16)", src, fixed = TRUE) &&
    grepl("margin = list(t = 36, b = 72, r = if (length(pace_ann)) 124 else 20)", src, fixed = TRUE) &&
    grepl("thickness = 0.12", src, fixed = TRUE))
check("the drawn chart matches the box",
  grepl("height: 400", src, fixed = TRUE) && grepl("height: 440", src, fixed = TRUE))
check("a year checkbox stays in the pill flow",
  grepl("position:static !important", src, fixed = TRUE))
check("the cone legend wraps above the chart",
  grepl("fpa-cone-legend", src, fixed = TRUE) &&
    grepl("showlegend = FALSE", src, fixed = TRUE))
check("the cone box matches the drawn chart",
  grepl("height: 400px !important; min-height: 400px !important;", src, fixed = TRUE))

cat(sprintf("RESULT passed=%d failed=%d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
