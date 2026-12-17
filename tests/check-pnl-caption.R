# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# The range slider stays inside the chart, and a year pill keeps its box off the first digit.
# Run from the opensourcefpa-engine root: Rscript tests/check-pnl-caption.R

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

src <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check("the income-statement chart is tall enough for its slider",
  grepl('plotlyOutput("pnl_cone", height = "540px")', src, fixed = TRUE))
check("the cash chart is tall enough for its slider",
  grepl('plotlyOutput("plot_cash_line", height = "560px")', src, fixed = TRUE))
check("both sliders keep a 120px bottom margin",
  grepl("margin = list(t = 60, b = 120, l = 64, r = 16)", src, fixed = TRUE) &&
    grepl("margin = list(t = 64, b = 120, r = if (length(pace_ann)) 124 else 20)", src, fixed = TRUE))
check("the drawn chart matches the box",
  grepl("height: 540", src, fixed = TRUE) && grepl("height: 560", src, fixed = TRUE))
check("a year checkbox stays in the pill flow",
  grepl("position:static !important", src, fixed = TRUE))
check("the chart leaves room under the slider",
  grepl("#pnl_cone, #plot_cash_line { margin:0 0 18px; }", src, fixed = TRUE))
check("the cone box matches the drawn chart",
  grepl("height: 540px !important; min-height: 540px !important;", src, fixed = TRUE))

cat(sprintf("RESULT passed=%d failed=%d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
