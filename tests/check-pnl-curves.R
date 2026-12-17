# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Courbes: one sparkline per row, scaled to that row. A rising segment is
# green, a falling one is terracotta, and the first dot is the solid baseline.
# Run from the engine root: Rscript tests/check-pnl-curves.R
source("R/fpa-stmt-view.R", encoding = "UTF-8")
pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
lay <- fpa_pnl_curve_layout(c(0, 10, -5))
span <- 10 - (-5)
room <- lay$y_max - 10
check("the row keeps about 12% empty at each end", abs(room / span - 0.12) < 1e-9 && abs(((-5) - lay$y_min) / span - 0.12) < 1e-9)
check("a row that changes sign still knows where zero sits", is.finite(lay$zero) && lay$zero > 0 && lay$zero < 28)
check("the high point sits above the low point", lay$y[[2]] < lay$y[[3]])
check("points sit on the middle of equal month slots", abs(lay$x[[1]] - 1000 / 6) < 1e-6 && lay$x[[3]] > lay$x[[2]])
flat <- fpa_pnl_curve_layout(c(5, 5, 5))
check("a flat row has no zero line and sits in the middle", !is.finite(flat$zero) && abs(flat$y[[1]] - 14) < 1e-6)
chg <- fpa_pnl_curve_change(c(100, 110, 0, 50))
check("the percent change skips the first column and a zero base",
      is.na(chg[[1]]) && abs(chg[[2]] - 10) < 1e-9 && abs(chg[[3]] - (-100)) < 1e-9 && is.na(chg[[4]]))
src <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check("Courbes is the third toggle and open months are dashed hollow dots",
      grepl("stmt_curves", src, fixed = TRUE) &&
      grepl("stroke-dasharray", src, fixed = TRUE) &&
      grepl("dot is-open", src, fixed = TRUE))
check("segments use the clear slope colours and a thicker stroke",
      grepl("return(\"#2563eb\")", src, fixed = TRUE) &&
      grepl("return(\"#94a3b8\")", src, fixed = TRUE) &&
      grepl("\"#ea580c\"", src, fixed = TRUE) &&
      grepl("stroke = slope_col(v[[j]], v[[j + 1L]]), `stroke-width` = \"2.4\"", src, fixed = TRUE) &&
      !grepl("class = \"zero\"", src, fixed = TRUE))
check("guides and the baseline are dark enough to read",
      grepl("stroke = \"#cbd5e1\", `stroke-width` = \"1\"", src, fixed = TRUE) &&
      grepl("`stroke-dasharray` = \"2 3\"", src, fixed = TRUE) &&
      grepl("stroke = \"#64748b\", `stroke-width` = \"1.2\"", src, fixed = TRUE))
check("the open month header is pale amber with dark text",
      grepl("th.is-fc { background:#f6e7c4 !important; color:#1a2b32 !important; }", src, fixed = TRUE))
check("app.R parses", isTRUE(tryCatch({ parse("app.R"); TRUE }, error = function(e) FALSE)))
cat(pass, "pass", fail, "fail\n")
if (fail > 0) quit(status = 1)
