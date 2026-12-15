# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Compte de résultat table: columns keep the width of their figures and the box scrolls,
# instead of a fixed layout that squeezes 12 months into a phone width.
# Run from the engine root: Rscript tests/check-pnl-narrow.R

root <- if (file.exists("app.R")) "." else ".."
src <- paste(readLines(file.path(root, "app.R"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

hit <- regmatches(src, regexpr("\\.fpa-pnl table \\{[^}]*\\}", src))
check("the statement table rule exists", length(hit) == 1L)
rule <- if (length(hit)) gsub("\\s+", "", hit) else ""
check("columns are not squeezed by a fixed layout", !grepl("table-layout:fixed", rule, fixed = TRUE))
check("the table takes the width of its figures", grepl("width:max-content", rule, fixed = TRUE))
check("the table still fills the panel when there is room", grepl("min-width:100%", rule, fixed = TRUE))
box <- regmatches(src, regexpr("\\.fpa-pnl \\{[^}]*\\}", src))
check("the box around the table scrolls sideways", length(box) == 1L && grepl("overflow-x:auto", gsub("\\s+", "", box), fixed = TRUE))
check("figures do not wrap inside a cell", grepl("\\.fpa-pnl th, \\.fpa-pnl td \\{[^}]*white-space:nowrap", src))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
