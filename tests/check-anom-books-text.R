# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Anomalies: a broken month never reads "no month exceeds 1 EUR", and the
# operations check speaks of volumes and prices, not of a hotel.
# Run from the opensourcefpa-engine root: Rscript tests/check-anom-books-text.R

root <- if (file.exists("app.R")) "." else ".."
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

bs_why <- fpa_txt("anom_books_bs_why", "26 849 000 EUR")
check("a balance break states its gap", grepl("26 849 000 EUR", bs_why, fixed = TRUE))
check("a balance break never says no month exceeds 1 EUR", !grepl("1 EUR", bs_why, fixed = TRUE))
check("a cash break states its gap", grepl("12 EUR", fpa_txt("anom_books_cash_why", "12 EUR"), fixed = TRUE))

src <- paste(readLines(file.path(root, "app.R"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
story <- regmatches(src, regexpr("story <- function\\(row[^)]*\\) \\{[\\s\\S]*?bit <- function", src, perl = TRUE))
check("the card reads the break text, not the all-clear text",
  length(story) == 1L && grepl("anom_books_bs_why", story, fixed = TRUE) &&
    grepl("anom_books_cash_why", story, fixed = TRUE) && !grepl("\"anom_books_why\"", story, fixed = TRUE))

hotel <- "chambre|occupation|tarif|automne|rooms|occupancy|autumn"
keys <- c("anom_driver_q", "anom_drv_rev_why", "anom_drv_rev_so", "anom_drv_pay_why", "anom_drv_pay_so")
copy_src <- paste(readLines(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
clean <- vapply(keys, function(k) {
  m <- regmatches(copy_src, regexpr(paste0(k, " = c\\([\\s\\S]*?\\n  \\)"), copy_src, perl = TRUE))
  length(m) == 1L && !grepl(hotel, m, ignore.case = TRUE)
}, logical(1))
check("the operations check has no hotel words, in French and English", all(clean))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
