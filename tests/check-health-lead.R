# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# The closed-month Santé lead is drawn once, under the cards.
# Run from the opensourcefpa-engine root: Rscript tests/check-health-lead.R

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

app <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
hits <- gregexpr('"health_head"', app, fixed = TRUE)[[1]]
n <- if (length(hits) == 1L && hits[[1]] < 0L) 0L else length(hits)
check("the closed-month lead is drawn once", n == 1L)

note_at <- regexpr("output$health_note", app, fixed = TRUE)
page_at <- regexpr("output$health_page", app, fixed = TRUE)
lead_at <- if (n == 1L) hits[[1]] else -1L
check("that one lead sits in the card note", lead_at > note_at && lead_at < page_at)

page <- substring(app, page_at)
nxt <- regexpr("\n  output$", substring(page, 2L), fixed = TRUE)
page_body <- if (nxt > 0L) substring(page, 1L, nxt) else page
check("the fold does not draw the lead again", !grepl('"health_head"', page_body, fixed = TRUE))

cat(sprintf("RESULT passed=%d failed=%d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
