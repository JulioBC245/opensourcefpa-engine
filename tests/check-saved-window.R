# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Impact: a saved card that starts after the last scenario month gets an « À noter » line,
# and the scenario arithmetic gives it zero on every month of the window.
# Run from the opensourcefpa-engine root: Rscript tests/check-saved-window.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

periods <- sprintf("%d-%02d", rep(2024:2025, each = 12), rep(1:12, 2))
item <- function(name, start) {
  list(
    id = name, name = name, price = 19575, loan = 16965, down = 2610, rate = 4.5, term = 5, life = 7,
    method = "lin", delay = 8, rev = TRUE, cost = FALSE, none = FALSE, margin = 571, savings = 489, start_ym = start
  )
}
late <- item("Presse exemple", "2026-12")
inside <- item("Ligne B", "2025-06")
edge <- item("Ligne C", "2025-12")

old <- options(fpa.lang = "fr")
fr <- fpa_saved_window_notes(list(late), periods)
check("late card: one note", length(fr) == 1L)
check(
  "late card: French text with both months",
  identical(fr[[1]], "\u00c0 noter : \u00ab Presse exemple \u00bb d\u00e9marre en d\u00e9c. 2026, apr\u00e8s la p\u00e9riode simul\u00e9e (jusqu\u2019\u00e0 d\u00e9c. 2025) : effet 0 sur cette p\u00e9riode.")
)
check("card inside the window: no note", length(fpa_saved_window_notes(list(inside), periods)) == 0L)
check("card starting on the last month: no note", length(fpa_saved_window_notes(list(edge), periods)) == 0L)
check("card with no start month: no note", length(fpa_saved_window_notes(list(item("Sans date", "")), periods)) == 0L)
check("no scenario months: no note", length(fpa_saved_window_notes(list(late), character(0))) == 0L)
check("no cards: no note", length(fpa_saved_window_notes(list(), periods)) == 0L)
mixed <- fpa_saved_window_notes(list(inside, late, item("Four", "2027-03")), periods)
check("mixed cards: one note per late card, in order", length(mixed) == 2L && grepl("Presse exemple", mixed[[1]]) && grepl("Four", mixed[[2]]) && grepl("mars 2027", mixed[[2]]))
options(fpa.lang = "en")
en <- fpa_saved_window_notes(list(late), periods)
check(
  "late card: English text",
  identical(en[[1]], "Note: \u00ab Presse exemple \u00bb starts in Dec 2026, after the simulated period (up to Dec 2025): no effect on this period.")
)
options(old)

base <- list(
  cash = data.frame(periode = periods, cash_close = rep(100000, 24), stringsAsFactors = FALSE),
  pnl = data.frame(periode = periods, OI = rep(1000, 24), stringsAsFactors = FALSE)
)
after <- fpa_saved_apply_result(base, investments = list(late))
check("late card adds 0 to cash on every month", all(after$cash$cash_close == base$cash$cash_close))
check("late card adds 0 to operating income on every month", all(after$pnl$OI == base$pnl$OI))
moved <- fpa_saved_apply_result(base, investments = list(inside))
check("card inside the window does move cash (control)", any(moved$cash$cash_close != base$cash$cash_close))

cat(sprintf("\ncheck-saved-window: %d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
