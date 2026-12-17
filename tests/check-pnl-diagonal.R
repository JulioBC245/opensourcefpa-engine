# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Closed years are a diagonal pace from zero to the annual total.
# 2027 and 2028, when asked for, are real monthly cumulative curves on that
# same January-to-December axis. Run from the engine root:
# Rscript tests/check-pnl-diagonal.R

`%||%` <- function(a, b) if (is.null(a)) b else a
root <- if (file.exists("app.R")) "." else ".."
source(file.path(root, "tests", "helpers.R"), encoding = "UTF-8")
suppressPackageStartupMessages(library(shiny))
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-forecast.R"), encoding = "UTF-8")

exprs <- parse(file.path(root, "app.R"), encoding = "UTF-8")
for (e in exprs) {
  if (!is.call(e) || !identical(as.character(e[[1]]), "<-") || !is.name(e[[2]])) next
  rhs <- e[[3]]
  if (is.call(rhs) && (identical(rhs[[1]], as.name("function")) || identical(rhs[[1]], as.name("new.env")))) {
    eval(e, globalenv())
  }
}

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

win0 <- as.Date("2026-01-01")
win1 <- as.Date("2026-12-31")
pace <- function(total) fpa_pnl_pace_segment(fpa_pnl_pace_line("2026", total), win0, win1)

p24 <- pace(500e6)
p25 <- pace(797113000)
check("2024 pace is a diagonal from 0 to the annual total",
      !is.null(p24) && p24$y[[1]] == 0 && p24$y[[2]] == 500e6 && p24$y[[1]] != p24$y[[2]] &&
        identical(format(p24$x, "%Y-%m-%d"), c("2026-01-01", "2026-12-31")))
check("2025 pace is a diagonal from 0 to the annual total",
      !is.null(p25) && p25$y[[1]] == 0 && p25$y[[2]] == 797113000 && p25$y[[1]] != p25$y[[2]])
check("neither closed-year trace is a flat horizontal line",
      p24$y[[1]] != p24$y[[2]] && p25$y[[1]] != p25$y[[2]])
mid <- fpa_pnl_pace_segment(fpa_pnl_pace_line("2026", 120), as.Date("2026-07-01"), win1)
check("a shorter window keeps the slope",
      !is.null(mid) && mid$y[[1]] > 0 && mid$y[[1]] < mid$y[[2]] && abs(mid$y[[2]] - 120) < 1e-6)
check("the December label is the year and the total in millions",
      identical(fpa_pnl_pace_meur(797113000), "797 M €") &&
        identical(fpa_screen("pnl_cone_pace_label", "2025", fpa_pnl_pace_meur(797113000)), "2025 · 797 M €"))
check("the hover says the line is a linear pace from an annual total",
      identical(fpa_screen("pnl_cone_pace_tip", "2025"), "Rythme linéaire 2025 (total annuel seulement)"))
near <- fpa_pnl_pace_shifts(c(100e6, 120e6))
far <- fpa_pnl_pace_shifts(c(100e6, 400e6))
check("close December labels are nudged apart and distant ones are not",
      near[[1]] != near[[2]] && abs(near[[1]] - near[[2]]) >= 18 && far[[1]] == 0 && far[[2]] == 0)

months <- format(seq(as.Date("2026-01-01"), by = "month", length.out = 35L), "%Y-%m")
rev <- 80e6 + seq_along(months) * 1e5
low <- rev * 0.9
high <- rev * 1.1
bud <- ifelse(startsWith(months, "2026"), 81e6, NA_real_)
open <- months[months >= "2026-12"]
cy <- fpa_pnl_cone_years(months, rev, low, high, bud, open, as.Date("2026-12-14"))
ov27 <- fpa_pnl_forecast_series(cy[["2027"]], "2026", win0, win1)
ov28 <- fpa_pnl_forecast_series(cy[["2028"]], "2026", win0, win1)
sum27 <- sum(rev[startsWith(months, "2027")])
sum28 <- sum(rev[startsWith(months, "2028")])
check("checking 2027 adds a real monthly cumulative curve through December",
      !is.null(ov27) && length(ov27$y) >= 12 && ov27$y[[1]] == 0 &&
        identical(format(ov27$x[[1]], "%Y-%m-%d"), "2026-01-01") &&
        identical(format(ov27$x[[length(ov27$x)]], "%m"), "12") &&
        abs(ov27$y[[length(ov27$y)]] - sum27) < 1 &&
        length(unique(round(ov27$y))) > 2)
check("checking 2028 adds a real monthly cumulative curve that stops in November",
      !is.null(ov28) && ov28$y[[1]] == 0 &&
        identical(format(ov28$x[[length(ov28$x)]], "%m"), "11") &&
        abs(ov28$y[[length(ov28$y)]] - sum28) < 1 &&
        length(unique(round(ov28$y))) > 2)
check("the forecast curves are not flat copies of a single total",
      ov27$y[[1]] != ov27$y[[length(ov27$y)]] && ov28$y[[1]] != ov28$y[[length(ov28$y)]])

src <- paste(readLines(file.path(root, "app.R"), warn = FALSE), collapse = "\n")
check("the chart no longer draws a flat closed-year line", !grepl("y = c(total, total)", src, fixed = TRUE))
check("the chart draws the pace segment and the forecast overlay",
      grepl("fpa_pnl_pace_segment", src, fixed = TRUE) && grepl("fpa_pnl_forecast_series", src, fixed = TRUE))
note <- fpa_screen("pnl_cone_closed_note", "2024, 2025")
check("the note under the chart describes the dashed linear pace",
      grepl("rythme linéaire", note, fixed = TRUE) && grepl("tirets", note, fixed = TRUE))
check("a forecast trace is named as a forecast",
      identical(fpa_screen("pnl_cone_forecast_name", "2027"), "2027 · prévision"))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
