# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# The income-statement chart follows the table window, restarts each year in
# January, draws the budget only where it exists, and keeps closed years.
# Run from the opensourcefpa-engine root: Rscript tests/check-pnl-cone-window.R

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

months <- format(seq(as.Date("2026-01-01"), by = "month", length.out = 35L), "%Y-%m")
rev <- 80e6 + seq_along(months) * 1e5
low <- rev * 0.9
high <- rev * 1.1
bud <- ifelse(startsWith(months, "2026"), 81e6, NA_real_)
open <- months[months >= "2026-12"]
today <- as.Date("2026-12-14")
cy <- fpa_pnl_cone_years(months, rev, low, high, bud, open, today)

check("one series per calendar year", identical(names(cy), c("2026", "2027", "2028")))
s26 <- cy[["2026"]]
check("2026 banks January to mid-December and starts at zero on 1 January",
      identical(s26$bank_x[[1]], as.Date("2026-01-01")) && s26$bank_y[[1]] == 0 &&
        identical(s26$bank_x[[length(s26$bank_x)]], today))
check("2026 ends at the sum of its twelve months",
      abs(s26$fan_c[[length(s26$fan_c)]] - sum(rev[startsWith(months, "2026")])) < 1e-6)
s27 <- cy[["2027"]]
check("2027 restarts from zero on 1 January",
      identical(s27$fan_x[[1]], as.Date("2027-01-01")) && s27$fan_c[[1]] == 0 && length(s27$bank_x) == 0L)
check("2027 ends at the sum of 2027 only",
      abs(s27$fan_c[[length(s27$fan_c)]] - sum(rev[startsWith(months, "2027")])) < 1e-6)
check("the ribbon opens from the expected line and widens",
      s27$fan_lo[[1]] == 0 && s27$fan_hi[[length(s27$fan_hi)]] > s27$fan_c[[length(s27$fan_c)]] &&
        s27$fan_lo[[length(s27$fan_lo)]] < s27$fan_c[[length(s27$fan_c)]])
s28 <- cy[["2028"]]
check("2028 stops at November", identical(s28$last, "2028-11") &&
        identical(s28$fan_x[[length(s28$fan_x)]], as.Date("2028-11-30")))
check("budget is drawn in 2026 only, from zero, to its own total",
      length(s26$bud_x) == 13L && s26$bud_y[[1]] == 0 && abs(s26$bud_y[[13]] - 12 * 81e6) < 1e-6 &&
        length(s27$bud_x) == 0L && length(s28$bud_x) == 0L)

closed_all <- fpa_pnl_cone_years(months[1:11], rev[1:11], low[1:11], high[1:11], bud[1:11], character(), today)
check("a fully closed window has no ribbon", length(closed_all[["2026"]]$fan_x) == 0L &&
        abs(closed_all[["2026"]]$bank_y[[12]] - sum(rev[1:11])) < 1e-6)

late <- fpa_pnl_cone_years(c("2026-11", "2026-12"), rev[11:12], low[11:12], high[11:12], c(NA, NA), "2026-12", as.Date("2027-02-01"))
check("an open month already past stays in the ribbon from the last banked point",
      identical(late[["2026"]]$fan_x[[1]], as.Date("2026-11-30")) &&
        abs(late[["2026"]]$fan_c[[2]] - sum(rev[11:12])) < 1e-6)

t12 <- fpa_pnl_cone_ticks(months[1:12])
check("12 months: every month labelled, no year", length(t12$at) == 12L && identical(t12$text[[1]], fpa_shiny_month_short("2026-01")))
t35 <- fpa_pnl_cone_ticks(months)
check("35 months: one tick in three, January carries its year",
      length(t35$at) == 12L && any(grepl("2027", t35$text, fixed = TRUE)) && any(grepl("2028", t35$text, fixed = TRUE)))
t24 <- fpa_pnl_cone_ticks(months[1:24])
check("24 months: one tick in two", length(t24$at) == 12L)

annual <- data.frame(periode = c("2021-12", "2022-12", "2025-12"), REV = c(695735000, 843756000, 797113000))
cr <- fpa_pnl_closed_year_rev(annual, "2026")
check("annual columns give one total per closed year",
      identical(names(cr), c("2021", "2022", "2025")) && cr[["2025"]] == 797113000)
monthly <- data.frame(periode = c(format(seq(as.Date("2024-01-01"), by = "month", length.out = 12L), "%Y-%m"), "2025-01", "2025-02"),
                      REV = c(rep(10, 12), 5, 5))
cm <- fpa_pnl_closed_year_rev(monthly, "2026")
check("twelve months sum to the year; a partial year is left out",
      identical(names(cm), "2024") && cm[["2024"]] == 120)
check("open-year rows are not closed years", !length(fpa_pnl_closed_year_rev(data.frame(periode = "2026-12", REV = 1), "2026")))

inp <- list(pnl_year_2027 = FALSE)
check("a year chip is on by default when asked, and follows the click",
      isTRUE(fpa_shiny_year_on("2028", "2026", inp, default = TRUE)) &&
        !fpa_shiny_year_on("2027", "2026", inp, default = TRUE) &&
        !fpa_shiny_year_on("2025", "2026", inp, default = FALSE) &&
        isTRUE(fpa_shiny_year_on("2026", "2026", list())))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
