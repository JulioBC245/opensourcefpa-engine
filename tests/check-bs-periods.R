# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# The balance-sheet table opens on the current exercise, not the last forecast year.
# Run from the engine root: Rscript tests/check-bs-periods.R
`%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a
sys.source("R/fpa-health.R", environment())
sys.source("R/fpa-objectif.R", environment())
sys.source("R/fpa-bs.R", environment())
pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
months <- format(seq(as.Date("2024-01-01"), as.Date("2028-11-01"), by = "month"), "%Y-%m")
status <- data.frame(
  periode = months,
  status = ifelse(months <= "2026-11", "actual", "forecast"),
  stringsAsFactors = FALSE
)
cfg <- list(company = list(fiscal_year_end_month = 12L))
exercise <- fpa_bs_table_months(months, "exercise", config = cfg, status = status)
check("the exercise is 2026, not the forecast tail",
      identical(exercise[[1]], "2026-01") && identical(exercise[[length(exercise)]], "2026-12") &&
        !any(grepl("^2028", exercise)))
tail12 <- tail(months, 12)
check("the old window is the forecast year the table used to open on",
      identical(tail12[[1]], "2027-12") && identical(tail12[[length(tail12)]], "2028-11") &&
        !identical(exercise, tail12))
around <- fpa_bs_table_months(months, "around", today = as.Date("2026-12-17"))
check("twelve months around today include December 2026",
      length(around) == 12L && "2026-12" %in% around && !"2028-11" %in% around)
closes <- fpa_bs_table_months(months, "closes", config = cfg)
check("annual closes are Decembers only",
      length(closes) >= 3L && all(substr(closes, 6, 7) == "12") && !"2028-11" %in% closes)
pair <- fpa_bs_table_months(months, "pair", pair = c("2026-03", "2026-11"))
check("two dates stay two columns", identical(pair, c("2026-03", "2026-11")))
one <- fpa_bs_table_months(months, "range", pair = c("2026-08", "2026-08"))
five <- fpa_bs_table_months(months, "range", pair = c("2026-01", "2026-05"))
check("one column and five columns both keep their months",
      identical(one, "2026-08") && identical(five, sprintf("2026-%02d", 1:5)))
src <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
start <- regexpr("fpa_shiny_bs_grid <- function", src, fixed = TRUE)
stop <- regexpr("fpa_shiny_pnl_waterfall_plot <- function", src, fixed = TRUE)
body <- substr(src, start, stop)
check("the balance-sheet grid no longer takes the last twelve months",
      !grepl("tail(months, 12)", body, fixed = TRUE) && grepl("fpa_bs_table_months", body, fixed = TRUE))
check("app.R parses", isTRUE(tryCatch({ parse("app.R"); TRUE }, error = function(e) FALSE)))
cat(pass, "pass", fail, "fail\n")
if (fail > 0) quit(status = 1)
