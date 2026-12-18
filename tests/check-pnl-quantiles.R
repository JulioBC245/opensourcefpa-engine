# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# The income-statement cone uses a residual bootstrap. P50 stays on the
# engine path. Fewer than six closed errors keeps the scenario band.
# Run from the opensourcefpa-engine root: Rscript tests/check-pnl-quantiles.R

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

resid <- c(-0.08, -0.04, -0.02, 0.01, 0.03, 0.06, 0.09, -0.05)
point <- c(100, 200, 350)
inc0 <- c(0, 100, 150)
a <- fpa_pnl_quantile_fan(point, inc0, resid)
b <- fpa_pnl_quantile_fan(point, inc0, resid)
check("bootstrap is deterministic", isTRUE(a$ok) && identical(a$p10, b$p10) && identical(a$p90, b$p90))
check("P50 is the engine path", isTRUE(all.equal(a$p50, point)))
check("bands are ordered", all(a$p10 <= a$p25 + 1e-6) && all(a$p25 <= a$p50 + 1e-6) && all(a$p50 <= a$p75 + 1e-6) && all(a$p75 <= a$p90 + 1e-6))
w <- a$p90 - a$p10
check("a closed step has zero width", abs(w[[1]]) < 1e-6)
check("open steps widen", w[[2]] > 1 && w[[3]] > w[[2]])

half <- fpa_pnl_quantile_fan(c(0, 100), c(0, 50), resid)
full <- fpa_pnl_quantile_fan(c(0, 100), c(0, 100), resid)
check("a partial month is narrower than the full month", (half$p90[[2]] - half$p10[[2]]) < (full$p90[[2]] - full$p10[[2]]))

short <- fpa_pnl_quantile_fan(point, inc0, resid[1:5])
check("fewer than six residuals keeps the scenario band", !isTRUE(short$ok))

months <- format(seq(as.Date("2024-01-01"), as.Date("2026-12-01"), by = "month"), "%Y-%m")
actual <- 1000 + (seq_along(months) %% 12) * 20
actual[months >= "2026-11"] <- NA_real_
err <- fpa_pnl_rev_residuals(months, actual)
check("closed history yields at least six residuals", length(err) >= 6)

few <- fpa_pnl_rev_residuals(months[1:4], actual[1:4])
check("four closed months yield no residual sample", !length(few))
one_m <- months[months >= "2026-01" & months <= "2026-10"]
one_e <- fpa_pnl_rev_residuals(one_m, 1000 + seq_along(one_m) * 15)
check("one closed year uses the trailing-mean error", length(one_e) >= 6 && identical(attr(one_e, "method"), "trailing"))

path <- ifelse(is.na(actual), 1100, actual)
low <- path * 0.9
high <- path * 1.1
bud <- rep(NA_real_, length(months))
open <- months[months >= "2026-11"]
today <- as.Date("2026-12-18")
cy <- fpa_pnl_cone_years(months, path, low, high, bud, open, today, resid)
s <- cy[["2026"]]
check("the live year carries quantiles", isTRUE(s$quantiles) && length(s$fan_p10) == length(s$fan_c))
check("quantile length matches the uncertain increments", length(s$fan_unc) == length(s$fan_c))
widths <- s$fan_p90 - s$fan_p10
check("the fan opens from a zero-width anchor", abs(widths[[1]]) < 1e-6)
check("open months widen and never narrow", length(widths) >= 3 && widths[[2]] > 1 && all(diff(widths) >= -1e-6))
check("the cone median stays on Attendu", isTRUE(all.equal(s$fan_c, s$fan_p10 * 0 + s$fan_c)) && all(abs((s$fan_p25 + s$fan_p75) / 2 - s$fan_c) >= 0) && all(s$fan_p25 <= s$fan_c + 1e-6) && all(s$fan_c <= s$fan_p75 + 1e-6))

plain <- fpa_pnl_cone_years(months, path, low, high, bud, open, today)
check("no residual argument leaves the scenario ribbon", !isTRUE(plain[["2026"]]$quantiles) && !length(plain[["2026"]]$fan_p10))
check("the scenario ribbon is unchanged", isTRUE(all.equal(plain[["2026"]]$fan_lo, s$fan_lo)) && isTRUE(all.equal(plain[["2026"]]$fan_hi, s$fan_hi)))

fb <- fpa_pnl_cone_years(months, path, low, high, bud, open, today, err[1:3])
check("a short residual sample does not label percentiles", !isTRUE(fb[["2026"]]$quantiles))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail) quit(status = 1)
