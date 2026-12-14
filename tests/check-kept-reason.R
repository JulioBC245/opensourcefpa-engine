# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# A kept series the calculation does not read says why. Two kept series that move together are flagged.
# Run from the opensourcefpa-engine root: Rscript tests/check-kept-reason.R

`%||%` <- function(a, b) if (is.null(a)) b else a
root <- if (file.exists("app.R")) "." else ".."
source(file.path(root, "R", "fpa-config.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-lines.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-driver-grade.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-pnl.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-forecast.R"), encoding = "UTF-8")

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
months <- function(n, from = "2026-01") {
  format(seq(as.Date(paste0(from, "-01")), by = "month", length.out = n), "%Y-%m")
}
actual <- months(11)
forecast <- "2026-12"
t <- c(900, 950, 1000, 980, 1020, 1100, 1050, 990, 1010, 1080, 1060)
cogs <- t / 0.92 * 1.2 * 1000 + 5000
grade <- function(id, name, line) {
  data.frame(series_id = id, series_name = name, target_line = line, relation = "independent", stringsAsFactors = FALSE)
}
al <- function(id, x, y) data.frame(periode = actual[seq_along(x)], series_id = id, driver = x, target = y, stringsAsFactors = FALSE)
keep <- function(...) lapply(c(...), function(id) list(series_id = id, verdict = "Keep"))
rev_cfg <- list(mechanisms = list(capacity_x_util_x_rate = TRUE))

on_rev <- grade("t1", "tonnes", "REV")
plan <- fpa_driver_adopt_plan(rev_cfg, on_rev, keep("t1"), al("t1", t, t * 900), actual)
check("tonnes on a mechanism-built revenue line stays out", !("t1" %in% plan$ids))
check("the reason names the built line", identical(unname(plan$why[["t1"]]), "line_built:REV"))
txt <- fpa_driver_adopt_why_text(plan$why[["t1"]])
check("the sentence names Chiffre d'affaires", grepl("Chiffre d'affaires", txt, fixed = TRUE) && grepl("formule", txt, fixed = TRUE))

marked <- fpa_driver_mark_adopted(cbind(on_rev, state_used = FALSE), rev_cfg, keep("t1"), al("t1", t, t * 900), actual)
check("Non is never silent for a kept series", !isTRUE(marked$state_used[[1]]) && nzchar(marked$adopt_why[[1]]))

on_cogs <- grade("t1", "tonnes", "COGS")
plan2 <- fpa_driver_adopt_plan(rev_cfg, on_cogs, keep("t1"), al("t1", t, cogs), actual, forecast = forecast)
check("tonnes on Achats enters the calculation", "t1" %in% plan2$ids && !length(plan2$why))
marked2 <- fpa_driver_mark_adopted(cbind(on_cogs, state_used = FALSE), rev_cfg, keep("t1"), al("t1", t, cogs), actual)
check("Dans le calcul is Oui with no reason", isTRUE(marked2$state_used[[1]]) && !nzchar(marked2$adopt_why[[1]]))
pnl <- data.frame(
  periode = c(actual, forecast), REV = 2e6, OTHER_OP_INC = 0,
  COGS = c(cogs, 1), PAYROLL = 1e5, OPEX_OTHER = 1e5, D_A = 1e4, FIN = 0, EXCEP = 0, TAX = 0,
  stringsAsFactors = FALSE
)
pnl <- fpa_pnl_derive(pnl)
got <- fpa_pnl_apply_kept_series(pnl, rev_cfg, "", actual, forecast, grades = on_cogs, aligned = al("t1", t, cogs), saved = keep("t1"))
dec <- got$COGS[got$periode == "2026-12"]
check("the open month of Achats moves to the fitted line", abs(dec - (1060 / 0.92 * 1.2 * 1000 + 5000)) < 1)

short <- fpa_driver_mark_adopted(cbind(grade("s1", "short", "OPEX_OTHER"), state_used = FALSE), list(), keep("s1"), al("s1", 1:6, 10 + 1:6), actual)
check("fewer than 8 months says so", identical(short$adopt_why[[1]], "short"))
flat <- fpa_driver_mark_adopted(cbind(grade("f1", "flat", "OPEX_OTHER"), state_used = FALSE), list(), keep("f1"), al("f1", rep(5, 11), 10 + 1:11), actual)
check("a series that does not move says so", identical(flat$adopt_why[[1]], "flat"))

x <- c(3, 7, 2, 9, 4, 8, 1, 6, 5, 10, 2)
z <- x + c(0.01, -0.02, 0.015, -0.01, 0.02, -0.015, 0.01, -0.02, 0.015, -0.01, 0.005)
y <- 1000 + 40 * x + 5e4 * (z - x)
two <- rbind(grade("a", "quantite", "OPEX_OTHER"), grade("b", "tonnes", "OPEX_OTHER"))
two_al <- rbind(al("a", x, y), al("b", z, y))
pairs <- fpa_driver_close_pairs(two_al, c("a", "b"), c(a = "quantite", b = "tonnes"), actual)
check("two series that move together are found", nrow(pairs) == 1L && abs(pairs$r[[1]]) >= 0.95)
plan3 <- fpa_driver_adopt_plan(list(), two, keep("a", "b"), two_al, actual)
dropped <- setdiff(c("a", "b"), plan3$ids)
codes <- unname(unlist(plan3$why[dropped]))
check("a series dropped beside its twin is called too close", length(dropped) >= 1L && all(startsWith(codes, "close:")))
check("the close sentence names the other series", grepl("trop proche de", fpa_driver_adopt_why_text("close:quantite"), fixed = TRUE))
far <- fpa_driver_close_pairs(rbind(al("a", x, y), al("c", rev(x), y)), c("a", "c"), c(a = "quantite", c = "autre"), actual)
check("unrelated series are not flagged", nrow(far) == 0L)

cat("KEPT_REASON pass=", pass, " fail=", fail, "\n", sep = "")
quit(status = if (fail == 0L) 0L else 1L)
