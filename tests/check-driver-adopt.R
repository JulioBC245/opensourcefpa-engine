# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# A kept statistical series drives its line. A formula column does not get a second path.
# Run from the opensourcefpa-engine root: Rscript tests/check-driver-adopt.R

`%||%` <- function(a, b) if (is.null(a)) b else a
root <- if (file.exists("app.R")) "." else ".."
source(file.path(root, "R", "fpa-config.R"), encoding = "UTF-8")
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
actual <- months(10)
forecast <- c("2026-11", "2026-12", "2027-01")
x <- 1:10
y <- 100 + 2 * x
aligned <- data.frame(
  periode = actual,
  series_id = "kwh-1",
  driver = x,
  target = y,
  stringsAsFactors = FALSE
)
grades <- data.frame(
  series_id = "kwh-1",
  series_name = "kwh",
  target_line = "OPEX_OTHER",
  relation = "independent",
  stringsAsFactors = FALSE
)
keep <- list(list(series_id = "kwh-1", verdict = "Keep"))
reject <- list(list(series_id = "kwh-1", verdict = "Reject"))
config <- list()
pnl <- data.frame(
  periode = c(actual, forecast),
  REV = 1000, OTHER_OP_INC = 0, COGS = 100, PAYROLL = 100,
  OPEX_OTHER = c(y, 999, 999, 999),
  D_A = 10, FIN = 0, EXCEP = 0, TAX = 0,
  stringsAsFactors = FALSE
)
pnl <- fpa_pnl_derive(pnl)
got <- fpa_pnl_apply_kept_series(
  pnl, config, "", actual, forecast,
  grades = grades, aligned = aligned, saved = keep
)
check("November follows the last closed kwh", abs(got$OPEX_OTHER[got$periode == "2026-11"] - 120) < 1e-6)
check("January next year uses last January", abs(got$OPEX_OTHER[got$periode == "2027-01"] - 102) < 1e-6)
check("a closed month stays on the books", abs(got$OPEX_OTHER[got$periode == "2026-01"] - 102) < 1e-6)
orig_oi <- pnl$OI[pnl$periode == "2026-11"]
check("open-month operating result follows the new line", abs(got$OI[got$periode == "2026-11"] - (orig_oi + (999 - 120))) < 1e-6)
left <- fpa_pnl_apply_kept_series(
  pnl, config, "", actual, forecast,
  grades = grades, aligned = aligned, saved = reject
)
check("Écarter leaves the open month", abs(left$OPEX_OTHER[left$periode == "2026-11"] - 999) < 1e-6)
vol <- data.frame(periode = "2026-11", kwh = 50, stringsAsFactors = FALSE)
typed <- fpa_pnl_apply_kept_series(
  pnl, config, "", actual, forecast,
  grades = grades, aligned = aligned, saved = keep, volumes = vol
)
check("a typed kwh replaces the seasonal extension", abs(typed$OPEX_OTHER[typed$periode == "2026-11"] - 200) < 1e-6)

marked <- fpa_driver_mark_adopted(cbind(grades, state_used = FALSE), config, keep, aligned, actual)
check("Dans le calcul is on for a kept kwh", isTRUE(marked$state_used[[1]]))
marked_off <- fpa_driver_mark_adopted(cbind(grades, state_used = FALSE), config, reject, aligned, actual)
check("Écarter turns Dans le calcul off", !isTRUE(marked_off$state_used[[1]]))

qty <- grades
qty$series_id <- "q1"
qty$series_name <- "quantite"
qty$target_line <- "REV"
qty_al <- aligned
qty_al$series_id <- "q1"
cfg_qty <- list(mechanisms = list(qty_x_price = TRUE))
qty_grades <- rbind(grades, qty)
qty_keep <- c(keep, list(list(series_id = "q1", verdict = "Keep")))
plan <- fpa_driver_adopt_plan(cfg_qty, qty_grades, qty_keep, rbind(aligned, qty_al), actual)
check("a formula column is not given a second path", !("q1" %in% plan$ids) && "kwh-1" %in% plan$ids)

z <- 2 * x
y2 <- 50 + x + 3 * z
both_g <- rbind(
  data.frame(series_id = "a", series_name = "kwh", target_line = "OPEX_OTHER", relation = "independent", stringsAsFactors = FALSE),
  data.frame(series_id = "b", series_name = "heures_machine", target_line = "OPEX_OTHER", relation = "independent", stringsAsFactors = FALSE)
)
both_al <- rbind(
  data.frame(periode = actual, series_id = "a", driver = x, target = y2, stringsAsFactors = FALSE),
  data.frame(periode = actual, series_id = "b", driver = z, target = y2, stringsAsFactors = FALSE)
)
both_keep <- list(list(series_id = "a", verdict = "Keep"), list(series_id = "b", verdict = "Keep"))
pnl2 <- pnl
pnl2$OPEX_OTHER <- c(y2, 1, 1, 1)
pnl2 <- fpa_pnl_derive(pnl2)
got2 <- fpa_pnl_apply_kept_series(
  pnl2, config, "", actual, forecast,
  grades = both_g, aligned = both_al, saved = both_keep
)
# November uses last x=10 and last z=20: 50 + 10 + 60 = 120
check("two kept series share one line", abs(got2$OPEX_OTHER[got2$periode == "2026-11"] - 120) < 1e-4)

options(fpa.adopt_series = FALSE)
held <- fpa_pnl_apply_kept_series(
  pnl, config, "", actual, forecast,
  grades = grades, aligned = aligned, saved = keep
)
options(fpa.adopt_series = NULL)
check("the switch leaves the books alone", abs(held$OPEX_OTHER[held$periode == "2026-11"] - 999) < 1e-6)

check("a book that already has the fit matches", isTRUE(fpa_driver_book_matches_plan(got, got, lines = "OPEX_OTHER", months = forecast)))
stale <- pnl
check("a book from before the fit does not match", !isTRUE(fpa_driver_book_matches_plan(stale, got, lines = "OPEX_OTHER", months = forecast)))
flipped <- got[rev(seq_len(nrow(got))), , drop = FALSE]
check("row order does not decide the match", isTRUE(fpa_driver_book_matches_plan(flipped, got, lines = "OPEX_OTHER", months = forecast)))

source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-chain.R"), encoding = "UTF-8")
nodes <- data.frame(
  id = c("src:src-sort-13", "src:src-sort-9"),
  col = c("source", "source"),
  title = c("Kilowatts", "Prix"),
  status = c("sans suite", "sans suite"),
  detail = c("old", "old"),
  path = c("C:/tmp/kilowatts.csv", "C:/tmp/prix.csv"),
  stringsAsFactors = FALSE
)
marked <- fpa_chain_mark_kept(nodes, "src-sort-13")
check("a kept source is not an unused file", identical(as.character(marked$status[[1]]), "lu"))
check("another file stays unused", identical(as.character(marked$status[[2]]), "sans suite"))
check("the kept file does not get the unused sentence", !grepl("Aucun calcul", marked$detail[[1]], fixed = TRUE))
twin <- nodes
twin$title <- c("Kilowatts", "Kilowatts")
twin <- fpa_chain_mark_kept(twin, "src-sort-13")
check("a same-name file does not stay unused", identical(as.character(twin$status[[2]]), "doublon"))
check("the same-name file does not get the unused sentence", !grepl("Aucun calcul", twin$detail[[2]], fixed = TRUE))

cat("ADOPT pass=", pass, " fail=", fail, "\n", sep = "")
quit(status = if (fail == 0L) 0L else 1L)
