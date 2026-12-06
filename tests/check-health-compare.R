# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Comparison Health: two months, a direction, and a different year-to-date span.
root <- Sys.getenv("FPA_LOCAL_DIR", ".")
options(fpa.lang = "fr")
source(file.path(root, "R", "fpa-config.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-health.R"), encoding = "UTF-8")

fail <- 0L
ncheck <- 0L
say <- function(ok, msg) {
  ncheck <<- ncheck + 1L
  if (!ok) fail <<- fail + 1L
  cat(if (ok) "ok   " else "FAIL ", msg, "\n", sep = "")
}

bs <- data.frame(
  periode = c("2026-01", "2026-10"),
  CASH = c(38, 45), AR = c(10, 10), INV = c(10, 10), OTHER_CA = c(0, 0),
  AP = c(80, 80), ST_DEBT = c(20, 20), LT_DEBT = c(10, 10), OTHER_CL = c(0, 0),
  PPE = c(40, 40), EQUITY = c(50, 50),
  stringsAsFactors = FALSE
)
pnl <- data.frame(
  periode = sprintf("2026-%02d", 1:10),
  REV = rep(100, 10), COGS = rep(60, 10), GP = rep(40, 10),
  EBITDA = rep(20, 10), OI = rep(15, 10), FIN = rep(5, 10),
  stringsAsFactors = FALSE
)

jan <- fpa_health_month(bs, pnl, "2026-01", 1L)
oct <- fpa_health_month(bs, pnl, "2026-10", 1L)
same <- fpa_health_month(bs, pnl, "2026-01", 1L, days = NULL)
pick <- function(df, id) df$value[df$id == id][[1]]
say(nrow(jan) > 0 && nrow(oct) > 0, "both months return a ratio frame")
say(abs(pick(jan, "cash_ratio") - 0.38) < 1e-9, "January cash ratio is 0.38")
say(abs(pick(oct, "cash_ratio") - 0.45) < 1e-9, "October cash ratio is 0.45")
say(abs(pick(jan, "cash_ratio") - pick(same, "cash_ratio")) < 1e-9, "omitted days match an explicit NULL")

d <- fpa_health_delta("cash_ratio", pick(jan, "cash_ratio"), pick(oct, "cash_ratio"))
say(identical(d$word, "better"), "0.38 x toward 0.45 x improves")
flat <- fpa_health_delta("cash_ratio", 0.40, 0.40)
say(identical(flat$word, "flat"), "an unchanged ratio is steady")

pts <- fpa_health_points(bs, pnl, c("2026-01", "2026-10"), 1L)
say(identical(sort(unique(pts$periode)), c("2026-01", "2026-10")), "the compare path keeps both months")
cash_pts <- pts[pts$id == "cash_ratio", , drop = FALSE]
say(nrow(cash_pts) == 2L, "each month has its own cash ratio")

lab_a <- fpa_health_ytd_label("2026-01", 1L, pnl$periode)
lab_b <- fpa_health_ytd_label("2026-10", 1L, pnl$periode)
say(nzchar(lab_a) && nzchar(lab_b) && !identical(lab_a, lab_b), "the year-to-date spans differ")
say(grepl("1 mois", lab_a, fixed = TRUE) && grepl("10 mois", lab_b, fixed = TRUE), "January is 1 month and October is 10")

cat(sprintf("RESULT passed=%d failed=%d\n", ncheck - fail, fail))
if (fail > 0L) quit(status = 1)
