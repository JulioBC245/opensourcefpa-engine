# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Driver weight: one lever at a time, -30 % to +30 %, on the open months.
# The weight must tie to the low and high cases, and the tranches must add up.
# Run from the opensourcefpa-engine root: Rscript tests/check-driver-weight.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
near <- function(a, b, tol = 1e-6) isTRUE(is.finite(a) && is.finite(b) && abs(a - b) <= tol)

pnl <- data.frame(
  periode = c("2026-08", "2026-09"),
  REV = c(100, 100), OTHER_OP_INC = 0, COGS = c(40, 40), PAYROLL = c(0, 0),
  OPEX_OTHER = c(10, 10), D_A = 0, FIN = 0, EXCEP = 0, TAX = 0,
  stringsAsFactors = FALSE
)
pnl <- fpa_pnl_derive(pnl)
inputs <- data.frame(
  id = c("quantite", "prix", "cout.variable.pct", "dso"),
  label = c("Volume vendu", "Prix unitaire", "Coût variable", "Délai clients"),
  low_pct = c(10, 20, 20, 20), high_pct = c(10, 20, 20, 20),
  stringsAsFactors = FALSE
)
cfg <- list(
  mechanisms = list(variable_cost_pct_or_unit = TRUE, qty_x_price = TRUE,
                    capacity_x_util_x_rate = TRUE, headcount_x_cost = TRUE),
  scenario_ranges = list(inputs = inputs)
)

low <- fpa_scenario_pnl(pnl, inputs[3, ], "low", "2026-08", cfg)
check("cost case raises COGS by its width", near(low$COGS[[2]], 48))
check("closed month untouched", near(low$REV[[1]], 100) && near(low$COGS[[1]], 40))

w <- fpa_driver_weight(pnl, cfg, "2026-08", "qty_x_price")
s <- w$summary
row <- function(id) s[s$id == id, , drop = FALSE]
check("weight ok on one open month", isTRUE(w$ok) && identical(w$n_months, 1L))
check("base OI is the open month", near(w$base_oi, 50))
check("volume +10 % adds 6", near(row("quantite")$up10, 6))
check("volume -10 % removes 6", near(row("quantite")$down10, -6))
check("price weighs like volume when cost follows revenue", near(row("prix")$per10, row("quantite")$per10))
check("cost +10 % removes 4", near(row("cout.variable.pct")$up10, -4))
check("tranches equal on a straight response",
      near(row("quantite")$next10, 6) && near(row("quantite")$third10, 6) && identical(row("quantite")$shape, "straight"))
check("elasticity 1.2 (6 / 50 per 10 %)", near(row("quantite")$elasticity, 1.2))
check("ranked by size", identical(s$id[[1]], "quantite") || identical(s$id[[1]], "prix"))
check("curve has 7 steps per lever", all(table(w$curve$id) == 7L))
check("curve passes through zero at step 0", all(abs(w$curve$delta[w$curve$step == 0]) < 1e-9))

lev <- w$levers
st <- function(id) lev$status[lev$id == id]
check("days are cash only", identical(st("dso"), "cash_only"))
check("capacity identity levers set aside under qty x price", identical(st("taux_utilisation"), "other_identity"))
check("headcount with zero payroll moves nothing", identical(st("effectif"), "zero_line"))
check("sales levers listed", setequal(w$sales_ids, c("quantite", "prix")))
check("interaction residual is 0.6", near(w$residual10, 0.6))
check("together curve bends upward", {
  d <- w$together$delta
  up <- diff(d[w$together$step >= 0])
  length(up) == 3L && all(diff(up) > 0)
})

ranks <- fpa_scenario_ranks(pnl, cfg, "2026-08", "qty_x_price")
for (id in intersect(ranks$id, s$id)) {
  r <- ranks[ranks$id == id, , drop = FALSE]
  scaled <- 2 * abs(row(id)$per10) * r$high_pct / 10
  check(paste("rank span ties for", id), near(abs(r$oi_span), scaled, 1e-6))
}

none <- fpa_driver_weight(pnl, cfg, c("2026-08", "2026-09"), "qty_x_price")
check("no open month gives no weight", !isTRUE(none$ok) && identical(none$n_months, 0L))
check("empty P&L gives no weight", !isTRUE(fpa_driver_weight(pnl[0, ], cfg, character(), "")$ok))
zero <- pnl
zero$REV <- 0
zero$COGS <- 0
zero <- fpa_pnl_derive(zero)
wz <- fpa_driver_weight(zero, cfg, "2026-08", "qty_x_price")
check("all-zero sales: sales levers move nothing", all(wz$levers$status[wz$levers$id %in% c("quantite", "prix")] == "zero_line"))
long <- do.call(rbind, lapply(1:24, function(k) {
  x <- pnl[2, ]
  x$periode <- format(seq(as.Date("2026-11-01"), by = "month", length.out = 24)[[k]], "%Y-%m")
  x
}))
wl <- fpa_driver_weight(long, cfg, character(), "qty_x_price")
check("24 open months scale the weight", near(wl$summary$up10[wl$summary$id == "quantite"], 24 * 6))
check("per month column divides by the window", near(wl$summary$per_month10[wl$summary$id == "quantite"], 6))

cat(sprintf("RESULT passed=%d failed=%d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
