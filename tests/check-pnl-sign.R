# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# P&L sign: a signed financial block flips once, a positive expense stays, a miss is an error.
# Run from the opensourcefpa-engine root: Rscript tests/check-pnl-sign.R
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
row <- function(lab, fl, amt, per = "2026-01-31") {
  data.frame(
    libelle = lab, functional_label = fl, period_end = per, grain = "month",
    montant = amt, stringsAsFactors = FALSE
  )
}
near <- function(a, b) is.finite(a) && is.finite(b) && abs(a - b) <= 1

jan <- rbind(
  row("Revenue", "REV", 73206000),
  row("COGS", "COGS", 50032727),
  row("OPEX", "OPEX_OTHER", 20141829),
  row("DA", "D_A", 2513889),
  row("Interest Expense", "FIN", -281139),
  row("Interest Income", "FIN", 521),
  row("Currency", "FIN", -72888),
  row("Other", "FIN", 22075),
  row("Tax", "TAX", 39086),
  row("Operating Income", "SUBTOTAL", 517555),
  row("Net Income", "SUBTOTAL", 147038)
)
aligned <- fpa_pnl_align_net_sign(jan)
fin <- sum(aligned$montant[aligned$functional_label == "FIN"])
pnl <- fpa_build_pnl(aligned)
check("January flips the signed financial block", isTRUE(attr(aligned, "fpa_sign_flipped")))
check("January financial result is 331431", near(fin, 331431))
check("January operating result stays 517555", near(pnl$OI[[1]], 517555))
check("January net result is 147038", near(pnl$NI[[1]], 147038))
gate <- fpa_pnl_source_gate(pnl, aligned)
check("January gate is clear", !nrow(gate))

kept <- fpa_pnl_align_net_sign(rbind(
  row("Revenue", "REV", 1000),
  row("Financial", "FIN", 100),
  row("Net Income", "SUBTOTAL", 900)
))
check("A positive expense that already matches is not flipped", !isTRUE(attr(kept, "fpa_sign_flipped")))
check("That financial result stays 100", near(sum(kept$montant[kept$functional_label == "FIN"]), 100))

mar <- rbind(
  row("Revenue", "REV", 83305440, "2026-03-31"),
  row("COGS", "COGS", 54377483, "2026-03-31"),
  row("OPEX", "OPEX_OTHER", 19925730, "2026-03-31"),
  row("DA", "D_A", 2513889, "2026-03-31"),
  row("Interest Expense", "FIN", -281139, "2026-03-31"),
  row("Interest Income", "FIN", 521, "2026-03-31"),
  row("Currency", "FIN", -72888, "2026-03-31"),
  row("Other", "FIN", 22075, "2026-03-31"),
  row("Gain", "EXCEP", 2000000, "2026-03-31"),
  row("Tax", "TAX", 1712950, "2026-03-31"),
  row("Operating Income", "SUBTOTAL", 6488338, "2026-03-31"),
  row("Net Income", "SUBTOTAL", 6443957, "2026-03-31")
)
mar_a <- fpa_pnl_align_net_sign(mar)
mar_pnl <- fpa_build_pnl(mar_a)
check("March gain flips with the financial block", near(mar_pnl$EXCEP[[1]], -2000000))
check("March net result is 6443957", near(mar_pnl$NI[[1]], 6443957))

bad <- aligned
bad$montant[bad$libelle == "Net Income"] <- 1
bad_pnl <- fpa_build_pnl(bad)
bad_gate <- fpa_pnl_source_gate(bad_pnl, bad)
check("A net result that misses the file is an error", any(bad_gate$code == "pnl_recon_ni" & bad_gate$severity == "error"))
check("The matching operating result is not flagged", !any(bad_gate$code == "pnl_recon_oi"))

long <- data.frame(
  libelle = c("Interest Expense", "Net Interest Exp."),
  period_end = "2026-01-31", grain = "month",
  montant = c(-100, -100), stringsAsFactors = FALSE
)
agg <- fpa_map_amounts(long, c("Interest Expense" = "FIN", "Net Interest Exp." = "SUBTOTAL"))
check("The interest subtotal is not added a second time", near(sum(agg$montant[agg$functional_label == "FIN"]), -100))
ctrls <- attr(agg, "fpa_controls")
check("The subtotal is kept as a control", !is.null(ctrls) && any(ctrls$functional_label == "SUBTOTAL"))

locked_pnl <- pnl
locked_pnl$FIN[[1]] <- -612049
locked_pnl <- fpa_pnl_derive(locked_pnl)
kept <- fpa_pnl_prefer_source(pnl, locked_pnl, aligned, NULL)
check("a stale frozen close gives January back", near(kept$pnl$FIN[[1]], 331431) && near(kept$pnl$NI[[1]], 147038))
check("the stale close is flagged", any(kept$findings$code == "pnl_lock_stale" & kept$findings$severity == "warning"))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail) quit(status = 1)
