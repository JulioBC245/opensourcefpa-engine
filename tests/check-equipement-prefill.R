# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Équipement: the website example scaled to the dossier, Impact on EBIT, old long loans kept.
# Run from the opensourcefpa-engine root: Rscript tests/check-equipement-prefill.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
fpa_lang_set <- if (exists("fpa_lang_set", mode = "function")) fpa_lang_set else function(...) invisible(NULL)

# 1. Scaling by company size.
same <- fpa_equipement_scaled_example(8000000)
check("8 000 000 € gives the example values", same$scaled && same$factor == 1 &&
  same$price == 1200000 && same$loan == 1040000 && same$margin == 35000 && same$savings == 30000)
two <- fpa_equipement_scaled_example(16000000)
check("16 000 000 € doubles price, loan, margin and savings", two$price == 2400000 && two$loan == 2080000 &&
  two$margin == 70000 && two$savings == 60000)
check("rate, loan term, life, method and delay do not scale", two$rate == 4.5 && two$term == 5 && two$life == 7 &&
  identical(two$method, "lin") && two$delay == 8)
odd <- fpa_equipement_scaled_example(8333333)
check("amounts round to whole euros", odd$price == 1250000 && odd$loan == 1083333 && odd$margin == 36458 && odd$savings == 31250)
none <- fpa_equipement_scaled_example(NA)
check("no revenue keeps the example values, not scaled", !none$scaled && none$factor == 1 && none$price == 1200000)
check("a zero or negative revenue is not a size", !fpa_equipement_scaled_example(0)$scaled && !fpa_equipement_scaled_example(-5)$scaled)
small <- fpa_equipement_scaled_example(5000)
check("a tiny company is held at the 1 000 € price floor and says so", small$price == 1000 && "price" %in% small$capped && small$loan <= small$price)
big <- fpa_equipement_scaled_example(500000000)
check("a large company is held at the 5 000 000 € field limit", big$price == 5000000 && big$loan == 5000000 && "price" %in% big$capped)
mid <- fpa_equipement_scaled_example(877173)
check("a factory near 877 173 € opens near 131 576 €, not 13 158 €", mid$price == 131576 && mid$loan == 114032)
check("a normal size has nothing capped", !length(two$capped))

note <- fpa_equipement_example_note(two, "fr")
check("the label says adapted to the size of the company", grepl("Exemple adapté à la taille de l’entreprise", note, fixed = TRUE))
check("the label shows the factor and both revenues", grepl("× 2,00", note, fixed = TRUE) &&
  grepl("16\u202f000\u202f000 €", note, fixed = TRUE) && grepl("8\u202f000\u202f000 €", note, fixed = TRUE))
check("the plain label explains the missing revenue", grepl("chiffre d’affaires du dossier manque", fpa_equipement_example_note(none, "fr"), fixed = TRUE))
check("a capped value adds the limit sentence", grepl("limite du champ", fpa_equipement_example_note(small, "fr"), fixed = TRUE))
check("the English label has no contraction", !grepl("n't|'s ", fpa_equipement_example_note(two, "en")))

# 2. The fixture dossier.
cfg <- fpa_ensure_fixtures()
res <- fpa_run(cfg, write = FALSE, stop_on_error = FALSE)
ca <- fpa_copper_map(list(config = res$config, finance = list(pnl = res$pnl, period_status = res$period_status)))$ca
fx <- fpa_equipement_scaled_example(ca)
cat(sprintf("FIXTURE revenue %.0f factor %.4f price %d loan %d margin %d savings %d\n", ca, fx$factor, fx$price, fx$loan, fx$margin, fx$savings))
check("the fixture has a revenue and a scaled example", is.finite(ca) && ca > 0 && fx$scaled)
check("fixture price is the example price times the factor, in whole euros", fx$price == min(5000000, max(1000, round(1200000 * ca / 8000000))) && fx$price == round(fx$price))

# 3. Impact counts equipment operating income as EBIT.
item <- list(
  id = "t1", name = "Test", price = 120000, loan = 104000, rate = 4.5, term = 5, life = 7, method = "lin",
  delay = 8, rev = TRUE, cost = FALSE, none = FALSE, margin = 3500, savings = 0, start_ym = "2026-12"
)
s <- fpa_saved_series("investments", item)
m <- s$res$margin_m[-1]
da <- vapply(seq_len(s$H), function(k) if (k + 1L <= length(s$res$da)) s$res$da[[k + 1L]] else 0, numeric(1))
check("operating income is margin less depreciation, month by month", identical(s$oi, fpa_treso_euro_round(m - da)))
check("EBITDA is kept beside it", identical(s$ebitda, fpa_treso_euro_round(m)))
check("linear depreciation is 1 428,57 € a month once it starts", any(abs(da - 1428.57) < 0.005))
check("cash is unchanged by the depreciation", identical(s$cash, fpa_treso_euro_round(m - vapply(seq_len(s$H), function(k) (if (k == 1L) s$res$down else 0) + (if (k <= s$res$n) s$res$inst[[k + 1L]] else 0), numeric(1)))))
pnl_one <- data.frame(periode = "2027-06", OI = 5000)
cash_one <- data.frame(periode = "2027-06", cash_close = 10000)
applied <- fpa_saved_apply_result(list(pnl = pnl_one, cash = cash_one), investments = list(item))
k_jun <- fpa_saved_month_index("2026-12", "2027-06")
check("Impact adds the EBIT of June 2027, not the margin", abs(applied$pnl$OI[[1]] - (5000 + s$oi[[k_jun]])) < 0.005 && s$oi[[k_jun]] < s$ebitda[[k_jun]])
deg <- item
deg$method <- "deg"
deg$start_ym <- "2027-03"
sd <- fpa_saved_series("investments", deg)
direct <- fpa_equipement_compute(120000, 104000, 4.5, 5, 8, 3500, 0, FALSE, life_years = 7, method = "deg", start_ym = "2027-03")
check("dégressif uses the saved purchase month for its first year", identical(sd$res$da, direct$da))
nob <- item
nob$rev <- FALSE
nob$none <- TRUE
check("with no benefit, operating income is minus the depreciation", all(fpa_saved_series("investments", nob)$oi <= 0))

# 4. An item saved with a 15-year loan keeps it.
old <- item
old$term <- 15
old$loan <- NULL
old$down <- 20000
so <- fpa_saved_series("investments", old)
check("a 15-year loan stays 180 instalments", so$res$n == 180L)
check("and opens with its loan from the down payment", so$res$loan == 100000)

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
