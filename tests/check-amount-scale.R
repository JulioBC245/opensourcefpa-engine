# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# A confirmed unit scales that file's euro columns. A banner never does.
# Run from the opensourcefpa-engine root: Rscript tests/check-amount-scale.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

check("millions of euros are 1 000 000",
  identical(fpa_source_configured_scale(list(source_unit = "MEUR")), 1e6))
check("an explicit factor wins over the unit code",
  identical(fpa_source_configured_scale(list(amount_scale = 1000, source_unit = "MEUR")), 1000))
check("a missing unit stays in euros",
  identical(fpa_source_configured_scale(list()), 1))
check("kWh is not a monetary file",
  !isTRUE(fpa_source_is_monetary(list(file_role = "ops_other", source_name = "kWh"))))
check("fixed charges are a monetary file",
  isTRUE(fpa_source_is_monetary(list(file_role = "ops_other", source_name = "Charges fixes"))))
check("a kWh factor is not applied",
  identical(fpa_source_amount_scale(list(file_role = "ops_other", source_name = "kWh", amount_scale = 1000)), 1))
check("DSO is not euros", !isTRUE(fpa_param_is_euro("dso")))
check("a fixed charge is euros", isTRUE(fpa_param_is_euro("charge.fixe.loyer")))
check("a tax rate is not euros", !isTRUE(fpa_param_is_euro("taux.impot")))

dir <- tempfile("fpa-scale-")
dir.create(dir)
pnl_csv <- file.path(dir, "pnl.csv")
utils::write.csv(
  data.frame(Libelle = "Sales", Periode = "2026-01", Montant = "1.5", stringsAsFactors = FALSE),
  pnl_csv, row.names = FALSE
)
pnl_cfg <- list(
  sources = list(list(
    source_id = "pnl",
    file_role = "pnl_monthly",
    source_unit = "MEUR",
    column_map = list(Libelle = "libelle", Periode = "periode", Montant = "montant")
  )),
  paths = list(pnl_monthly = pnl_csv, working_root_hint = dir),
  line_map_pnl = list(Sales = "REV")
)
got <- fpa_read_financial_source(pnl_cfg, "pnl_monthly", list(working = dir, work = dir, input = dir, fixtures = dir))
check("a millions unit scales the income-statement amount",
  isTRUE(got$ok) && abs(got$long$montant[[1]] - 1.5e6) < 1)

kwh_csv <- file.path(dir, "kwh.csv")
utils::write.csv(data.frame(periode = "2026-01", kwh = 12, stringsAsFactors = FALSE), kwh_csv, row.names = FALSE)
chg_csv <- file.path(dir, "charges.csv")
utils::write.csv(data.frame(periode = "2026-01", montant = 4, stringsAsFactors = FALSE), chg_csv, row.names = FALSE)
drv_cfg <- list(
  sources = list(
    list(source_id = "kwh", file_role = "ops_other", source_name = "kWh", amount_scale = 1000),
    list(source_id = "fix", file_role = "ops_other", source_name = "Charges fixes", amount_scale = 1000)
  ),
  extra_files = list(
    list(source_id = "kwh", path = kwh_csv),
    list(source_id = "fix", path = chg_csv)
  ),
  paths = list(working_root_hint = dir)
)
kwh <- fpa_read_source_table(drv_cfg, drv_cfg$sources[[1]], list(working = dir, work = dir))
fix <- fpa_read_source_table(drv_cfg, drv_cfg$sources[[2]], list(working = dir, work = dir))
check("kWh stays 12 when a factor is set on that file",
  isTRUE(kwh$ok) && abs(as.numeric(kwh$data$kwh[[1]]) - 12) < 1e-6)
check("fixed charges use the factor of that file",
  isTRUE(fix$ok) && abs(as.numeric(fix$data$montant[[1]]) - 4000) < 1e-6)

par_csv <- file.path(dir, "parametres.csv")
utils::write.csv(
  data.frame(
    periode = c("2026-01", "2026-01", "2026-01"),
    parametre = c("dso", "charge.fixe.loyer", "taux.impot"),
    valeur = c("45", "2", "0.25"),
    stringsAsFactors = FALSE
  ),
  par_csv, row.names = FALSE
)
ass_cfg <- list(
  sources = list(list(source_id = "par", file_role = "assumptions", amount_scale = 1000)),
  paths = list(assumptions = par_csv, working_root_hint = dir)
)
ass <- fpa_read_assumptions(ass_cfg, list(working = dir, work = dir, input = dir, fixtures = dir))
rowv <- function(id) ass$data$valeur[ass$data$parametre == id][[1]]
check("DSO days are not scaled", isTRUE(ass$ok) && abs(rowv("dso") - 45) < 1e-6)
check("rent is scaled", isTRUE(ass$ok) && abs(rowv("charge.fixe.loyer") - 2000) < 1e-6)
check("the tax rate is not scaled", isTRUE(ass$ok) && abs(rowv("taux.impot") - 0.25) < 1e-6)

dec_csv <- file.path(dir, "decisions.csv")
utils::write.csv(
  data.frame(
    date = "2026-06-01", libelle = "Presse", montant = "3", type = "capex",
    interest_rate = "0.04", break_cost = "1",
    stringsAsFactors = FALSE
  ),
  dec_csv, row.names = FALSE
)
dec_cfg <- list(
  mechanisms = list(capex_schedule = TRUE),
  sources = list(list(source_id = "dec", file_role = "decisions", amount_scale = 1000)),
  paths = list(decisions = dec_csv, working_root_hint = dir)
)
dec <- fpa_read_decisions(dec_cfg, list(working = dir, work = dir, input = dir, fixtures = dir))
check("capex principal is scaled", isTRUE(dec$ok) && abs(dec$data$montant[[1]] - 3000) < 1e-6)
check("the interest rate is not scaled", abs(dec$data$interest_rate[[1]] - 0.04) < 1e-6)
check("a break cost in euros is scaled", abs(dec$data$break_cost[[1]] - 1000) < 1e-6)

clash <- fpa_scale_conflict_findings(list(sources = list(list(
  source_id = "pnl", file_role = "pnl_monthly", source_name = "Compte de resultat",
  amount_scale = 1000, source_unit = "MEUR"
))))
check("a unit and a factor that disagree warn once",
  nrow(clash) == 1L && identical(clash$code[[1]], "scale_unit_conflict"))

work <- file.path(dir, "work")
dir.create(file.path(work, "drivers"), recursive = TRUE)
paths <- list(work = work, working = dir)
cfg1 <- list(sources = list(list(source_id = "pnl", file_role = "pnl_monthly", amount_scale = 1)))
fpa_provenance_write(cfg1, paths, file.path(dir, "fpa-config.json"))
aligned <- file.path(work, "drivers", "aligned-series.csv")
lock <- file.path(work, "standing-lock.csv")
book <- file.path(work, "pnl-monthly.csv")
writeLines("serie,valeur\nkwh,12", aligned)
writeLines("periode,line_id,montant\n2026-11,REV,999", lock)
writeLines("periode,REV\n2026-12,999", book)
check("the same factor does not drop the books",
  !isTRUE(fpa_scale_prepare(cfg1, paths)) && file.exists(aligned) && file.exists(lock) && file.exists(book))
cfg2 <- list(sources = list(list(source_id = "pnl", file_role = "pnl_monthly", amount_scale = 1000)))
check("a changed factor is stale", isTRUE(fpa_scale_books_stale(cfg2, paths)))
dropped <- fpa_scale_prepare(cfg2, paths)
check("a changed factor drops the aligned series, the lock and the book",
  isTRUE(dropped) && !file.exists(aligned) && !file.exists(lock) && !file.exists(book))
fresh <- data.frame(periode = "2026-12", REV = NA_real_, stringsAsFactors = FALSE)
kept <- fpa_pnl_restore_stored_forecast(fresh, paths, character())
check("an open month does not refill from the dropped book",
  is.na(kept$REV[[1]]))
kwh_only <- list(sources = list(
  list(source_id = "pnl", file_role = "pnl_monthly", amount_scale = 1),
  list(source_id = "kwh", file_role = "ops_other", source_name = "kWh", amount_scale = 1000000)
))
check("a kWh factor is not part of the book hash",
  identical(fpa_amount_scale_hash(cfg1), fpa_amount_scale_hash(kwh_only)))

cat(sprintf("RESULT passed=%d failed=%d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
