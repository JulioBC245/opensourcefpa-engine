# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Closed-month price x volume against the statement. Open months are not continued.
# Run from the opensourcefpa-engine root: Rscript tests/check-revenue-tie.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

df <- data.frame(
  periode = c("2026-09", "2026-10", "2026-11"),
  quantite = c(130, 260, 999),
  prix = c(12, 12, 15),
  capacite = c(40, 40, 40),
  taux_utilisation = c(0.5, 0.5, 0.5),
  tarif = c(10, 10, 10),
  stringsAsFactors = FALSE
)
config <- list(mechanisms = list(qty_x_price = TRUE, capacity_x_util_x_rate = TRUE))
parts <- fpa_volumes_mechanisms(df, config)
check("qty x price is 260 x 12", abs(parts$qty_x_price[["2026-10"]] - 3120) < 1e-6)
check("capacity stays a separate product", abs(parts$capacity_x_util_x_rate[["2026-10"]] - 200) < 1e-6)

actual <- c("2026-09" = 1560, "2026-10" = 3120, "2026-11" = 1)
tie <- fpa_volumes_tie(parts, actual, c("2026-09", "2026-10"))
check("the statement picks price x volume", identical(tie$id, "qty_x_price"))
check("the tie is inside 2 percent", isTRUE(!tie$loose))

far <- c("2026-09" = 1400, "2026-10" = 2800)
loose <- fpa_volumes_tie(parts, far, c("2026-09", "2026-10"))
check("a wide gap is marked loose", isTRUE(loose$loose))
check("the closer product still wins", identical(loose$id, "qty_x_price"))

mapped <- data.frame(
  period_end = as.Date(c("2026-09-30", "2026-10-31", "2026-10-31")),
  functional_label = c("REV", "REV", "COGS"),
  montant = c(1560, 3120, 99),
  stringsAsFactors = FALSE
)
line <- fpa_mapped_line_by_month(mapped, "REV", c("2026-09", "2026-10", "2026-11"))
check("September revenue is the mapped row", abs(line[["2026-09"]] - 1560) < 1e-6)
check("October revenue ignores the cost row", abs(line[["2026-10"]] - 3120) < 1e-6)
check("a month with no row stays missing", is.na(line[["2026-11"]]))

dir <- tempfile("tie")
dir.create(dir)
vol_path <- file.path(dir, "volumes.csv")
writeLines("periode", vol_path)
cfg <- list(
  mechanisms = config$mechanisms,
  sources = list(list(file_role = "ops_other", source_id = "src-vol", source_name = "Volumes")),
  extra_files = list(list(source_id = "src-vol", path = vol_path))
)
ident <- fpa_revenue_identity_diagnose(df, actual, c("2026-09", "2026-10"), cfg, list(), vol_path)
check("the diagnosis names price x volume", identical(ident$chosen, "qty_x_price"))
check("open months are not continued", identical(ident$basis, "none"))
check("closed revenue is September plus October", abs(ident$pnl_revenue - 4680) < 1e-6)
check("price x volume matches that revenue", abs(ident$qty_revenue - 4680) < 1e-6)
check("capacity is not added into the tie", abs(ident$capacity_revenue - 400) < 1e-6)
files <- fpa_revenue_identity_files(ident$files)
check("the volume file is a card", nrow(files) == 1 && identical(files$source_id[[1]], "src-vol"))
check("continuation is not loaded", !exists("fpa_volumes_continue_qty", inherits = TRUE))

built <- fpa_revenue_identity_build(
  list(ok = TRUE, data = df, path = vol_path),
  mapped, c("2026-09", "2026-10"), cfg, list()
)
check("a build uses the mapped statement", identical(built$chosen, "qty_x_price"))
check("a build does not continue", identical(built$basis, "none"))

work <- file.path(dir, "work")
reports <- file.path(dir, "reports")
dir.create(work)
dir.create(reports)
fpa_write_outputs(list(revenue_identity = built), list(work = work, reports = reports))
got <- jsonlite::read_json(file.path(work, "revenue-identity.json"), simplifyVector = TRUE)
check("the record is written", identical(as.character(got$chosen), "qty_x_price"))
check("the record basis stays none", identical(as.character(got$basis), "none"))

fact <- fpa_screen("tie_fact", "octobre 2026", "4 680")
check("the fact names the statement and price x volume", grepl("prix", fact, fixed = TRUE) && grepl("4 680", fact, fixed = TRUE))
check("the kicker is the source line", identical(fpa_screen("tie_kicker"), "D'o\u00f9 viennent les montants"))

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
if (fail) quit(status = 1)
