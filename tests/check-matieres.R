# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Copper matches the website calculator. The identity inputs are test data only.
# Run from the opensourcefpa-engine root: Rscript tests/check-matieres.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

id <- fpa_copper_compute(8000000, 40, 58, 25, 27, 5, 20, 10977.83)
id$d_price_pct <- 5
b_id <- fpa_banner("copper", id)
check("EBITDA effect is -25 469 and the month is -2 122", identical(id$dEbitda, -25469) && identical(id$dMonth, -2122))
check("margins display 8,00 and 7,68", identical(fpa_copper_pct_num(id$m1, 2), 8) && identical(fpa_copper_pct_num(id$m2, 2), 7.68))
check("the gap is -0,32 point and the shocked price is 11 527", identical(fpa_copper_point_text(id$m2 - id$m1, "fr"), "\u22120,32 point") && identical(id$shocked, 11527))
check("the headline keeps one template", identical(b_id$template, "copper_main") && grepl("25", b_id$headline, fixed = TRUE) && grepl("f\u00e9vrier", b_id$headline) == FALSE)

zero <- fpa_copper_compute(8000000, 40, 58, 25, 27, 0, 20, 10977.83)
b_zero <- fpa_banner("copper", zero)
check("a 0 % move leaves every effect at zero", identical(zero$dEbitda, 0) && identical(zero$dMonth, 0) && identical(zero$dCost, 0) && identical(zero$dRev, 0))
check("the 0 % note is an add-on on the same headline", identical(b_zero$template, b_id$template) && grepl("\u00c0 noter", b_zero$addon, fixed = TRUE) && grepl("Effet sur", b_zero$headline, fixed = TRUE))

full <- fpa_copper_compute(8000000, 40, 58, 25, 27, 5, 100, 10977.83)
check("full pass-through leaves EBITDA unchanged and still moves the margin", identical(full$dEbitda, 0) && is.finite(full$m2) && abs(full$m2 - full$m1) > 0.01)

down <- fpa_copper_compute(8000000, 40, 58, 25, 27, -5, 20, 10977.83)
check("a price fall raises EBITDA", isTRUE(down$dEbitda > 0))

over <- fpa_copper_compute(1000, 10, 5, 0, 0, 5, 20, 500)
check("copper above materials raises the warning", isTRUE(over$warn) && over$cu > over$mat)
under <- fpa_copper_compute(8000000, 40, 58, 25, 27, 5, 20, 10977.83)
check("the identity case does not warn", !isTRUE(under$warn))

check("the point word is plural from 2", grepl("points", fpa_copper_point_text(2.5, "fr"), fixed = TRUE) && grepl("pts", fpa_copper_point_text(-2.5, "en"), fixed = TRUE))
check("a small gap stays singular and uses the typographic minus", identical(fpa_copper_point_text(-0.32, "fr"), "\u22120,32 point") && identical(fpa_copper_point_text(-0.32, "en"), "\u22120.32 pt"))

mapped_empty <- fpa_copper_map(list())
check("an empty pack leaves the website defaults out", all(is.na(c(mapped_empty$ca, mapped_empty$tonnes, mapped_empty$price))) && !isTRUE(mapped_empty$ca == 8000000))

cfg <- fpa_ensure_fixtures()
built <- fpa_run(cfg, write = FALSE, stop_on_error = FALSE)
ex <- fpa_copper_map(built)
check("Exemple SAS turnover is the 2025 accounts", identical(fpa_copper_round_euro(ex$ca), 1305000) && identical(ex$year, "2025"))
check("Exemple SAS materials are 35 % and opex is payroll plus external costs", abs(ex$mat_pct - 35) < 0.02 && abs(fpa_copper_pct_num(ex$opex_pct, 2) - 34.48) < 0.001)
check("Exemple SAS has no tonnes and no price", all(is.na(c(ex$tonnes, ex$price))) && all(c("tonnes", "price") %in% ex$missing) && !isTRUE(ex$price == 10977.83))

tmp <- tempfile(fileext = ".csv")
check("a new materials file can be written", isTRUE(fpa_copper_csv_write(tmp, "2025", "copper", 12.5, 8000)))
got <- fpa_copper_csv_read(tmp, "copper")
check("the file reads the last copper row", identical(got$tonnes, 12.5) && identical(got$price, 8000) && identical(got$period, "2025"))
check("an update replaces that period", isTRUE(fpa_copper_csv_write(tmp, "2025", "copper", 14, 8100)) && identical(fpa_copper_csv_read(tmp, "copper")$tonnes, 14))
cloud <- fpa_raw_material_price("copper", "cloud")
check("the cloud source is a stub", identical(cloud$ok, FALSE) && identical(cloud$reason, "stub") && !is.finite(cloud$price))
manual <- fpa_raw_material_price("copper", "manual", manual_tonnes = 3, manual_price = 100)
check("manual entry returns the typed figures", isTRUE(manual$ok) && identical(manual$tonnes, 3) && identical(manual$price, 100))

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
