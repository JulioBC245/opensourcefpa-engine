# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Audit fixes stay in force: goal seek, sign, depreciation, tax, sheet choice,
# and the MyFactory example figures from the 4 December books.
# Run from the opensourcefpa-engine root: Rscript tests/check-audit-regress.R
pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
near <- function(a, b, tol = 1) {
  is.finite(a) && is.finite(b) && abs(a - b) <= tol
}

root <- "C:/demo/OpenSourceFPA/MyFactory"
pnl_path <- file.path(root, "_FPA", "work", "pnl-monthly.csv")
cash_path <- file.path(root, "_FPA", "work", "cash-bridge-monthly.csv")
if (!file.exists(pnl_path) || !file.exists(cash_path)) {
  cat("SKIP MyFactory figures, books not on this machine\n")
} else {
  pnl <- utils::read.csv(pnl_path, stringsAsFactors = FALSE)
  cash <- utils::read.csv(cash_path, stringsAsFactors = FALSE)
  rowp <- function(p) pnl[pnl$periode == p, , drop = FALSE]
  rowc <- function(p) cash[cash$periode == p, , drop = FALSE]
  jan <- rowp("2026-01")
  nov <- rowp("2026-11")
  dec <- rowp("2026-12")
  y2026 <- pnl[substr(pnl$periode, 1, 4) == "2026", , drop = FALSE]
  check("January net result stays 147038", near(jan$NI, 147038))
  check("January financial result stays 331431", near(jan$FIN, 331431))
  check("January tax stays 39086", near(jan$TAX, 39086))
  check("January operating result stays 517555", near(jan$OI, 517555))
  check("November depreciation stays 2614602", near(nov$D_A, 2614602))
  check("November financial result stays 398101", near(nov$FIN, 398101))
  check("November tax stays 1930355", near(nov$TAX, 1930355))
  check("November net result stays 7261812", near(nov$NI, 7261812))
  check("December depreciation stays 2614602", near(dec$D_A, 2614602))
  check("December financial result stays 398101", near(dec$FIN, 398101))
  check("December tax stays 2341542", near(dec$TAX, 2341542))
  check("December net result stays 8808657", near(dec$NI, 8808657))
  check("2026 revenue stays 982748701", near(sum(y2026$REV), 982748701, 1))
  check("2026 operating result stays 54277669", near(sum(y2026$OI), 54277669, 1))
  check("January opening release is about 239 the other way", near(rowc("2026-01")$wc_opening_release, -239, 1))
  check("July working capital stays about -4329072", near(rowc("2026-07")$wc_impact, -4329072, 1))
  check("September working capital stays about -4328652", near(rowc("2026-09")$wc_impact, -4328652, 1))
  check("December cash stays 133019249", near(rowc("2026-12")$cash_close, 133019249, 1))
}

bin <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
scripts <- c(
  "tests/check-objectif.R",
  "tests/check-pnl-sign.R",
  "tests/check-da-runrate.R",
  "tests/check-tax-rate.R",
  "tests/check-sheet-choice.R"
)
for (script in scripts) {
  status <- system2(bin, c("--vanilla", script))
  check(paste("child", basename(script)), identical(as.integer(status), 0L))
}

cat("RESULT", pass, "passed", fail, "failed\n")
if (fail) quit(status = 1)
