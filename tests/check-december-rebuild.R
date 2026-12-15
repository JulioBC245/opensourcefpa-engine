# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# The first open December has no closed December a year earlier, so the seasonal
# fill leaves it empty and the stored book used to stand in for it. The volume
# history gives that month a share of the year. Each empty line takes that share
# of its own year-to-date, and the stored book no longer overwrites it.
# Run from the opensourcefpa-engine root: Rscript tests/check-december-rebuild.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

vol <- data.frame(periode = character(), quantite = numeric(), prix = numeric(), stringsAsFactors = FALSE)
for (y in 2021:2025) {
  for (m in 1:12) {
    q <- if (m == 12L) 110 else 100
    vol <- rbind(vol, data.frame(periode = sprintf("%04d-%02d", y, m), quantite = q, prix = 1, stringsAsFactors = FALSE))
  }
}
# December is 110 against 1 100 of January to November: share 0.1.
check("the volume share of December is 0.1",
      isTRUE(all.equal(fpa_seasonal_volume_ratio(vol, "2026-12"), 0.1)))
check("a year inside the history is not used as its own base",
      isTRUE(all.equal(fpa_seasonal_volume_ratio(vol, "2025-12"), 0.1)))
check("January has no year-to-date share", is.na(fpa_seasonal_volume_ratio(vol, "2026-01")))
check("no volume history gives no share", is.na(fpa_seasonal_volume_ratio(vol[0, ], "2026-12")))

lines <- c("REV", "OTHER_OP_INC", "COGS", "PAYROLL", "OPEX_OTHER", "D_A", "FIN", "EXCEP", "TAX")
actual <- sprintf("2026-%02d", 1:11)
periods <- c(actual, "2026-12", sprintf("2027-%02d", 1:12))
pnl <- data.frame(periode = periods, stringsAsFactors = FALSE)
for (id in lines) pnl[[id]] <- 0
pnl$REV[seq_along(actual)] <- 80e6
pnl$COGS[seq_along(actual)] <- 50e6
for (m in 1:11) {
  src <- sprintf("2026-%02d", m)
  dst <- sprintf("2027-%02d", m)
  pnl$REV[pnl$periode == dst] <- pnl$REV[pnl$periode == src]
  pnl$COGS[pnl$periode == dst] <- pnl$COGS[pnl$periode == src]
}
pnl$D_A[pnl$periode == "2026-12"] <- 143571
pnl <- fpa_pnl_derive(pnl)

filled <- fpa_pnl_fill_seasonal_gap(pnl, vol, setdiff(periods, actual), actual)
dec <- filled[filled$periode == "2026-12", ]
check("December revenue is a tenth of the closed year-to-date",
      isTRUE(all.equal(dec$REV, 11 * 80e6 * 0.1)))
check("December purchases follow the same share of their own year-to-date",
      isTRUE(all.equal(dec$COGS, 11 * 50e6 * 0.1)))
check("a depreciation the calendar already wrote is left alone",
      isTRUE(all.equal(dec$D_A, 143571)))
check("closed months do not move",
      isTRUE(all.equal(filled$REV[filled$periode %in% actual], rep(80e6, 11))))
next_dec <- filled[filled$periode == "2027-12", ]
check("the next December uses the same share of its own year",
      isTRUE(all.equal(unname(next_dec$REV), unname(dec$REV))))

work <- file.path(tempdir(), "dec-rebuild-work")
dir.create(work, recursive = TRUE, showWarnings = FALSE)
disk <- filled
disk$REV[disk$periode == "2026-12"] <- 99.8e6
disk$COGS[disk$periode == "2026-12"] <- 65.5e6
utils::write.csv(disk, file.path(work, "pnl-monthly.csv"), row.names = FALSE)
kept <- fpa_pnl_restore_stored_forecast(filled, list(work = work), actual)
check("the stored book does not replace a December the rules already built",
      isTRUE(all.equal(kept$REV[kept$periode == "2026-12"], dec$REV)) &&
        isTRUE(all.equal(kept$COGS[kept$periode == "2026-12"], dec$COGS)))

plan <- vol[substr(vol$periode, 1, 4) >= "2024", , drop = FALSE]
dir.create(file.path(work, "hist"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(work, "plan"), recursive = TRUE, showWarnings = FALSE)
utils::write.csv(vol, file.path(work, "hist", "volumes.csv"), row.names = FALSE)
utils::write.csv(plan, file.path(work, "plan", "volumes.csv"), row.names = FALSE)
picked <- fpa_volumes_season_table(list(extra_files = list(
  list(path = file.path(work, "plan", "volumes.csv")),
  list(path = file.path(work, "hist", "volumes.csv"))
)))
check("the longer history is kept, not the shorter plan",
      isTRUE(all.equal(nrow(picked), nrow(vol))))

bare <- fpa_pnl_fill_seasonal_gap(pnl, vol[0, ], setdiff(periods, actual), actual)
check("without a volume history the month stays empty for the stored book",
      abs(bare$REV[bare$periode == "2026-12"]) < 1)

cat(sprintf("\n%d pass, %d fail\n", pass, fail))
if (fail) quit(status = 1L)
