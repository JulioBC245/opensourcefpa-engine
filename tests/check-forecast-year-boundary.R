# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# The first open December has no closed month a year earlier and comes from the stored book.
# The next December repeats it, like every other month of that year, and never takes an
# older stored value. Run from the engine root: Rscript tests/check-forecast-year-boundary.R
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

lines <- c("REV", "OTHER_OP_INC", "COGS", "PAYROLL", "OPEX_OTHER", "D_A", "FIN", "EXCEP", "TAX")
actual <- sprintf("2026-%02d", 1:11)
periods <- c(actual, "2026-12", sprintf("2027-%02d", 1:12), sprintf("2028-%02d", 1:2))
pnl <- data.frame(periode = periods, stringsAsFactors = FALSE)
for (id in lines) pnl[[id]] <- 0
rev26 <- c(73, 72, 83, 76, 80, 87, 64, 68, 91, 90, 88) * 1e6
pnl$REV[seq_along(actual)] <- rev26
pnl$COGS[seq_along(actual)] <- rev26 * 0.66
pnl <- fpa_pnl_derive(pnl)
open <- setdiff(periods, actual)

filled <- fpa_pnl_apply_seasonal_level(pnl, NULL, open, actual, setdiff(lines, "TAX"))
check("the first open December stays empty after the seasonal fill",
      abs(filled$REV[filled$periode == "2026-12"]) < 1)
check("January to November of the next year repeat the closed months",
      isTRUE(all.equal(filled$REV[filled$periode %in% sprintf("2027-%02d", 1:11)], rev26)))

work <- file.path(tempdir(), "fc-boundary-work")
dir.create(work, recursive = TRUE, showWarnings = FALSE)
disk <- filled
disk$REV[disk$periode == "2026-12"] <- 99.8e6
disk$COGS[disk$periode == "2026-12"] <- 65.5e6
disk$REV[disk$periode == "2027-12"] <- 133.7e6
disk$COGS[disk$periode == "2027-12"] <- 87.8e6
utils::write.csv(disk, file.path(work, "pnl-monthly.csv"), row.names = FALSE)

out <- fpa_pnl_restore_stored_forecast(filled, list(work = work), actual)
dec26 <- out[out$periode == "2026-12", ]
dec27 <- out[out$periode == "2027-12", ]
check("the first open December still comes from the stored book", isTRUE(all.equal(dec26$REV, 99.8e6)))
check("the next December repeats the first one, not the older stored 133,7 M",
      isTRUE(all.equal(dec27$REV, 99.8e6)) && isTRUE(all.equal(dec27$COGS, 65.5e6)))
check("the months around it do not move",
      isTRUE(all.equal(out$REV[out$periode == "2027-11"], 88e6)) && isTRUE(all.equal(out$REV[out$periode == "2028-01"], 73e6)))
check("closed months are untouched", isTRUE(all.equal(out$REV[out$periode %in% actual], rev26)))
check("derived lines follow the copied month", isTRUE(all.equal(dec27$GP, dec26$GP)))

plain <- fpa_pnl_restore_stored_forecast(filled, list(work = file.path(tempdir(), "no-such-work")), actual)
check("without a stored book nothing is invented", abs(plain$REV[plain$periode == "2027-12"]) < 1)

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
