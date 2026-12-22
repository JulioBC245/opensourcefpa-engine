# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# REV price, volume and mix name volumes.csv even when it is only in extra_files.
source("tests/helpers.R", encoding = "UTF-8")
root <- fpa_test_bootstrap()

book <- tempfile("fpa-var-src-")
dir.create(book)
vol <- file.path(book, "drivers", "volumes.csv")
dir.create(dirname(vol))
utils::write.csv(
  data.frame(
    periode = "2026-01", item = "groupe",
    quantite = 10, prix = 13, quantite_budget = 8, prix_budget = 12.5,
    stringsAsFactors = FALSE
  ),
  vol, row.names = FALSE
)
pnl <- file.path(book, "pnl-monthly-2026.csv")
bud <- file.path(book, "budget-2026.csv")
utils::write.csv(data.frame(periode = "2026-01", REV = 130), pnl, row.names = FALSE)
utils::write.csv(data.frame(periode = "2026-01", functional_label = "REV", montant = 100), bud, row.names = FALSE)

cfg <- list(
  mechanisms = list(qty_x_price = TRUE),
  paths = list(
    working_root_hint = book,
    pnl_monthly = pnl,
    budget = bud
  ),
  extra_files = list(list(path = vol))
)
paths <- fpa_paths(cfg)
price <- fpa_variance_source_files(cfg, paths, "price", "REV")
stopifnot("volumes.csv" %in% price$name)
stopifnot(identical(price$name[[1]], "volumes.csv"))
stopifnot(all(c("budget-2026.csv", "pnl-monthly-2026.csv") %in% price$name))

months <- fpa_variance_source_files(cfg, paths, "months", "REV")
stopifnot(identical(months$name[[1]], "pnl-monthly-2026.csv"))
stopifnot("budget-2026.csv" %in% months$name)
stopifnot("volumes.csv" %in% months$name)

unlink(book, recursive = TRUE)
message("PASS var sources")
