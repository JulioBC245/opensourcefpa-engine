# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Contract reader: OTHER_LIAB is a flat funding stock, and roles beat the name guess.
root <- Sys.getenv("FPA_LOCAL_DIR", ".")
options(fpa.lang = "fr")
source(file.path(root, "R", "fpa-config.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-lines.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-bs.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-chart-expert.R"), encoding = "UTF-8")

fail <- 0L
ncheck <- 0L
say <- function(ok, msg) {
  ncheck <<- ncheck + 1L
  if (!ok) fail <<- fail + 1L
  cat(if (ok) "ok   " else "FAIL ", msg, "\n", sep = "")
}

say(identical(length(FPA_LINE_CATALOG$id), length(FPA_LINE_CATALOG$fr)), "catalog columns stay the same length")
say("OTHER_LIAB" %in% fpa_bs_input_ids(), "OTHER_LIAB is a balance-sheet id")
say(isTRUE(fpa_bs_is_liability("OTHER_LIAB")) && isTRUE(fpa_bs_is_liability("OTHER_CL")), "both liability ids stay on the funding side")
say("OTHER_LIAB" %in% fpa_bs_side_ids()$claim, "the compare order lists OTHER_LIAB with the claims")

periods <- c("2026-01", "2026-02")
named <- function(v) setNames(v, periods)
pnl <- data.frame(periode = periods, NI = c(10, 10), D_A = c(1, 1), stringsAsFactors = FALSE)
wc <- list(AR = named(c(5, 5)), INV = named(c(4, 4)), AP = named(c(3, 3)))
cash <- data.frame(cash_close = c(20, 21), stringsAsFactors = FALSE)
capex <- named(c(0, 0))
debt <- list(draw = named(c(0, 0)), repay = named(c(0, 0)), break_cost = named(c(0, 0)))
opening <- c(EQUITY = 100, PPE = 80, ST_DEBT = 0, LT_DEBT = 0, OTHER_CA = 0, OTHER_CL = 2)
bs0 <- fpa_build_bs(pnl, wc, cash, capex, debt, opening)
say(all(abs(bs0$OTHER_LIAB) < 0.5), "a config without OTHER_LIAB keeps that stock at zero")
gap0 <- fpa_assert_identity(bs0)$gaps
bare <- bs0
bare$OTHER_LIAB <- NULL
say(isTRUE(all.equal(fpa_assert_identity(bare)$gaps, gap0)), "an older sheet without the column keeps the same identity gap")

opening[["OTHER_LIAB"]] <- 5000
bs1 <- fpa_build_bs(pnl, wc, cash, capex, debt, opening)
say(all(abs(bs1$OTHER_LIAB - 5000) < 0.5), "an opening OTHER_LIAB stays flat in every month")
say(isTRUE(all.equal(bs1$CASH, bs0$CASH)) && isTRUE(all.equal(bs1$OTHER_CL, bs0$OTHER_CL)), "the flat stock does not move cash or the payroll accrual")
gap1 <- fpa_assert_identity(bs1)$gaps
say(isTRUE(all.equal(gap1, gap0 - 5000)), "the funding identity includes the flat stock")

both <- data.frame(
  periode = c("2026-01", "2026-02"),
  nuitees_vendues = c(10, 11),
  quantite = c(20, 21),
  tarif = c(3, 3),
  prix = c(4, 4),
  stringsAsFactors = FALSE
)
guess <- fpa_chart_volume_cols(both)
say(identical(guess$q, "nuitees_vendues") && identical(guess$p, "tarif"), "without roles the name guess still prefers nights and tariff")

dir <- tempfile("fpa-roles-")
dir.create(dir)
vol_path <- file.path(dir, "volumes.csv")
hist_path <- file.path(dir, "history.csv")
write.csv(data.frame(
  periode = c("2026-01", "2026-02"),
  nuitees_vendues = c(10, 11),
  quantite = c(871500, 880000),
  stringsAsFactors = FALSE
), vol_path, row.names = FALSE)
write.csv(data.frame(
  periode = c("2026-01", "2025-12"),
  prix = c(118, 115),
  stringsAsFactors = FALSE
), hist_path, row.names = FALSE)
cfg <- list(
  roles = list(
    volume = list(source_id = "src-vol", file = vol_path, column = "quantite", unit = "u"),
    price = list(source_id = "src-px", file = hist_path, column = "prix", unit = "EUR"),
    volume_history = list(list(source_id = "src-hist", file = hist_path, column = "prix"))
  )
)
role_frame <- fpa_chart_volumes_from_roles(cfg)
role_cols <- fpa_chart_volume_cols(role_frame)
say(!is.null(role_cols) && identical(role_cols$q, "quantite") && identical(role_cols$p, "prix"), "roles pick quantite and prix even when nights are in the file")
jan <- role_frame[role_frame$periode == "2026-01", , drop = FALSE]
say(isTRUE(all.equal(as.numeric(jan$quantite), 871500)) && isTRUE(all.equal(as.numeric(jan$prix), 118)), "the price on the history file fills the volume month")
say(is.null(fpa_chart_volumes_from_roles(list())), "a config without roles leaves the reader to the name guess")
one_role <- cfg
one_role$roles$price <- NULL
say(is.null(fpa_chart_volumes_from_roles(one_role)), "one role alone does not build a volume frame")
missing <- cfg
missing$roles$volume$file <- file.path(dir, "missing-volumes.csv")
missing$roles$price$file <- file.path(dir, "missing-prices.csv")
missing$roles$volume_history <- NULL
say(is.null(fpa_chart_volumes_from_roles(missing)), "roles whose files cannot be read return nothing")

exprs <- parse(file.path(root, "app.R"), encoding = "UTF-8")
for (e in exprs) {
  if (!is.call(e) || !identical(as.character(e[[1]]), "<-") || !is.name(e[[2]])) next
  if (!identical(as.character(e[[2]]), "fpa_shiny_chart_volumes")) next
  eval(e, globalenv())
}
guess_frame <- data.frame(
  periode = c("2026-01", "2026-02"),
  nuitees_vendues = c(10, 11),
  tarif = c(3, 3),
  stringsAsFactors = FALSE
)
fpa_shiny_volumes <- function(config, paths) guess_frame
only_volume <- fpa_shiny_chart_volumes(one_role, list())
only_cols <- fpa_chart_volume_cols(only_volume)
say(!is.null(only_cols) && identical(only_cols$q, "nuitees_vendues") && identical(only_cols$p, "tarif"), "one role falls through to the name guess")
unread <- fpa_shiny_chart_volumes(missing, list())
unread_cols <- fpa_chart_volume_cols(unread)
say(!is.null(unread_cols) && identical(unread_cols$q, "nuitees_vendues"), "unreadable role files fall through to the name guess")
kept <- fpa_shiny_chart_volumes(cfg, list())
kept_cols <- fpa_chart_volume_cols(kept)
say(!is.null(kept_cols) && identical(kept_cols$q, "quantite") && identical(kept_cols$p, "prix"), "readable roles still win over the name guess")

cat(sprintf("\n%d passed, %d failed\n", ncheck - fail, fail))
if (fail > 0) quit(status = 1)
