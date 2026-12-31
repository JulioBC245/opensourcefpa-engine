# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Volume-price chart reads quantite and tarif, and says why a point is missing.
root <- Sys.getenv("FPA_LOCAL_DIR", ".")
source(file.path(root, "tests", "helpers.R"), encoding = "UTF-8")
options(fpa.lang = "fr")
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-chart-expert.R"), encoding = "UTF-8")

fail <- 0L
ncheck <- 0L
say <- function(ok, msg) {
  ncheck <<- ncheck + 1L
  if (!ok) fail <<- fail + 1L
  cat(if (ok) "ok   " else "FAIL ", msg, "\n", sep = "")
}

pnl <- data.frame(
  periode = c("2026-01", "2026-02", "2026-03", "2026-04"),
  REV = c(100, 110, 120, 130),
  OI = c(10, 12, 11, 14),
  stringsAsFactors = FALSE
)
status <- data.frame(
  periode = c("2026-01", "2026-02"),
  status = c("actual", "actual"),
  stringsAsFactors = FALSE
)
qty <- data.frame(
  periode = c("2026-01", "2026-02", "2026-03", "2026-04"),
  quantite = c(10, 12, 14, 16),
  tarif = c(5, 6, 7, 8),
  stringsAsFactors = FALSE
)
pts <- fpa_chart_be_points(pnl, status, qty)
say(!is.null(pts) && length(pts$per) == 4L, "quantite and tarif become four month points")
say(identical(pts$volume_col, "quantite") && identical(pts$price_col, "tarif"), "the factory columns are the ones plotted")
say(abs(pts$n0 - 11) < 1e-9 && abs(pts$r0 - 5.5) < 1e-9, "the average uses the closed months only")

nights <- qty
nights$nuitees_vendues <- c(40, 50, 0, 0)
nights$quantite <- c(0, 0, 0, 0)
hotel <- fpa_chart_be_points(pnl, status, nights)
say(!is.null(hotel) && identical(hotel$volume_col, "nuitees_vendues"), "nights still win when both volume columns exist")

bound <- fpa_chart_bind_volumes(list(
  data.frame(periode = "2026-01", quantite = 10, tarif = 5, stringsAsFactors = FALSE),
  data.frame(periode = c("2026-01", "2026-11"), quantite = c(99, 20), tarif = c(1, 9), stringsAsFactors = FALSE)
))
say(identical(bound$periode, c("2026-01", "2026-11")), "a later file adds the months the first file lacks")
say(identical(bound$quantite, c(10, 20)), "the first file keeps a shared month")

bare <- data.frame(periode = "2026-01", effectif = 3, stringsAsFactors = FALSE)
say(is.null(fpa_chart_be_points(pnl, status, bare)), "a file with neither quantity nor rate draws no point")
gap <- fpa_chart_be_gap(pnl, status, bare)
say(is.character(gap) && grepl("quantit", gap, ignore.case = TRUE), "the missing columns are named in French")
say(is.character(gap) && !grepl("tarif", gap, ignore.case = TRUE), "the missing-columns sentence does not say tarif")
say(!grepl("tarif", paste(fpa_screen("chart_be_gap_cols"), fpa_txt("chart_be_gap_cols")), ignore.case = TRUE), "chart_be_gap_cols contains no tarif")
late <- data.frame(periode = "2025-01", quantite = 10, tarif = 5, stringsAsFactors = FALSE)
gap2 <- fpa_chart_be_gap(pnl, status, late)
say(is.character(gap2) && grepl("mois clos", gap2), "a series off the closed months says why")

four <- pnl
four$OI <- c(10, 12, 11, 14)
st4 <- data.frame(periode = four$periode, status = "actual", stringsAsFactors = FALSE)
math <- fpa_chart_math_be(four, st4, qty)
g <- paste(math$gloss("2026-01"), collapse = " ")
say(grepl("quantit", g) && !grepl("nuit", g) && !grepl("tarif", g, ignore.case = TRUE), "a quantity file is not labelled as nights or tariff")
d <- paste(math$defs, collapse = " ")
say(grepl("quantit", d) && !grepl("nuit", d) && !grepl("tarif", d, ignore.case = TRUE), "the volume definition names quantity")
hotel_math <- fpa_chart_math_be(four, st4, data.frame(
  periode = four$periode, nuitees_vendues = c(40, 50, 45, 48), tarif = c(5, 6, 7, 8),
  stringsAsFactors = FALSE
))
hg <- paste(hotel_math$gloss("2026-01"), collapse = " ")
say(grepl("nuit", hg), "a nights file keeps the nights wording")
say(identical(fpa_chart_month_mode(12), "markers") && identical(fpa_chart_month_mode(4), "markers") && identical(fpa_chart_month_mode(1), "markers"), "month names stay off the cube")
say(identical(fpa_chart_tick_idx(12, FALSE), c(1L, 3L, 5L, 7L, 9L, 11L, 12L)), "a wide year keeps every other month and the last")
say(identical(fpa_chart_tick_idx(12, TRUE), c(1L, 4L, 7L, 10L, 12L)), "a narrow year keeps a wider step")
say(identical(as.integer(fpa_chart_tick_idx(4, TRUE)), 1:4), "four months stay labelled")
css <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
say(grepl("fpa-chartx-cluster \\{ display:flex; flex-wrap:wrap;", css), "the month chips wrap inside the column")
chart <- paste(readLines("R/fpa-chart-expert.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
say(grepl("showscale = !isTRUE\\(narrow\\)", chart), "the colour bar hides when the column is narrow")
say(grepl("querySelector\\('.fpa-chartx'\\)", css) && !grepl("window.innerWidth<560", css), "the chart reads its own column, not the window")
say(grepl("plot.style.setProperty\\('height'", css) && grepl("tab-pane:has\\(\\.fpa-chartx\\)", css), "the cube height follows the column and the tab is not crushed")
say(grepl("DOMContentLoaded", css) && grepl("window.addEventListener\\('load',boot\\)", css), "the column measure starts after the chart is on the page")
say(grepl("setTimeout\\(boot,50\\)", css) && grepl("ResizeObserver", css) && grepl("e.detail", css), "the column is measured after it exists")
say(grepl("fpa_chart_plot_terrain(pnl, status, spin, narrow, moves = moves)", chart, fixed = TRUE) && grepl("fpa_chart_tick_idx", chart, fixed = TRUE), "relief and skyline thin month ticks from the column width")
say(grepl("yax$showticklabels <- FALSE", chart, fixed = TRUE), "skyline hides the line names on a narrow column")
say(grepl('xax$tickmode <- "array"', chart, fixed = TRUE) && grepl("fpa_chart_tick_idx(length(present), narrow)", chart, fixed = TRUE), "the scenario cloud names its months")
say(grepl("chart_expert_decide", css, fixed = TRUE) && !grepl("Pilotage · essai", css, fixed = TRUE), "a decision sentence sits above the chart")
copy <- paste(readLines("R/fpa-copy.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
say(grepl("chart_decide_cloud", copy, fixed = TRUE) && !grepl("autre hôtel", copy, fixed = TRUE) && grepl("les stocks et les immobilisations", copy, fixed = TRUE), "the decision sentences name the chart, and the skyline names stocks")
cloud_sc <- data.frame(
  case = rep(c("low", "base", "high"), each = 2),
  periode = rep(c("2026-01", "2026-02"), 3),
  REV = c(100, 80, 100, 100, 100, 140),
  OI = c(10, 5, 10, 10, 10, 20),
  cash_close = c(50, 40, 50, 50, 50, 70),
  stringsAsFactors = FALSE
)
say(identical(fpa_chart_cloud_open(cloud_sc), "2026-02"), "the cloud reading opens where the paths first differ")
cloud_math <- fpa_chart_math("cloud", NULL, NULL, NULL, cloud_sc, NULL)
say(identical(cloud_math$picked, "2026-02"), "an empty choice uses that month")
say(grepl("80", paste(cloud_math$eqs, collapse = " ")) && grepl("140", paste(cloud_math$eqs, collapse = " ")), "the cards show the split month, not the shared one")
say(identical(fpa_chart_math("cloud", NULL, NULL, NULL, cloud_sc, "2026-01")$picked, "2026-01"), "a chosen month stays put")
say(grepl("un seul chemin", copy, fixed = TRUE), "the cloud says the closed months are one path")
say(grepl("Marge d'exploitation", paste(cloud_math$eqs, collapse = " "), fixed = TRUE) && !grepl("Marge nette", paste(cloud_math$eqs, collapse = " "), fixed = TRUE), "the cloud cards name the operating margin")
say(grepl("chart_def_om", paste(cloud_math$defs, collapse = "\n"), fixed = TRUE) || grepl("résultat d'exploitation divisé", paste(cloud_math$defs, collapse = " "), fixed = TRUE), "the cloud gloss is operating income over revenue")
tip <- fpa_screen("chart_tip_cloud", "Prudent", "2026-01", "+0,7 %", "73 206 000", "111 434 104", "0,0 %", "0")
say(grepl("trésorerie 0 EUR", tip, fixed = TRUE) && !grepl("EUR EUR", tip, fixed = TRUE) && !grepl('fpa_chart_signed(cash[[i]] - b$cash_close[[1]]), " EUR"', chart, fixed = TRUE), "a zero cash gap prints one EUR")
say(grepl("chart_ax_margin", chart, fixed = TRUE), "DuPont keeps the net margin name")
say(!grepl('fpa_chart_text(p, 0.7, 2.5, 0, fpa_screen("chart_sky_assets")', chart, fixed = TRUE) && !grepl('fpa_chart_text(p, 0.7, 7, 0, fpa_screen("chart_sky_funding")', chart, fixed = TRUE), "skyline leaves Actif and Passif to the legend")
cube_pnl <- data.frame(
  periode = c("2026-01", "2026-02", "2026-03"),
  REV = c(73206000, 70000000, 71000000),
  COGS = c(40000000, 38000000, 39000000),
  PAYROLL = c(0, 0, 0),
  OPEX_OTHER = c(10000000, 10000000, 10000000),
  OI = c(517555, 1, 1),
  stringsAsFactors = FALSE
)
cube_bs <- data.frame(
  periode = c("2026-01", "2026-02", "2026-03"),
  AR = c(163011106, 160000000, 161000000),
  INV = c(176451064, 170000000, 171000000),
  AP = c(127839931, 120000000, 121000000),
  stringsAsFactors = FALSE
)
cube_math <- fpa_chart_math("cube", cube_pnl, cube_bs, NULL, NULL, "2026-01")
cube_gloss <- paste(cube_math$gloss, collapse = " ")
say(grepl("31 jours dans le mois · 69,0 jours clients", cube_gloss, fixed = TRUE) && grepl("jours de stock", cube_gloss, fixed = TRUE) && grepl("jours fournisseurs", cube_gloss, fixed = TRUE) && !grepl("jours jours", cube_gloss, fixed = TRUE), "the day gloss prints jours once")
cube_plot <- fpa_chart_plot_cube(cube_pnl, cube_bs, NULL, FALSE, FALSE)
cube_built <- plotly::plotly_build(cube_plot)
cube_text <- paste(unlist(lapply(cube_built$x$data, function(tr) tr$text)), collapse = "\n")
say(grepl("211 622 239 EUR de trésorerie", cube_text, fixed = TRUE) && !grepl("chiffre d'affaires sont pris", cube_text, fixed = TRUE), "January cash in the cycle is receivables plus stock minus payables")
say(!grepl("ccc / 30 * rev", chart, fixed = TRUE), "the cube no longer scales the cycle by revenue")
land_pnl <- data.frame(
  periode = c("2026-01", "2026-02"),
  REV = c(100, 120), GP = c(40, 50), EBITDA = c(20, 25), OI = c(10, 12), NI = c(8, 9),
  stringsAsFactors = FALSE
)
land_bits <- unlist(lapply(plotly::plotly_build(fpa_chart_plot_terrain(land_pnl, NULL, FALSE, FALSE))$x$data, function(tr) tr$text))
land_bits <- land_bits[!is.na(land_bits) & nzchar(land_bits)]
land_jan <- land_bits[grepl("2026-01 ·", land_bits, fixed = TRUE)]
land_feb <- land_bits[grepl("2026-02 ·", land_bits, fixed = TRUE)]
say(length(land_jan) > 0 && !any(grepl("Face à", land_jan, fixed = TRUE)) && !any(grepl("Premier mois", land_jan, fixed = TRUE)) && !any(grepl("EUR EUR", land_jan, fixed = TRUE)), "relief drops the gap on the first month")
say(length(land_feb) > 0 && any(grepl("Face à 2026-01", land_feb, fixed = TRUE)) && !any(grepl("EUR EUR", land_feb, fixed = TRUE)), "relief keeps one euro gap from the second month")
sky_bs <- data.frame(
  periode = c("2026-01", "2026-02"),
  CASH = c(10, 12), AR = c(20, 21), INV = c(15, 16), PPE = c(40, 40),
  AP = c(8, 9), ST_DEBT = c(1, 1), LT_DEBT = c(5, 5), EQUITY = c(70, 74),
  stringsAsFactors = FALSE
)
sky_bits <- unlist(lapply(plotly::plotly_build(fpa_chart_plot_sky(sky_bs, NULL, FALSE, NULL, FALSE))$x$data, function(tr) tr$text))
sky_bits <- sky_bits[!is.na(sky_bits) & nzchar(sky_bits)]
sky_jan <- sky_bits[grepl("2026-01 ·", sky_bits, fixed = TRUE)]
sky_feb <- sky_bits[grepl("2026-02 ·", sky_bits, fixed = TRUE)]
say(length(sky_jan) > 0 && !any(grepl("Face à", sky_jan, fixed = TRUE)) && !any(grepl("Premier mois", sky_jan, fixed = TRUE)) && !any(grepl("EUR EUR", sky_jan, fixed = TRUE)), "skyline drops the gap on the first month")
say(length(sky_feb) > 0 && any(grepl("Face à 2026-01", sky_feb, fixed = TRUE)) && !any(grepl("EUR EUR", sky_feb, fixed = TRUE)), "skyline keeps one euro gap from the second month")

jan_roe <- 147038 / 314644038
say(identical(fpa_chart_pct(jan_roe, signed = FALSE), "0,0 %"), "one decimal still rounds January's return to zero")
kept <- fpa_chart_pct_keep(jan_roe, signed = FALSE)
say(identical(kept, "0,05 %"), "January 147 038 / 314 644 038 prints 0,05 %")
say(grepl("fois", fpa_chart_times(0.08), fixed = TRUE) && !grepl("%", fpa_chart_times(0.08), fixed = TRUE), "turnover is in times")
dup_pnl <- data.frame(
  periode = c("2026-01", "2026-02", "2026-03"),
  REV = c(73206000, 72459000, 80000000),
  NI = c(147038, -364895, 500000),
  stringsAsFactors = FALSE
)
dup_bs <- data.frame(
  periode = dup_pnl$periode,
  CASH = c(111434104, 169974178, 160000000),
  AR = c(179472774, 196674429, 190000000),
  INV = c(190447154, 211269733, 200000000),
  PPE = c(159805111, 157291222, 155000000),
  OTHER_CA = c(18043000, 18043000, 18043000),
  EQUITY = c(314644038, 314279143, 314000000),
  stringsAsFactors = FALSE
)
dup_math <- fpa_chart_math_dupont(dup_pnl, dup_bs, NULL)
dup_eq <- paste(dup_math$eq("2026-01"), collapse = " ")
dup_def <- paste(dup_math$defs, collapse = " ")
say(grepl("Marge nette", dup_eq, fixed = TRUE) && grepl("0,05 %", dup_eq, fixed = TRUE) && !grepl("0,0 %", dup_eq, fixed = TRUE), "the DuPont card keeps net margin and does not zero the return")
say(grepl("fois", dup_eq, fixed = TRUE) && grepl("du mois", dup_def, fixed = TRUE), "rotation and the return are named as the month")
dup_built <- plotly::plotly_build(fpa_chart_plot_dupont(dup_pnl, dup_bs, NULL, FALSE, FALSE, grain = "month"))
dup_text <- paste(unlist(lapply(dup_built$x$data, function(tr) tr$text)), collapse = "\n")
dup_jan <- dup_text[1]
say(grepl("janv. 2026", dup_text, fixed = TRUE) && grepl("0,05 %", dup_text, fixed = TRUE) && grepl("fois", dup_text, fixed = TRUE) && grepl("Marge nette", dup_text, fixed = TRUE), "the January hover keeps net margin, a real percent and times")
scene <- dup_built$x$layout$scene
turn_title <- scene$yaxis$title$text
roe_title <- scene$zaxis$title$text
turn_ticks <- paste(scene$yaxis$ticktext, collapse = " ")
roe_ticks <- paste(scene$zaxis$ticktext, collapse = " ")
say(grepl("pour le mois", turn_title, fixed = TRUE) && grepl("fois", turn_ticks, fixed = TRUE), "the turnover axis says the month and times")
say(grepl("pour le mois", roe_title, fixed = TRUE) && grepl("%", roe_ticks, fixed = TRUE), "the return axis is a monthly percent")
say(identical(fpa_screen("chart_ax_margin"), "Marge nette"), "DuPont still calls the ratio net margin")

pay_base <- function(pay) {
  data.frame(
    periode = c("2026-01", "2026-02", "2026-03"),
    REV = c(100, 110, 120), COGS = c(40, 44, 48), GP = c(60, 66, 72),
    PAYROLL = pay, OPEX_OTHER = c(10, 10, 10),
    EBITDA = c(50, 56, 62), D_A = c(5, 5, 5), OI = c(45, 51, 57), NI = c(30, 34, 38),
    stringsAsFactors = FALSE
  )
}
pay0 <- fpa_chart_math_terrain(pay_base(c(0, 0, 0)), NULL)
say(any(grepl("colonne des salaires est vide", pay0$defs, fixed = TRUE)), "an empty payroll column says so")
pay_some <- fpa_chart_math_terrain(pay_base(c(0, 12, 0)), NULL)
say(!any(grepl("colonne des salaires est vide", pay_some$defs, fixed = TRUE)), "a real payroll month keeps the sentence off")
outside <- pay_base(c(0, 0, 0))
outside <- rbind(data.frame(
  periode = "2025-12", REV = 90, COGS = 30, GP = 60, PAYROLL = 8, OPEX_OTHER = 10,
  EBITDA = 42, D_A = 5, OI = 37, NI = 20, stringsAsFactors = FALSE
), outside)
say(!fpa_chart_payroll_empty(outside), "one paid month anywhere in the file is enough")
say(fpa_chart_payroll_empty(pay_base(c(0, NA, 0))), "a missing payroll amount still counts as empty")

cat("RESULT ", ncheck - fail, " passed, ", fail, " failed\n", sep = "")
quit(status = if (fail) 1L else 0L)
