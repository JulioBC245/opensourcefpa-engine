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
late <- data.frame(periode = "2025-01", quantite = 10, tarif = 5, stringsAsFactors = FALSE)
gap2 <- fpa_chart_be_gap(pnl, status, late)
say(is.character(gap2) && grepl("mois clos", gap2), "a series off the closed months says why")

four <- pnl
four$OI <- c(10, 12, 11, 14)
st4 <- data.frame(periode = four$periode, status = "actual", stringsAsFactors = FALSE)
math <- fpa_chart_math_be(four, st4, qty)
g <- paste(math$gloss("2026-01"), collapse = " ")
say(grepl("quantit", g) && !grepl("nuit", g), "a quantity file is not labelled as nights")
d <- paste(math$defs, collapse = " ")
say(grepl("quantit", d) && !grepl("nuit", d), "the volume definition names quantity")
hotel_math <- fpa_chart_math_be(four, st4, data.frame(
  periode = four$periode, nuitees_vendues = c(40, 50, 45, 48), tarif = c(5, 6, 7, 8),
  stringsAsFactors = FALSE
))
hg <- paste(hotel_math$gloss("2026-01"), collapse = " ")
say(grepl("nuit", hg), "a nights file keeps the nights wording")

if (requireNamespace("plotly", quietly = TRUE)) {
  wide <- pnl
  wide$OI <- c(10, 12, 11, 14)
  fit <- fpa_chart_fit(wide, st4)
  drawn <- plotly::plotly_build(fpa_chart_plot_be(fit, FALSE, wide, st4, qty))
  traces <- drawn$x$data
  months <- Filter(function(tr) identical(tr$name, "be-month"), traces)
  say(length(months) == 1L && identical(months[[1]]$mode, "markers"), "month dots carry no name on the point")
  tip <- paste(unlist(months[[1]]$hovertext), collapse = " ")
  say(grepl("janv", tip), "the month name stays in the hover")
  bars <- lapply(traces, function(tr) tr$colorbar)
  bars <- Filter(function(bar) is.list(bar) && !is.null(bar$x), bars)
  say(length(bars) == 1L && is.finite(bars[[1]]$x) && bars[[1]]$x > 1, "the colour bar sits to the right of the cube")
  say(identical(drawn$x$layout$margin$r, 78), "the break-even chart keeps a right margin for the scale")
  say(!any(vapply(traces, function(tr) identical(tr$mode, "markers+text"), logical(1))), "no month name is drawn on a dot")
}

cat("RESULT ", ncheck - fail, " passed, ", fail, " failed\n", sep = "")
quit(status = if (fail) 1L else 0L)
