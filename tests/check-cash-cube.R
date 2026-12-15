# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Cube d'encaissement: days on the real month length, a 2D line when the days do not move,
# and a cube with a colour per cycle, drop lines and shared labels when they do.
# Run from the engine root: Rscript tests/check-cash-cube.R

`%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a
root <- if (file.exists("app.R")) "." else ".."
options(fpa.lang = "fr")
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-chart-expert.R"), encoding = "UTF-8")
if (!requireNamespace("plotly", quietly = TRUE)) { cat("SKIP plotly not installed\n"); quit(status = 0L) }

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

per <- sprintf("2026-%02d", 1:12)
dim <- c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)
rev <- c(73.2, 72.5, 83.3, 76.5, 80.9, 87.2, 64.8, 68.8, 91.2, 90.5, 88.3, 99.8) * 1e6
cogs <- rev * 0.6
spend <- cogs + 9e6 + 12e6
pnl <- data.frame(periode = per, REV = rev, COGS = cogs, PAYROLL = 9e6, OPEX_OTHER = 12e6, stringsAsFactors = FALSE)
status <- data.frame(periode = per, status = c(rep("actual", 11), "forecast"), stringsAsFactors = FALSE)
# The engine books each balance on calendar days: 76 customer, 118 stock, 85 supplier days.
fixed <- data.frame(periode = per, AR = rev / dim * 76, INV = cogs / dim * 118, AP = spend / dim * 85, stringsAsFactors = FALSE)

check("month lengths are calendar days", identical(fpa_chart_month_days(per), dim) && fpa_chart_month_days("2028-02") == 29)
old30 <- unique(round(fixed$AR / rev * 30, 2))
check("the old 30-day divisor split one setting into three points", length(old30) == 3L)
d <- fpa_chart_cube_days(pnl, fixed, status)
check("on the real month length the twelve months are one point", d$distinct == 1L && all(abs(d$dso - 76) < 1e-9))
check("fixed days are read as flat", fpa_chart_cube_flat(d))
flat <- plotly::plotly_build(fpa_chart_expert_plot(pnl, fixed, status, NULL, "cube", FALSE))
types <- vapply(flat$x$data, function(tr) tr$type, "")
check("flat days draw a 2D monthly line, not a 3D scene", all(types == "scatter") && is.null(flat$x$layout$scene))
check("the monthly line is titled as money tied up, not as a cube",
      identical(flat$x$layout$title$text, "Argent immobilisé par mois"))
pts <- unlist(lapply(Filter(function(tr) identical(tr$mode, "markers"), flat$x$data), function(tr) tr$y))
check("the line carries the cash tied up for all twelve months, to the euro",
      length(pts) == 12L && abs(sum(pts) - sum(fixed$AR + fixed$INV - fixed$AP)) < 1)
check("closed and forecast months are told apart",
      length(Filter(function(tr) identical(tr$mode, "markers"), flat$x$data)) == 2L)
sub <- fpa_chart_expert_sub(pnl, fixed, status, NULL, "cube")
check("the caption says the days do not move and names them",
      grepl("ne bougent pas", sub, fixed = TRUE) && grepl("76, 118 et 85 jours", sub, fixed = TRUE) && grepl("cycle de 109 jours", sub, fixed = TRUE))
check("the caption says why there is a line instead of a cube", grepl("un seul point", sub, fixed = TRUE))

math <- fpa_chart_math_cube(pnl, fixed, status)
eq <- math$eq("2026-02")
check("the math multiplies by the days of that month", grepl("× 28", eq[[1]], fixed = TRUE) && grepl("76", eq[[1]], fixed = TRUE))
check("the gloss names the days of that month", grepl("28 jours dans le mois", math$gloss("2026-02")[[1]], fixed = TRUE))
check("no definition says times 30 any more",
      !any(grepl("fois 30", vapply(c("chart_def_dso", "chart_def_dio", "chart_def_dpo"), fpa_screen, ""), fixed = TRUE)))

moving <- fixed
moving$AR <- rev / dim * c(76, 74, 79, 81, 72, 70, 85, 88, 77, 75, 80, 76)
moving$INV <- cogs / dim * c(118, 121, 110, 115, 125, 119, 130, 128, 116, 112, 118, 118)
dm <- fpa_chart_cube_days(pnl, moving, status)
check("days that move stay a cube", !fpa_chart_cube_flat(dm))
cube <- plotly::plotly_build(fpa_chart_expert_plot(pnl, moving, status, NULL, "cube", FALSE))
tr <- cube$x$data
mk <- Filter(function(t) identical(t$type, "scatter3d") && identical(t$mode, "markers"), tr)[[1]]
check("points are coloured by cycle days, with a scale",
      length(unlist(mk$marker$color)) == 12L && isTRUE(mk$marker$showscale) && abs(max(unlist(mk$marker$color)) - max(dm$ccc)) < 1e-6)
drops <- Filter(function(t) identical(t$type, "scatter3d") && identical(t$mode, "lines") && grepl("0.35", t$line$color %||% ""), tr)
check("each month has a drop line to the floor", length(drops) == 1L && sum(is.na(unlist(drops[[1]]$x))) + 1L == 12L)
check("the zero-cycle plane stays", any(vapply(tr, function(t) identical(t$type, "surface"), logical(1))))
same <- moving
same$AR[3] <- rev[3] / dim[3] * 76; same$INV[3] <- cogs[3] / dim[3] * 118
ds <- plotly::plotly_build(fpa_chart_expert_plot(pnl, same, status, NULL, "cube", FALSE))
labs <- unlist(lapply(Filter(function(t) identical(t$mode, "text"), ds$x$data), function(t) t$text))
check("months on the same point share one label", any(labs == "janv., mars, déc.") && !any(labs %in% c("mars", "déc.")))
check("the caption of a moving cube has no flat sentence", !grepl("ne bougent pas", fpa_chart_expert_sub(pnl, moving, status, NULL, "cube"), fixed = TRUE))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
