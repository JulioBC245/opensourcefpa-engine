# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Relief du résultat: the five unusual month-on-month changes are ranked against each line's usual
# swing, none is drawn until picked, and a picked change gets a bold marker, a label and a sentence.
# Run from the engine root: Rscript tests/check-terrain-moves.R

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
# Revenue swings by 5 M every month and jumps by 8 M in July: big in euros, small against its habit.
rev <- 80e6 + rep(c(0, 5e6), 6)
rev[7:12] <- rev[7:12] + 8e6
gp <- rev * 0.5
# Operating income moves by 0,1 M a month and drops 3 M in April: small in euros, huge for that line.
oi <- 10e6 + (1:12) * 1e5
oi[4:12] <- oi[4:12] - 3e6
pnl <- data.frame(
  periode = per, REV = rev, COGS = rev - gp, GP = gp, EBITDA = oi + 2e6, OI = oi, NI = oi * 0.75,
  stringsAsFactors = FALSE
)
status <- data.frame(periode = per, status = c(rep("actual", 11), "forecast"), stringsAsFactors = FALSE)

m <- fpa_chart_terrain_moves(pnl, status)
check("five changes are offered", nrow(m) == 5L)
check("scores are sorted from most to least unusual", !is.unsorted(rev(m$score)))
top_oi <- m[m$line == "OI" & m$periode == "2026-04", , drop = FALSE]
top_rev <- m[m$line == "REV" & m$periode == "2026-07", , drop = FALSE]
check("the April drop in operating income is offered", nrow(top_oi) == 1L)
check("operating income's 2,9 M drop outranks revenue's routine 5 M moves",
      nrow(top_oi) == 1L && (nrow(top_rev) == 0L || top_oi$score > top_rev$score))
check("the change is the month minus the month before", nrow(top_oi) == 1L && abs(top_oi$delta - (-2.9e6)) < 1)
check("the usual swing is the median monthly change of that line", nrow(top_oi) == 1L && abs(top_oi$usual - 1e5) < 1)
check("the score is the change over the usual swing", nrow(top_oi) == 1L && abs(top_oi$score - 29) < 1e-6)
check("the chip label names the line, the month and the change in millions",
      identical(fpa_chart_terrain_move_label(top_oi), "Résultat d'exploitation \u00b7 avr. \u00b7 \u22122,9 M"))

flat <- pnl
flat[c("REV", "GP", "EBITDA", "OI", "NI")] <- 1e6
check("lines that never move offer no change", nrow(fpa_chart_terrain_moves(flat, status)) == 0L)

build <- function(...) plotly::plotly_build(fpa_chart_expert_plot(pnl, NULL, status, NULL, "terrain", FALSE, ...))
moved <- function(f) Filter(function(tr) identical(tr$name, "terrain-move"), f$x$data)
f0 <- build()
check("no change is drawn by default", length(moved(f0)) == 0L)
f1 <- build(moves = top_oi$id)
mk <- moved(f1)
check("a picked change is drawn as one bold marker", length(mk) == 1L && mk[[1]]$marker$size >= 9)
check("the marker sits on the April operating income point",
      length(mk) == 1L && unlist(mk[[1]]$x) == 4 && unlist(mk[[1]]$y) == 4 && abs(unlist(mk[[1]]$z) - oi[4]) < 1)
check("the marker draws no text of its own, so the label is not doubled", length(mk) == 1L && is.null(mk[[1]]$text))
tip <- if (length(mk)) unlist(mk[[1]]$hovertext) else ""
check("the hover sentence gives the change against the usual swing",
      grepl("29,0 fois l'écart habituel", tip, fixed = TRUE) && grepl("100 000 EUR", tip, fixed = TRUE))
check("all five picked changes draw five markers", length(unlist(moved(build(moves = m$id))[[1]]$x)) == 5L)
check("an unknown pick draws nothing", length(moved(build(moves = "REV@2031-01"))) == 0L)

sc <- f0$x$layout$scene
check("only the euro axis keeps its grid lines",
      identical(sc$xaxis$showgrid, FALSE) && identical(sc$yaxis$showgrid, FALSE) && !identical(sc$zaxis$showgrid, FALSE))
surf <- Filter(function(tr) identical(tr$type, "surface"), f0$x$data)
check("the Relief surface uses the lighter palette",
      length(surf) == 1L && identical(surf[[1]]$colorscale[[1]][[2]], "#d9a3a3"))

lab <- Filter(function(tr) identical(tr$mode, "text"), f1$x$data)
check("the change label floats above its marker, clear of the month points",
      length(lab) == 1L && identical(as.character(unlist(lab[[1]]$text)), "\u22122,9 M") &&
        unlist(lab[[1]]$z) > unlist(mk[[1]]$z) && unlist(lab[[1]]$x) == 4)
path <- function(f) Filter(function(tr) identical(tr$mode, "markers") && !identical(tr$name, "terrain-move"), f$x$data)[[1]]$marker
check("the month points shrink and fade while a change is picked",
      path(f0)$size == 4 && path(f1)$size == 3 && path(f1)$opacity < 0.5)
op <- function(f) Filter(function(tr) identical(tr$type, "surface"), f$x$data)[[1]]$opacity
check("the surface turns see-through only while a change is picked", op(f0) > 0.9 && op(f1) < 0.6)

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
