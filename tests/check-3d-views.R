# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Graphique Expert 3D views: surfaces leave hover to the points, Skyline blocks have thin edges,
# tick words stay upright, and the month and line axes leave room before the euro axis corner.
# Run from the engine root: Rscript tests/check-3d-views.R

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

set.seed(7)
per <- sprintf("2026-%02d", 1:12)
rev <- 80e6 + 6e6 * sin(1:12) + 1:12 * 4e5
cogs <- rev * 0.52
pay <- rep(9e6, 12)
oth <- rep(12e6, 12) + 1:12 * 1e5
oi <- rev - cogs - pay - oth
pnl <- data.frame(
  periode = per, REV = rev, COGS = cogs, PAYROLL = pay, OPEX_OTHER = oth,
  GP = rev - cogs, EBITDA = oi + 2e6, OI = oi, NI = oi * 0.75, stringsAsFactors = FALSE
)
bs <- data.frame(
  periode = per, CASH = 110e6 + 1:12 * 2e6, AR = rev * (2.4 + 0.03 * 1:12), INV = cogs * 3.9, PPE = rep(60e6, 12), OTHER_CA = rep(4e6, 12),
  AP = (cogs + pay + oth) * 2.8, ST_DEBT = rep(5e6, 12), LT_DEBT = rep(20e6, 12),
  EQUITY = 250e6 + 1:12 * 4e6, stringsAsFactors = FALSE
)
status <- data.frame(periode = per, status = c(rep("actual", 11), "forecast"), stringsAsFactors = FALSE)
build <- function(which, ...) plotly::plotly_build(fpa_chart_expert_plot(pnl, bs, status, NULL, which, FALSE, ...))
skips <- function(h) { h <- unlist(h); h <- h[!is.na(h)]; length(h) > 0 && all(h == "skip") }

views <- c("be", "dupont", "terrain", "cube", "sky")
figs <- lapply(stats::setNames(views, views), function(v) tryCatch(build(v), error = function(e) NULL))
check("the five synthetic views build", all(!vapply(figs, is.null, logical(1))))

solid <- unlist(lapply(figs, function(f) Filter(function(tr) tr$type %in% c("surface", "mesh3d"), f$x$data)), recursive = FALSE)
check("every surface and block skips hover, so the points under it keep their tooltip",
      length(solid) > 0 && all(vapply(solid, function(tr) skips(tr$hoverinfo), logical(1))))
be <- figs$be$x$data
check("the break-even surface carries no tooltip of its own",
      all(vapply(Filter(function(tr) identical(tr$type, "surface"), be), function(tr) is.null(tr$text) && skips(tr$hoverinfo), logical(1))))
check("the break-even grid points still carry the surface reading",
      any(vapply(be, function(tr) identical(tr$type, "scatter3d") && length(unlist(tr$text)) > 100, logical(1))))

js <- paste(unlist(lapply(figs$sky$jsHooks$render, function(h) h$code)), collapse = "\n")
check("the render hook takes skipped traces out of the 3D pick pass", grepl("o.drawPick = null", js, fixed = TRUE))
check("the render hook reads a per-point hover list as skipped", grepl("Array.isArray(h)", js, fixed = TRUE))

ang <- unlist(lapply(figs, function(f) lapply(c("xaxis", "yaxis", "zaxis"), function(a) f$x$layout$scene[[a]]$tickangle %||% NA)))
check("tick words stay upright on every axis of every view", length(ang) == 15L && all(ang == 0))

sky <- figs$sky$x$data
edges <- Filter(function(tr) identical(tr$type, "scatter3d") && identical(tr$mode, "lines"), sky)
check("the Skyline has one edge path per balance-sheet line", length(edges) == 7L)
segs <- vapply(edges, function(tr) sum(is.na(unlist(tr$x))) + 1L, numeric(1))
check("each edge path draws 12 edges for each of the 12 months", all(segs == 12L * 12L))
alpha <- vapply(edges, function(tr) as.numeric(sub(".*,\\s*([0-9.]+)\\)$", "\\1", tr$line$color)), numeric(1))
check("edges are 1 px at 30 to 40 percent opacity",
      all(vapply(edges, function(tr) identical(as.numeric(tr$line$width), 1), logical(1))) && all(alpha >= 0.3 & alpha <= 0.4))
check("edges skip hover and follow their line in the legend",
      all(vapply(edges, function(tr) skips(tr$hoverinfo) && nzchar(tr$legendgroup %||% ""), logical(1))))
part <- build("sky", sky = c("CASH", "EQUITY"))
check("unticking a line drops its edges too",
      length(Filter(function(tr) identical(tr$type, "scatter3d") && identical(tr$mode, "lines"), part$x$data)) == 2L)

sc <- figs$sky$x$layout$scene
check("Skyline month axis leaves at least one month of room past déc.", max(sc$xaxis$range) >= 12 + 1)
check("Skyline line axis leaves room past Capitaux propres and before Trésorerie",
      max(sc$yaxis$range) >= 9 && min(sc$yaxis$range) <= 0)
tr <- figs$terrain$x$layout$scene
check("Relief month axis leaves at least one month of room past déc.", max(tr$xaxis$range) >= 12 + 1)
check("Relief line axis leaves room past Résultat net", max(tr$yaxis$range) >= 5.5)

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
