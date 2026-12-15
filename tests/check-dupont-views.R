# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Trajectoire DuPont: Année, 12 mois glissants (default), Trimestre and Mois add up the right months,
# the path runs from white to dark, forecast points are dashed, and only the ends carry a label.
# Run from the engine root: Rscript tests/check-dupont-views.R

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
near <- function(a, b) length(a) == 1L && length(b) == 1L && is.finite(a) && abs(a - b) < 1e-6 * max(1, abs(b))

per <- sprintf("2026-%02d", 1:12)
rev <- 70e6 + (1:12) * 1e6
ni <- rev * 0.05 + (1:12) * 1e5
pnl <- data.frame(periode = per, REV = rev, NI = ni, stringsAsFactors = FALSE)
bs <- data.frame(
  periode = per, CASH = 100e6 + (1:12) * 1e6, AR = rep(150e6, 12), INV = rep(170e6, 12), PPE = rep(160e6, 12),
  OTHER_CA = rep(20e6, 12), EQUITY = 300e6 + (1:12) * 2e6, stringsAsFactors = FALSE
)
status <- data.frame(periode = per, status = c(rep("actual", 11), "forecast"), stringsAsFactors = FALSE)
years <- list(
  pnl = data.frame(periode = c("2024-12", "2025-12"), REV = c(780e6, 800e6), NI = c(40e6, 28e6), stringsAsFactors = FALSE),
  bs = data.frame(periode = c("2024-12", "2025-12"), CASH = c(48e6, 75e6), AR = c(150e6, 160e6), INV = c(170e6, 175e6),
                  PPE = c(150e6, 160e6), OTHER_CA = c(16e6, 18e6), EQUITY = c(290e6, 314e6), stringsAsFactors = FALSE)
)
assets <- function(i) bs$CASH[i] + bs$AR[i] + bs$INV[i] + bs$PPE[i] + bs$OTHER_CA[i]

check("the four periods are offered in order", identical(fpa_chart_dupont_grains(), c("year", "ltm", "quarter", "month")))

l <- fpa_chart_dupont_series(pnl, bs, status, "ltm", years)
check("12 mois glissants gives one point per month of the year", nrow(l$d) == 12L)
check("December adds up the twelve months of the year", near(l$d$rev[[12]], sum(rev)) && near(l$d$ni[[12]], sum(ni)))
check("March adds January to March and nine twelfths of fiscal 2025",
      near(l$d$rev[[3]], sum(rev[1:3]) + 800e6 * 9 / 12) && near(l$d$ni[[3]], sum(ni[1:3]) + 28e6 * 9 / 12))
check("the rolling point takes the balance sheet of its month", near(l$d$assets[[3]], assets(3)))
check("the fill names the year it borrowed", identical(l$fill, "prior:2025"))
check("an unknown period falls back to 12 mois glissants", identical(fpa_chart_dupont_series(pnl, bs, status, "decade", years)$grain, "ltm"))

a <- fpa_chart_dupont_series(pnl, bs, status, "ltm", NULL)
check("without a closed year, March is annualised from three months", near(a$d$rev[[3]], sum(rev[1:3]) * 4))
check("the annualised fill is reported", identical(a$fill, "annualised"))

q <- fpa_chart_dupont_series(pnl, bs, status, "quarter", years)$d
check("Trimestre gives four quarters", nrow(q) == 4L)
check("the first quarter adds January to March, with the March balance sheet",
      near(q$rev[[1]], sum(rev[1:3])) && near(q$assets[[1]], assets(3)))
check("quarters are named T1 to T4", identical(q$label, c("T1 2026", "T2 2026", "T3 2026", "T4 2026")))
check("only the quarter holding December forecast is marked forecast", identical(q$fc, c(FALSE, FALSE, FALSE, TRUE)))

m <- fpa_chart_dupont_series(pnl, bs, status, "month", years)$d
check("Mois gives the twelve single months", nrow(m) == 12L && near(m$rev[[5]], rev[[5]]))

y <- fpa_chart_dupont_series(pnl, bs, status, "year", years)$d
check("Année gives the two closed years and 2026", identical(y$label, c("2024", "2025", "2026")))
check("2026 adds its twelve months, with the December balance sheet", near(y$rev[[3]], sum(rev)) && near(y$assets[[3]], assets(12)))
check("a closed year takes its revenue and balance from the source file",
      near(y$rev[[2]], 800e6) && near(y$equity[[2]], 314e6) && near(y$assets[[2]], 75e6 + 160e6 + 175e6 + 160e6 + 18e6))
check("2026 is marked forecast because December is", identical(y$fc, c(FALSE, FALSE, TRUE)))
check("without closed years the Year view says so",
      grepl("aucun exercice clos", fpa_chart_expert_sub(pnl, bs, status, NULL, "dupont", grain = "year"), fixed = TRUE))

build <- function(g, yrs = years) plotly::plotly_build(fpa_chart_expert_plot(pnl, bs, status, NULL, "dupont", FALSE, grain = g, years = yrs))
f <- build("ltm")
tr <- f$x$data
txt <- Filter(function(t) identical(t$mode, "text"), tr)
check("only the first and last points carry a label",
      length(txt) == 1L && identical(as.character(unlist(txt[[1]]$text)), c("janv. 2026", "déc. 2026")))
paths <- Filter(function(t) identical(t$name, "dupont-path"), tr)
check("the path is solid over closed months and dashed into the forecast",
      length(paths) == 2L && identical(paths[[1]]$line$dash, "solid") && identical(paths[[2]]$line$dash, "dash"))
check("the dashed part starts at the last closed point, so the line does not break",
      length(paths) == 2L && unlist(paths[[2]]$line$color)[[1]] == max(unlist(paths[[1]]$line$color)))
mk <- Filter(function(t) identical(t$mode, "markers") && !is.null(t$text), tr)
cs <- if (length(mk)) mk[[1]]$marker$colorscale else NULL
check("points run from white (first) to dark teal (last)",
      length(mk) == 1L && identical(as.integer(unlist(mk[[1]]$marker$color)), 1:12) &&
        identical(cs[[1]][[2]], "#ffffff") && identical(cs[[2]][[2]], "#1f4e5f"))
check("each point keeps its tooltip", length(mk) == 1L && length(unlist(mk[[1]]$text)) == 12L)
check("12 mois glissants titles the axes over twelve months",
      grepl("sur douze mois", f$x$layout$scene$yaxis$title$text %||% f$x$layout$scene$yaxis$title, fixed = TRUE))
fm <- build("month")
check("Mois keeps the month titles", grepl("pour le mois", fm$x$layout$scene$zaxis$title$text %||% fm$x$layout$scene$zaxis$title, fixed = TRUE))
fy <- build("year")
check("Année labels its ends 2024 and 2026",
      identical(as.character(unlist(Filter(function(t) identical(t$mode, "text"), fy$x$data)[[1]]$text)), c("2024", "2026")))
check("the Year view without closed years draws nothing", is.null(fpa_chart_expert_plot(pnl, bs, status, NULL, "dupont", FALSE, grain = "year", years = NULL)))
cap <- fpa_chart_expert_sub(pnl, bs, status, NULL, "dupont", grain = "ltm", years = years)
check("the rolling caption says how early months were filled",
      grepl("exercice 2025, réparti en douze parts égales", cap, fixed = TRUE) && grepl("De janv. 2026 à déc. 2026", cap, fixed = TRUE))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
