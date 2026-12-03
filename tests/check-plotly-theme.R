# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Chart colours are one helper. Inflows are green, outflows are rust, labels stay ink.
# Run from the opensourcefpa-engine root: Rscript tests/check-plotly-theme.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

pal <- fpa_plotly_colors()
check("inflow is the website green", identical(pal$inflow, "#1f4d3a"))
check("outflow is the website rust", identical(pal$outflow, "#c45c26"))
check("totals and labels are ink", identical(pal$total, "#1c2430") && identical(pal$ink, "#1c2430"))
check("gridlines are the soft cream line", identical(pal$grid, "#e6e1d6"))
check("the chart font is Source Sans 3", grepl("Source Sans 3", pal$font, fixed = TRUE))

bar <- fpa_plotly_bar_colors(c("total", "step", "step"), c(10, 5, -3))
check("a waterfall paints totals, inflows and outflows", identical(unname(bar), c("#1c2430", "#1f4d3a", "#c45c26")))

if (requireNamespace("plotly", quietly = TRUE)) {
  p <- plotly::plot_ly(x = 1, y = 1, type = "scatter", mode = "markers")
  lay <- fpa_plotly_layout(
    p,
    xaxis = list(title = "Mois", gridcolor = "#e6edef"),
    yaxis = list(title = ""),
    paper_bgcolor = "#ffffff",
    plot_bgcolor = "#ffffff"
  )
  stored <- lay$x$layoutAttrs[[1]]
  ax <- stored$xaxis
  check("a caller grid colour is replaced by the soft line", identical(ax$gridcolor, "#e6e1d6"))
  check("the layout font is Source Sans 3", grepl("Source Sans 3", stored$font$family, fixed = TRUE))
  check("the paper is the card colour", identical(stored$paper_bgcolor, "#fffcf7"))
  check("axis labels stay ink", identical(ax$tickfont$color, "#1c2430"))
} else {
  check("plotly is installed", FALSE)
}

# The equipment chart is the website SVG: outflow rust, inflow teal, as on opensourcefpa.com.
id <- fpa_equipement_compute(120000, 104000, 4.5, 5, 8, 3500)
svg <- fpa_eqw_chart_cash(id, id$start_ym, TRUE)
check("the equipment outflow is rust and the inflow is teal",
  grepl('style="stroke:var(--eq-out)" stroke-width="2"', svg, fixed = TRUE) &&
    grepl('style="stroke:var(--eq-in)" stroke-width="2.6"', svg, fixed = TRUE))

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
