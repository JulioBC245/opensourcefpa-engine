# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# A statistical cell opens a note for that driver and that metric.
# Run from the opensourcefpa-engine root: Rscript tests/check-driver-stat-cell.R

`%||%` <- function(a, b) if (is.null(a)) b else a
root <- if (file.exists("app.R")) "." else ".."
source(file.path(root, "tests", "helpers.R"), encoding = "UTF-8")
suppressPackageStartupMessages(library(shiny))
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-driver-map.R"), encoding = "UTF-8")

exprs <- parse(file.path(root, "app.R"), encoding = "UTF-8")
for (e in exprs) {
  if (!is.call(e) || !identical(as.character(e[[1]]), "<-") || !is.name(e[[2]])) next
  rhs <- e[[3]]
  if (is.call(rhs) && (identical(rhs[[1]], as.name("function")) || identical(rhs[[1]], as.name("new.env")))) {
    eval(e, globalenv())
  }
}

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
html <- function(x) as.character(htmltools::renderTags(x)$html)
count <- function(pattern, s) lengths(regmatches(s, gregexpr(pattern, s, fixed = TRUE)))

row <- function(r, status = "measured", eur_status = "engine") {
  data.frame(
    series_id = "src-ops_other__kilowatts",
    series_name = "kilowatts",
    target_line = "OPEX_OTHER",
    verdict = "Keep",
    tier = "watch",
    relation = "independent",
    lag_status = "ok",
    state_used = FALSE,
    state_proved = FALSE,
    state_failed = FALSE,
    state_stat = TRUE,
    state_configured = FALSE,
    evidence_r = r,
    evidence_r_crit = 0.28,
    evidence_sig = is.finite(r),
    independence_r = if (is.finite(r)) 0.41 else NA_real_,
    independence_status = status,
    n = 48L,
    line_n = 48L,
    line_from = "2022-01",
    line_to = "2025-12",
    causal_lag = 1L,
    permutation_rank = if (is.finite(r)) 0.012 else NA_real_,
    permutation_iterations = if (is.finite(r)) 2000L else 0L,
    bottom_r = if (is.finite(r)) 0.33 else NA_real_,
    bottom_n = 40L,
    bottom_from = "2022-01",
    bottom_to = "2025-04",
    bottom_lag = 0L,
    bottom_rank = if (is.finite(r)) 0.04 else NA_real_,
    bottom_sig = is.finite(r),
    impact_eur = if (identical(eur_status, "engine")) 1250000 else NA_real_,
    impact_status = eur_status,
    impact_reason = if (identical(eur_status, "engine")) "Ecart calcule par le moteur" else "",
    stringsAsFactors = FALSE
  )
}

page <- html(fpa_shiny_driver_work(row(0.57), list(), "", NULL))
check("three test cells are buttons, the proof cell stays a tip",
      count("fpa-pil-open", page) == 3L && count("data-metric=\"", page) == 3L)
check("the buttons name the series and the metric",
      grepl("data-series=\"src-ops_other__kilowatts\"", page, fixed = TRUE) &&
        grepl("data-metric=\"line\"", page, fixed = TRUE) &&
        grepl("data-metric=\"indep\"", page, fixed = TRUE) &&
        grepl("data-metric=\"result\"", page, fixed = TRUE))
check("hover tips stay on the clickable cells",
      count("data-tip=", page) >= 3L && grepl("button", page, fixed = TRUE))
check("one series still draws four pillar marks", count("class=\"fpa-pil is-", page) == 4L)
check("the legend says the cells open", grepl("Cliquez un chiffre des trois tests", page, fixed = TRUE))

pop <- html(fpa_drv_stat_modal(row(0.57), "line"))
check("line note has the three sections",
      grepl("Ce que ce chiffre mesure", pop, fixed = TRUE) &&
        grepl("Quand le chiffre est solide", pop, fixed = TRUE) &&
        grepl("Le calcul pour cette série", pop, fixed = TRUE))
check("line note names kilowatts, the line, the months and the lag",
      grepl("kilowatts", pop, fixed = TRUE) &&
        grepl("Autres charges", pop, fixed = TRUE) &&
        grepl("48", pop, fixed = TRUE) &&
        grepl("2022-01", pop, fixed = TRUE) &&
        grepl("2025-12", pop, fixed = TRUE) &&
        grepl("1 mois", pop, fixed = TRUE))
check("line note shows the Pearson formula, the r, the bar and the shuffles",
      grepl("Pearson", pop, fixed = TRUE) &&
        grepl("0,57", pop, fixed = TRUE) &&
        grepl("0,28", pop, fixed = TRUE) &&
        grepl("2 000", pop, fixed = TRUE) &&
        grepl("r 0,57", pop, fixed = TRUE))
check("the note closes on the button and on a click outside",
      grepl("Fermer", pop, fixed = TRUE) &&
        grepl("data-bs-dismiss=\"modal\"", pop, fixed = TRUE) &&
        grepl("data-dismiss=\"modal\"", pop, fixed = TRUE))

ind <- html(fpa_drv_stat_modal(row(0.57), "indep"))
bar <- fpa_shiny_fr_num(fpa_shiny_r_crit(48L - 1L - 3L), 2)
check("independence note shows the partial r and the icon bar",
      grepl("0,41", ind, fixed = TRUE) &&
        grepl(bar, ind, fixed = TRUE) &&
        grepl("r\u00e9gression", ind, fixed = TRUE) &&
        grepl("r 0,41", ind, fixed = TRUE))

res <- html(fpa_drv_stat_modal(row(0.57), "result"))
check("result note shows the euro on the cell and the result r",
      grepl("1 250 000", res, fixed = TRUE) &&
        grepl("0,33", res, fixed = TRUE) &&
        grepl("40", res, fixed = TRUE) &&
        grepl("cas haut", res, fixed = TRUE) &&
        grepl("Ecart calcule par le moteur.", res, fixed = TRUE))

blank <- html(fpa_drv_stat_modal(row(NA_real_, status = "not_available", eur_status = "not_available"), "line"))
check("a missing r still explains the metric and says it was not measured",
      grepl("Ce que ce chiffre mesure", blank, fixed = TRUE) &&
        grepl("n'affiche pas de r", blank, fixed = TRUE) &&
        !grepl("r 0,57", blank, fixed = TRUE))
none <- html(fpa_drv_stat_modal(row(NA_real_, status = "not_available", eur_status = "not_available"), "indep"))
check("an unmeasured partial r says the control is missing",
      grepl("n'est pas mesur", none, fixed = TRUE))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
