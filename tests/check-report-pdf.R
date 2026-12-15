# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# PDF report: page-1 cards find the books under _FPA, an empty analyst note is left out,
# the budget-to-landing axis starts near the bars when the gaps are small, and its sentence names the line.
# Run from the engine root: Rscript tests/check-report-pdf.R

`%||%` <- function(a, b) if (is.null(a)) b else a
root <- if (file.exists("app.R")) "." else ".."
options(fpa.lang = "fr")
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-paths.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-report.R"), encoding = "UTF-8")
suppressPackageStartupMessages(library(shiny))
fpa_period_status_norm <- function(x) tolower(as.character(x))

exprs <- parse(file.path(root, "app.R"), encoding = "UTF-8")
for (e in exprs) {
  if (!is.call(e) || !identical(as.character(e[[1]]), "<-") || !is.name(e[[2]])) next
  if (!as.character(e[[2]]) %in% c("fpa_var_bridge_cut", "fpa_var_bridge_fig", "fpa_var_eur", "fpa_var_eur_s")) next
  eval(e, globalenv())
}

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

status <- data.frame(periode = sprintf("2026-%02d", 1:12), status = c(rep("actual", 11), "forecast"), stringsAsFactors = FALSE)
put <- function(dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(status, file.path(dir, "period-status.csv"), row.names = FALSE)
  utils::write.csv(data.frame(periode = "2026-01", REV = 1), file.path(dir, "pnl-monthly.csv"), row.names = FALSE)
}
legacy <- file.path(tempfile("fpa-rep-"), "MyFactory")
put(file.path(legacy, "_FPA", "work"))
s <- fpa_rep_snapshot(legacy, scenario = "Base")
check("a folder whose books sit under _FPA gives the closed month", identical(s$cutoff, "2026-11"))
check("it gives the twelve months of the year", length(s$months) == 12L && identical(s$year, "2026"))
check("it gives a horizon of twelve months, not zero", length(s$horizon) == 12L)
both <- file.path(tempfile("fpa-rep-"), "Both")
put(file.path(both, "_FPA", "work"))
status_root <- status
status_root$status[11] <- "forecast"
dir.create(file.path(both, "work"), recursive = TRUE)
utils::write.csv(status_root, file.path(both, "work", "period-status.csv"), row.names = FALSE)
utils::write.csv(data.frame(periode = "2026-01", REV = 1), file.path(both, "work", "pnl-monthly.csv"), row.names = FALSE)
check("books at the project root still win when both exist", identical(fpa_rep_snapshot(both)$cutoff, "2026-10"))
check("a folder with no books gives an empty snapshot", identical(fpa_rep_snapshot(tempfile("none-"))$cutoff, ""))

blocks <- list(list(id = "syn_cards", md = ""), list(id = "ai_note", md = "  "), list(id = "pnl_wf"))
kept <- fpa_rep_drop_empty_note(blocks)
check("an empty analyst note is left out", identical(vapply(kept, function(b) b$id, ""), c("syn_cards", "pnl_wf")))
check("an analyst note with text stays", length(fpa_rep_drop_empty_note(list(list(id = "ai_note", md = "Texte")))) == 1L)

bf <- function(budget, steps) {
  raw <- c(budget, steps, budget + sum(steps))
  kind <- c("total", rep("step", length(steps)), "total")
  start <- end <- numeric(length(raw))
  run <- budget
  for (i in seq_along(raw)) {
    if (kind[[i]] == "total") { start[[i]] <- 0; end[[i]] <- raw[[i]] } else { start[[i]] <- run; end[[i]] <- run + raw[[i]]; run <- end[[i]] }
  }
  data.frame(label = c("Budget", if (length(steps)) paste("Écart", seq_along(steps)) else character(), "Atterrissage"), kind = kind, raw = raw,
             signed = raw, start = start, end = end, tip = "", stringsAsFactors = FALSE)
}
ca <- bf(995.95e6, c(-16.2e6, -2.8e6))
cut <- fpa_var_bridge_cut(ca)
check("revenue near one billion with a 19 M gap starts the axis above zero", is.finite(cut) && cut > 0)
check("the cut stays below the landing and below every step", is.finite(cut) && cut < min(ca$end[ca$kind == "step"], ca$raw[ca$kind == "total"]))
check("the cut is a round number", is.finite(cut) && cut %% 1e7 == 0)
check("a large gap keeps the zero axis", !is.finite(fpa_var_bridge_cut(bf(100e6, c(-40e6, 10e6)))))
check("a loss-making line keeps the zero axis", !is.finite(fpa_var_bridge_cut(bf(-5e6, c(-1e6)))))
check("a bridge with no step keeps the zero axis", !is.finite(fpa_var_bridge_cut(bf(50e6, numeric()))))

tie <- fpa_screen("var_bridge_tie", "995 950 000", "976 952 035", "-18 997 965", "Chiffre d'affaires")
check("the bridge sentence names the line instead of saying résultat",
      grepl("sur la ligne Chiffre d'affaires", tie, fixed = TRUE) && !grepl("EUR pour le résultat", tie, fixed = TRUE))
check("the cut-axis note is in French and English",
      grepl("pas à zéro", fpa_screen("var_bridge_axis_cut", "900 000 000"), fixed = TRUE) &&
        local({ old <- options(fpa.lang = "en"); on.exit(options(old)); grepl("not at zero", fpa_screen("var_bridge_axis_cut", "900 000 000"), fixed = TRUE) }))

check("cascade amounts print in M€ with one decimal",
      identical(fpa_rep_mio(c(178817380, -117840346, -662868)), c("+178,8 M\u20ac", "-117,8 M\u20ac", "-0,7 M\u20ac")))
wf <- list(
  data = list(
    list(type = "bar", x = 1:3, text = c("+178\u202f817\u202f380", "\u2212117\u202f840\u202f346", "+60\u202f977\u202f034"), textfont = list(size = 9)),
    list(type = "scatter", x = 1:3)
  ),
  layout = list(xaxis = list(tickvals = 1:3, ticktext = c("Chiffre d'affaires", "Achats", "Marge brute"), tickfont = list(size = 9)), yaxis = list())
)
got <- fpa_rep_wf_print(wf)
check("cascade labels are rewritten in M€", identical(unlist(got$fig$data[[1]]$text), c("+178,8 M\u20ac", "-117,8 M\u20ac", "+61,0 M\u20ac")))
check("cascade labels print at 12 px, about 9 pt, without shrinking to the bar", identical(got$fig$data[[1]]$textfont$size, 12) && identical(got$fig$data[[1]]$constraintext, "none"))
check("the table under the cascade keeps the exact euros and the line names",
      identical(got$rows$eur, c(178817380, -117840346, 60977034)) && identical(got$rows$line, c("Chiffre d'affaires", "Achats", "Marge brute")))
check("a figure with no bar keeps no table", is.null(fpa_rep_wf_print(list(data = list(list(type = "scatter")), layout = list()))$rows))

cash <- list(data = list(), layout = list(
  xaxis = list(range = c("2026-01-01", "2026-12-31"), rangeslider = list(visible = TRUE, thickness = 0.1)),
  annotations = list(
    list(x = "2026-12-15", xref = "x", xanchor = "right", text = "aujourd'hui 15 déc. "),
    list(x = "2026-12-31", xref = "x", xanchor = "left", text = "<b> fin de mois 31 déc.</b>"),
    list(x = "2027-01-01", xref = "x", xanchor = "left", text = "2027"),
    list(x = "2026-03-01", xref = "x", xanchor = "left", text = "2026-03")
  )))
pr <- fpa_rep_fig_print(cash, drop = fpa_screen("pnl_cone_eom", ""))
txt <- vapply(pr$layout$annotations, function(a) a$text, "")
check("the printed cash chart has no range slider", identical(pr$layout$xaxis$rangeslider$visible, FALSE))
check("the screen-only month-end note is left off paper", !any(grepl("fin de mois", txt, fixed = TRUE)) && length(txt) == 3L)
check("a note at the right edge turns to stay inside the page", identical(pr$layout$annotations[[2]]$xanchor, "right"))
check("a note in the middle keeps its side", identical(pr$layout$annotations[[3]]$xanchor, "left"))
check("a block with a chart and a table prints both",
      grepl("<table", fpa_rep_block_html(list(id = "pnl_wf", kind = "chart", title = "Cascade", fig_json = list(data = list(), layout = list()), html = "<table></table>")), fixed = TRUE))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
