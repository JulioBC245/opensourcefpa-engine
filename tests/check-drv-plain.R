# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Driver pop-ups read as a question, an answer with the figure, one worked
# month from the data, a verdict, and the method behind a closed fold.
# Run from the opensourcefpa-engine root: Rscript tests/check-drv-plain.R

`%||%` <- function(a, b) if (is.null(a)) b else a
root <- if (file.exists("app.R")) "." else ".."
source(file.path(root, "tests", "helpers.R"), encoding = "UTF-8")
suppressPackageStartupMessages(library(shiny))
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-driver-map.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-forecast.R"), encoding = "UTF-8")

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
warned <- character(0)
html <- function(x) {
  withCallingHandlers(
    as.character(htmltools::renderTags(x)$html),
    warning = function(w) { warned <<- c(warned, conditionMessage(w)); invokeRestart("muffleWarning") }
  )
}
above <- function(s) sub("<details.*$", "", s)
words_above <- function(s) {
  txt <- gsub("<[^>]+>", " ", above(s))
  txt <- sub("^.*fpa-stat-pop", "", txt)
  length(strsplit(trimws(txt), "\\s+")[[1]])
}
plain <- function(s) gsub("&#39;", "'", s, fixed = TRUE)

g <- data.frame(
  series_id = "src-ops_other__effectif",
  series_name = "effectif",
  source_id = "src-ops_other",
  target_line = "OPEX_OTHER",
  verdict = "Keep",
  tier = "watch",
  relation = "independent",
  lag_status = "ok",
  state_used = FALSE,
  state_proved = FALSE,
  state_failed = TRUE,
  state_stat = TRUE,
  state_configured = FALSE,
  evidence_r = 0.72,
  evidence_r_crit = 0.28,
  evidence_sig = TRUE,
  independence_r = 0.41,
  independence_status = "measured",
  n = 24L,
  line_n = 24L,
  line_from = "2025-01",
  line_to = "2026-12",
  causal_lag = 0L,
  permutation_rank = 0.01,
  permutation_iterations = 2000L,
  bottom_r = 0.33,
  bottom_n = 24L,
  bottom_from = "2025-01",
  bottom_to = "2026-12",
  bottom_lag = 0L,
  bottom_rank = 0.04,
  bottom_sig = TRUE,
  impact_eur = 1250000,
  impact_status = "engine",
  impact_reason = "Ecart calcule par le moteur",
  stringsAsFactors = FALSE
)
cm <- g
cm$series_id <- "src-ops_other__cout_moyen"
cm$series_name <- "cout_moyen"
grades <- rbind(g, cm)
per <- c("2026-10", "2026-11", "2026-12")
aligned <- rbind(
  data.frame(periode = per, date = paste0(per, "-01"), driver = c(100, 102, 104),
             target = c(400000, 410000, 420000), control = 1, driver_resid = c(1, -2, 3),
             target_resid = c(500, -800, -1200), series_id = g$series_id, stringsAsFactors = FALSE),
  data.frame(periode = per, date = paste0(per, "-01"), driver = c(1000, 1000, 1010),
             target = c(400000, 410000, 420000), control = 1, driver_resid = 0,
             target_resid = 0, series_id = cm$series_id, stringsAsFactors = FALSE)
)

check("month names read in words", identical(fpa_drv_month_txt("2026-11"), "novembre 2026"))
check("numbers keep a thousands space and two figures below one",
      identical(fpa_drv_num_txt(420000), "420 000") && identical(fpa_drv_num_txt(0.0432), "0,043") &&
        identical(fpa_drv_num_txt(104), "104"))
check("a worked pair never shows the same figure twice",
      !identical(fpa_drv_pair_txt(84.01, 84.03)[[1]], fpa_drv_pair_txt(84.01, 84.03)[[2]]))

line <- plain(html(fpa_drv_stat_modal(g, "line", NULL, aligned, grades)))
check("line title is the question", grepl("La série suit-elle sa ligne ?", line, fixed = TRUE))
check("line answer comes first and carries the r",
      regexpr("fpa-stat-answer", line) < regexpr("fpa-stat-example", line) &&
        grepl("0,72", above(line), fixed = TRUE))
check("line example uses the last two months of the data",
      grepl("novembre 2026", above(line), fixed = TRUE) && grepl("décembre 2026", above(line), fixed = TRUE) &&
        grepl("420 000", above(line), fixed = TRUE))
check("method sits in a closed fold", grepl("<details class=\"fpa-stat-how\">", line, fixed = TRUE) &&
        !grepl("<details class=\"fpa-stat-how\" open", line, fixed = TRUE) &&
        grepl("Comment c'est calculé", line, fixed = TRUE))
check("no jargon above the fold",
      !grepl("Pearson|résidu|régression|décalage", above(line)))
check("line pop-up stays near 80 words above the fold", words_above(line) <= 90L)

ind <- plain(html(fpa_drv_stat_modal(g, "indep", NULL, aligned, grades)))
check("independence title is the question", grepl("Apporte-t-elle plus que le volume ?", ind, fixed = TRUE))
check("independence example names the month and the gap to the volume",
      grepl("décembre 2026", above(ind), fixed = TRUE) && grepl("1 200", above(ind), fixed = TRUE))
check("independence keeps jargon in the fold",
      !grepl("régression|résidu", above(ind)) && grepl("régression", ind, fixed = TRUE))
check("independence stays near 80 words", words_above(ind) <= 90L)

res <- plain(html(fpa_drv_stat_modal(g, "result", NULL, aligned, grades)))
check("result title is the question", grepl("Pèse-t-elle sur le résultat ?", res, fixed = TRUE))
check("result answer gives the euro figure first",
      grepl("1 250 000", above(res), fixed = TRUE) && regexpr("1 250 000", res) < regexpr("<details", res))
check("result example is a worked +10 % month",
      grepl("décembre 2026", above(res), fixed = TRUE) && grepl("à 114 au lieu de 104", above(res), fixed = TRUE) &&
        grepl("625 000", above(res), fixed = TRUE))
check("result stays near 80 words", words_above(res) <= 90L)

forms <- data.frame(
  id = "f-pers", label = "Personnel", target = "LINE:OPEX_OTHER",
  factors = "effectif x cout_moyen", n = 24L, median_gap = 0.301, factor = 4.4261,
  verified = FALSE, tier = "a_revoir", note = "", stringsAsFactors = FALSE
)
form <- plain(html(fpa_drv_stat_modal(g, "formula", forms, aligned, grades)))
check("formula title is the question", grepl("La formule tient-elle ?", form, fixed = TRUE))
check("formula answer says no, with the gap and 100 € in plain words",
      grepl("Non. Sur vos 24 mois clos", form, fixed = TRUE) && grepl("30,1", above(form), fixed = TRUE) &&
        grepl("sur la ligne autres charges, la formule en trouve environ 23 €", above(form), fixed = TRUE))
check("line answers name the line with its article",
      grepl("la ligne autres charges monte aussi", above(line), fixed = TRUE))
check("formula example multiplies the factors of the latest month",
      grepl("décembre 2026", above(form), fixed = TRUE) && grepl("104 × 1 010", above(form), fixed = TRUE) &&
        grepl("105 040", above(form), fixed = TRUE) && grepl("420 000", above(form), fixed = TRUE))

check("a formula to review keeps the spec verdict", grepl("tant qu'elle n'est pas corrigée", above(form), fixed = TRUE))
usable <- forms
usable$tier <- "indicative"
uf <- plain(html(fpa_drv_stat_modal(g, "formula", usable, aligned, grades)))
check("an indicative formula answers in part and points to the switch",
      grepl("En partie. Sur vos 24 mois clos", above(uf), fixed = TRUE) &&
        grepl("sauf si vous l'activez ci-dessous", above(uf), fixed = TRUE) &&
        !grepl("tant qu'elle n'est pas corrigée", uf, fixed = TRUE))

zig <- aligned
zig$target[zig$series_id == g$series_id] <- c(400000, 430000, 420000)
zl <- plain(html(fpa_drv_stat_modal(g, "line", NULL, zig, grades)))
check("line example picks the latest month that moves the way the answer says",
      grepl("entre octobre 2026 et novembre 2026", above(zl), fixed = TRUE))

weak <- g
weak$evidence_r <- 0.45
wl <- plain(html(fpa_drv_stat_modal(weak, "line", NULL, zig, grades)))
check("a link under 0,6 shows the last month as it is, even when it moved the other way",
      grepl("entre novembre 2026 et décembre 2026", above(wl), fixed = TRUE))

uf_how <- sub("^.*<details", "", uf)
check("the fold quotes the cell as it reads, tier word included",
      grepl("La cellule affiche « indicative · 30,1 % »", uf_how, fixed = TRUE) &&
        !grepl("est écart", uf, fixed = TRUE))
check("the switch note says the series enter the calculation by choice",
      grepl("entrent dans le calcul, par votre choix", uf, fixed = TRUE) && !grepl("comme prouv", uf, fixed = TRUE))
chosen_g <- g
chosen_g$state_choice <- TRUE
chosen_g$state_proved <- TRUE
chosen_g$state_failed <- FALSE
chosen_f <- usable
chosen_f$chosen <- TRUE
chosen_f$verified <- TRUE
cf <- plain(html(fpa_drv_stat_modal(chosen_g, "formula", chosen_f, aligned, grades)))
check("switching the formula on keeps the same answer",
      grepl("En partie. Sur vos 24 mois clos", above(cf), fixed = TRUE))
proved_f <- forms
proved_f$verified <- TRUE
proved_f$median_gap <- 0.012
proved_f$tier <- "validee"
pg <- g
pg$state_failed <- FALSE
pg$state_proved <- TRUE
check("a proved formula cell carries its tier too",
      identical(fpa_drv_pillars(pg, proved_f)$formula$num, "validée · 1,2 %"))

flat <- aligned
flat$driver[flat$series_id == g$series_id] <- c(84, 84 + 1e-9, 84)
flat$driver_resid[flat$series_id == g$series_id] <- c(1e-6, 2e-6, 1e-6)
fl <- plain(html(fpa_drv_stat_modal(g, "line", NULL, flat, grades)))
check("a flat series says it stays, with no noise digits",
      grepl("effectif reste à 84,", above(fl), fixed = FALSE) || grepl("effectif reste à 84", above(fl), fixed = TRUE))
fi <- plain(html(fpa_drv_stat_modal(g, "indep", NULL, flat, grades)))
check("a residual that is only noise gives no example", !grepl("fpa-stat-example", fi, fixed = TRUE))

short <- forms
short$n <- 5L
sf <- plain(html(fpa_drv_stat_modal(g, "formula", short, aligned, grades)))
check("a formula with too few months says so first", grepl("5", above(sf), fixed = TRUE) &&
        !grepl("Non. Sur vos", sf, fixed = TRUE))

none <- plain(html(fpa_drv_stat_modal(g, "formula", NULL, aligned, grades)))
check("no declared formula still answers in plain words", grepl("fpa-stat-answer", none, fixed = TRUE))

bare <- plain(html(fpa_drv_stat_modal(g, "line")))
check("without the data the pop-up still answers, with no empty example box",
      grepl("fpa-stat-answer", bare, fixed = TRUE) && !grepl("fpa-stat-example", bare, fixed = TRUE))

check("no sentence warns about its arguments", !length(warned))
if (length(warned)) cat(unique(warned), sep = "\n")

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
