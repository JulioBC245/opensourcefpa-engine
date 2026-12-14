# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Drivers "Votre avis" table: one proof, three tests, one overall reading per series.
# Run from the opensourcefpa-engine root: Rscript tests/check-driver-work-table.R

`%||%` <- function(a, b) if (is.null(a)) b else a
root <- if (file.exists("app.R")) "." else ".."
source(file.path(root, "tests", "helpers.R"), encoding = "UTF-8")
suppressPackageStartupMessages(library(shiny))
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-driver-map.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-driver-grade.R"), encoding = "UTF-8")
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
html <- function(x) as.character(htmltools::renderTags(x)$html)
count <- function(pattern, s) lengths(regmatches(s, gregexpr(pattern, s, fixed = TRUE)))

mini <- data.frame(
  series_name = c("prix", "quantite"),
  state_used = c(TRUE, TRUE),
  state_failed = c(TRUE, FALSE),
  state_proved = c(FALSE, TRUE),
  state_stat = c(FALSE, TRUE),
  stringsAsFactors = FALSE
)
mini_html <- html(fpa_shiny_driver_lead(mini, NULL))
mini_first <- regmatches(mini_html, regexpr("<p>[^<]*</p>", mini_html))
check("failed formula stays out of the forecast sentence",
      grepl("quantite", mini_first, fixed = TRUE) && !grepl("prix", mini_first, fixed = TRUE))
only_failed <- mini
only_failed$state_proved <- c(FALSE, FALSE)
only_failed <- only_failed[1, , drop = FALSE]
check("only failed formulas get their own sentence",
      grepl("Aucune série n’est à Oui dans la colonne", html(fpa_shiny_driver_lead(only_failed, NULL)), fixed = TRUE))

pill_row <- function(used, proved, failed, verdict, saved = "") {
  data.frame(
    verdict = verdict, saved_verdict = saved,
    state_used = used, state_proved = proved, state_failed = failed,
    stringsAsFactors = FALSE
  )
}
yes_keep <- fpa_shiny_calc_pill(pill_row(TRUE, TRUE, FALSE, "Keep"))
check("a verified formula the forecast reads is Oui", identical(yes_keep$kind, "yes") && identical(yes_keep$label, "Oui"))
yes_reject <- fpa_shiny_calc_pill(pill_row(TRUE, TRUE, FALSE, "Keep", "Reject"))
check("a saved Ecarter on a verified formula stays Oui",
      identical(yes_reject$kind, "yes") && grepl("formule vérifiée", yes_reject$tip, fixed = TRUE))
open_call <- fpa_shiny_calc_pill(pill_row(TRUE, FALSE, TRUE, "Keep"))
check("an unsaved failed formula is A trancher, not Oui",
      identical(open_call$kind, "mid") && identical(open_call$label, "À trancher") && !identical(open_call$label, "Oui"))
saved_keep <- fpa_shiny_calc_pill(pill_row(TRUE, FALSE, TRUE, "Keep", "Keep"))
check("a saved Garder on a series the forecast reads becomes Oui",
      identical(saved_keep$kind, "yes") && identical(saved_keep$label, "Oui"))
saved_out <- fpa_shiny_calc_pill(pill_row(FALSE, FALSE, FALSE, "Reject", "Reject"))
check("a saved Ecarter the forecast does not read is Non",
      identical(saved_out$kind, "no") && identical(saved_out$label, "Non"))
engine_reject <- fpa_shiny_calc_pill(pill_row(TRUE, FALSE, FALSE, "Reject"))
check("an engine Ecarter the forecast still reads does not claim a saved call",
      identical(engine_reject$kind, "still") && identical(engine_reject$label, "Encore lue") &&
        grepl("proposition du moteur", engine_reject$tip, fixed = TRUE))
saved_reject_read <- fpa_shiny_calc_pill(pill_row(TRUE, FALSE, FALSE, "Keep", "Reject"))
check("a saved Ecarter the forecast still reads says the call was saved",
      identical(saved_reject_read$kind, "still") && grepl("Vous avez écarté", saved_reject_read$tip, fixed = TRUE))
possible <- fpa_shiny_calc_pill(pill_row(TRUE, FALSE, FALSE, "Optional"))
check("Possible stays its own word",
      identical(possible$kind, "mid") && identical(possible$label, "Possible") &&
        !identical(possible$label, "Oui") && !identical(possible$label, "Non"))
kept_unread <- fpa_shiny_calc_pill(pill_row(FALSE, FALSE, FALSE, "Optional", "Keep"))
check("a saved Garder the forecast does not read stays Non",
      identical(kept_unread$kind, "no") && grepl("Gardé", kept_unread$tip, fixed = TRUE))

one_series <- data.frame(
  series_id = "s1", series_name = "prix", target_line = "REV",
  tier = "watch", verdict = "Keep", relation = "", flag = "", lag_status = "",
  state_used = TRUE, state_proved = FALSE, state_failed = TRUE, state_stat = FALSE,
  state_configured = FALSE, evidence_r = NA_real_, permutation_rank = NA_real_,
  independence_r = NA_real_, bottom_r = NA_real_, bottom_rank = NA_real_,
  stringsAsFactors = FALSE
)
one_page <- html(fpa_shiny_driver_work(one_series, list(), "", NULL))
check("one series shows the calculation column as A trancher",
      grepl("Dans le calcul", one_page, fixed = TRUE) &&
        grepl("fpa-calc is-mid", one_page, fixed = TRUE) &&
        grepl("fpa-calc-leg", one_page, fixed = TRUE) &&
        !grepl("Reject|Optional", one_page))
one_kept <- one_series
one_kept$saved_verdict <- "Keep"
kept_page <- html(fpa_shiny_driver_work(one_kept, list(), "", NULL))
check("saving Garder on that series turns the pill to Oui",
      grepl("fpa-calc is-yes", kept_page, fixed = TRUE) &&
        grepl("aria-label=\"Oui\"", kept_page, fixed = TRUE))

opt <- fpa_skip_if_no_optional_data("driver work table checks")
work <- file.path(opt, "work", "drivers")
grades <- utils::read.csv(file.path(work, "driver-grades.csv"), stringsAsFactors = FALSE)
formulas <- utils::read.csv(file.path(work, "formula-checks.csv"), stringsAsFactors = FALSE)
grades <- fpa_driver_state(grades, formulas, NULL)
check(sprintf("hotel grades and formulas load (%d series, %d formulas)", nrow(grades), nrow(formulas)),
      nrow(grades) == 8L && nrow(formulas) >= 1L)

row_of <- function(name) grades[grades$series_name == name, , drop = FALSE]
expect <- list(
  capacite          = list(st = c("pass", "na", "na", "na"),             kind = "proved", np = 0L, run = 0L),
  taux_utilisation  = list(st = c("pass", "expected", "pass", "pass"),   kind = "proved", np = 2L, run = 2L),
  tarif             = list(st = c("pass", "expected", "pass", "pass"),   kind = "proved", np = 2L, run = 2L),
  nuitees_vendues   = list(st = c("pass", "expected", "na", "pass"),     kind = "proved", np = 1L, run = 1L),
  effectif          = list(st = c("fail", "fail", "pass", "pass"),       kind = "decide", np = 2L, run = 3L),
  cout_moyen        = list(st = c("fail", "fail", "pass", "fail"),       kind = "decide", np = 1L, run = 3L),
  temperature_c     = list(st = c("na", "fail", "fail", "fail"),         kind = "none",   np = 0L, run = 3L),
  precipitations_mm = list(st = c("na", "fail", "fail", "fail"),         kind = "none",   np = 0L, run = 3L)
)
for (nm in names(expect)) {
  g <- row_of(nm)
  p <- fpa_drv_pillars(g, formulas)
  b <- fpa_drv_bilan(g, p)
  got <- c(p$formula$state, p$line$state, p$indep$state, p$result$state)
  ex <- expect[[nm]]
  check(sprintf("%s: proof and tests read %s", nm, paste(ex$st, collapse = "/")), identical(got, ex$st))
  check(sprintf("%s: overall %s, %d passed of %d measured", nm, ex$kind, ex$np, ex$run),
        identical(b$kind, ex$kind) && b$np == ex$np && b$run == ex$run)
}

eff <- fpa_drv_pillars(row_of("effectif"), formulas)
check("effectif: line cross explains the reverse direction", grepl("la ligne bouge avant la série", eff$line$tip, fixed = TRUE))
check("effectif: formula tip names the payroll formula and its 26,6 % gap",
      grepl("masse salariale = effectif", eff$formula$tip, fixed = TRUE) && grepl("26,6 %", eff$formula$tip, fixed = TRUE))
tar <- fpa_drv_pillars(row_of("tarif"), formulas)
check("tarif: formula tip says no gap on 37 months", grepl("37 mois clos", tar$formula$tip, fixed = TRUE) && grepl("sans écart", tar$formula$tip, fixed = TRUE))
check("tarif: the result cell gives the euro or says none is available",
      grepl("\u20ac", tar$result$num, fixed = TRUE) || identical(tar$result$num, "Aucun euro disponible"))
check("tarif: the result tip still carries the engine r (0,69)", grepl("0,69", tar$result$tip, fixed = TRUE))
tmp <- fpa_drv_pillars(row_of("temperature_c"), formulas)
check("température: result fail says chance does as well (rank 95,8 %)", grepl("95,8 %", tmp$result$tip, fixed = TRUE) && grepl("hasard fait aussi bien", tmp$result$tip, fixed = TRUE))

all_tips <- unlist(lapply(seq_len(nrow(grades)), function(i) {
  p <- fpa_drv_pillars(grades[i, , drop = FALSE], formulas)
  c(vapply(p, function(x) x$tip, ""), fpa_drv_bilan(grades[i, , drop = FALSE], p)$tip)
}))
check("every tooltip is a full sentence with no literal %% or %s",
      all(nzchar(all_tips)) && !any(grepl("%%|%s", all_tips)) && all(grepl("[.]$", all_tips)))

full <- html(fpa_shiny_driver_work(grades, list(), "src-ops_other__effectif", formulas))
check("table: two header rows with the proof band and the tests band",
      grepl("Preuve comptable", full, fixed = TRUE) && grepl("Trois tests sur l&#39;historique|Trois tests sur l'historique", full))
check("table: 8 body rows, one marked as open", count("class=\"fpa-w-check\"", full) == 9L && count("class=\"is-on\"", full) == 1L)
check("table: 32 icons with a tooltip (4 per series)", count("class=\"fpa-pil is-", full) == 32L)
check("table: no raw engine words on screen", !grepl("refused_reverse|part_whole|Reject|Optional|statistically", full))
check("table: legend shows the four shapes", count("fpa-w-leg\"", full) == 4L)
check("table: the calculation column and its legend are present",
      grepl("Dans le calcul", full, fixed = TRUE) && grepl("fpa-calc-leg", full, fixed = TRUE))
check("unsaved formula gaps stay À trancher", count("fpa-bil is-decide", full) == 2L)

called <- list(
  list(series_id = as.character(row_of("effectif")$series_id[[1]]), verdict = "Keep"),
  list(series_id = as.character(row_of("cout_moyen")$series_id[[1]]), verdict = "Reject")
)
settled <- html(fpa_shiny_driver_work(fpa_shiny_apply_confirmations(grades, called), called, "", formulas))
check("a saved call on a failed formula keeps the engine badge",
      count("fpa-bil is-decide", settled) == 2L &&
        !grepl("fpa-bil is-called", settled, fixed = TRUE) &&
        grepl("Votre avis : Gardé", settled, fixed = TRUE) &&
        grepl("Votre avis : Écarté", settled, fixed = TRUE) &&
        grepl(">À trancher<", settled, fixed = TRUE))
check("the engine tip stays while the saved call is only the avis line",
      grepl("s&#39;écarte des comptes", settled) &&
        !grepl("cet avis est enregistré.", settled, fixed = TRUE))

lead_open <- html(fpa_shiny_driver_lead(grades, formulas))
check("before any call, the failed formula is still an open choice",
      grepl("Il vous reste", lead_open, fixed = TRUE) && grepl("s'écarte des comptes", lead_open, fixed = TRUE))
lead_pay <- html(fpa_shiny_driver_lead(fpa_shiny_apply_confirmations(grades, called), formulas))
check("calls on both payroll series drop that formula from the open list",
      !grepl("s'écarte des comptes", lead_pay, fixed = TRUE) && grepl("2 séries", lead_pay, fixed = TRUE))
every <- lapply(seq_len(nrow(grades)), function(i) {
  list(series_id = as.character(grades$series_id[[i]]), verdict = "Keep")
})
lead_all <- html(fpa_shiny_driver_lead(fpa_shiny_apply_confirmations(grades, every), formulas))
check("when every series has a call, nothing is left to decide",
      grepl("Il ne reste rien à trancher", lead_all, fixed = TRUE) &&
        !grepl("Il vous reste", lead_all, fixed = TRUE))

one <- html(fpa_shiny_driver_work(grades[1, , drop = FALSE], list(), "", formulas))
check("table: renders with a single series", count("class=\"fpa-pil is-", one) == 4L)
empty <- html(fpa_shiny_driver_work(grades[0, , drop = FALSE], list(), "", formulas))
check("table: empty load shows a sentence, not an error", grepl("Pas encore de séries", empty, fixed = TRUE))
nof <- html(fpa_shiny_driver_work(fpa_driver_state(utils::read.csv(file.path(work, "driver-grades.csv"), stringsAsFactors = FALSE), NULL, NULL), list(), "", NULL))
check("table: renders with no declared formula (every proof reads not measured)", count("fpa-pil is-na", nof) >= 8L)

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
