# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Drivers banner, legend and narrow cards in plain words, with no claim the data does not back.
# Run from the engine root: Rscript tests/check-drv-banner.R

`%||%` <- function(a, b) if (is.null(a)) b else a
root <- if (file.exists("app.R")) "." else ".."
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-driver-map.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-forecast.R"), encoding = "UTF-8")
suppressPackageStartupMessages(library(shiny))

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
plain <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", " ", gsub("&#39;", "'", x, fixed = TRUE)))

row <- function(id, name, tier, used, failed = FALSE, proved = FALSE, relation = "independent") {
  data.frame(
    series_id = id, series_name = name, source_id = "src-a", target_line = "REV",
    verdict = "Keep", relation = relation, tier = tier,
    state_used = used, state_failed = failed, state_proved = proved, state_stat = TRUE,
    state_configured = TRUE, evidence_r = 0.9, evidence_sig = TRUE, permutation_rank = 0,
    lag_status = "", independence_status = "not_available", independence_r = NA,
    bottom_r = NA, bottom_rank = NA, bottom_sig = FALSE, n = 11, causal_lag = 0,
    saved_verdict = "", stringsAsFactors = FALSE
  )
}
grades <- rbind(
  row("a", "quantite", "mechanism", TRUE, relation = "part_whole"),
  row("b", "prix", "mechanism", TRUE, failed = TRUE, relation = "part_whole"),
  row("c", "kwh", "confirmed", TRUE),
  row("d", "tonnes", "confirmed", FALSE),
  row("e", "headcount", "watch", FALSE)
)
forms <- data.frame(
  target = "LINE:REV", factors = "quantite x prix", n = 11, median_gap = 0.774,
  verified = FALSE, tier = "a_revoir", stringsAsFactors = FALSE
)

hero_all <- plain(html(fpa_shiny_driver_hero(grades, forms, 2L, 5L, c(`src-a` = "volumes.csv"))))
hero <- sub("Revenir à Cartographie.*$", "", hero_all)
check("the hover words no longer claim a checked formula or a kept series",
      !grepl("par une formule vérifiée sur les comptes", hero_all, fixed = TRUE) &&
        !grepl("Elle est retenue pour la prévision", hero_all, fixed = TRUE))
check("the calculation tile no longer claims a checked formula",
      !grepl("formule vérifiée", hero, fixed = TRUE) && grepl("Le tableau dit si ce calcul retrouve vos comptes", hero, fixed = TRUE))
check("the evidence tile no longer says they all enter the forecast",
      !grepl("Elles entrent dans la prévision", hero, fixed = TRUE) && grepl("« Dans le calcul » dit lesquelles la prévision lit", hero, fixed = TRUE))
check("the lead counts the series the forecast uses", grepl("La prévision se sert aujourd'hui de 2 séries : quantite · volumes.csv, kwh · volumes.csv.", hero, fixed = TRUE))
one <- plain(html(fpa_shiny_driver_lead(grades[grades$series_id %in% c("a", "e"), ], forms)))
check("one series reads in the singular", grepl("se sert aujourd'hui d'une série : quantite.", one, fixed = TRUE))
check("the formula to decide reads in plain words", grepl("s'éloigne de vos comptes de 77,4 % sur un mois typique", hero, fixed = TRUE))
check("no median and no correlation in the banner", !grepl("médiane|corrélation", hero))
intro <- fpa_screen("drv_hero_intro")
check("the intro stays short", length(strsplit(intro, "\\s+")[[1]]) <= 55L)

work <- html(fpa_shiny_driver_work(grades, list(), "", forms))
wp <- plain(work)
check("the legend uses the pop-up answer words",
      all(vapply(c("oui, par construction", "un peu, trop peu pour compter", "fort, mais à l'envers", "pas mesurable", "votre choix"),
                 function(w) grepl(w, wp, fixed = TRUE), logical(1))) && !grepl("échoué", wp, fixed = TRUE))
check("the click hint says what opens", grepl("la question, la réponse et un mois d'exemple s'ouvrent", wp, fixed = TRUE))
check("the column legend explains Encore lue", grepl("Encore lue, vous l'avez écartée mais la prévision la lit encore", wp, fixed = TRUE))
check("no jargon left in the work section", !grepl("corrélation|décalage|médiane", wp))
labels <- regmatches(work, gregexpr('data-label="[^"]+"', work))[[1]]
check("narrow cards print the four questions",
      all(c('data-label="La formule tient-elle ?"', 'data-label="La série suit-elle sa ligne ?"',
            'data-label="Apporte-t-elle plus que le volume ?"', 'data-label="Pèse-t-elle sur le résultat ?"') %in% labels))
check("the wide header keeps the short column names", grepl(">Suit sa ligne<", work, fixed = TRUE))

warned <- character()
withCallingHandlers({
  for (k in c("drv_lead_uses", "drv_lead_uses_one", "drv_lead_proves", "drv_lead_choice_failed")) {
    raw <- fpa_copy[[k]][["fr"]]
    n <- lengths(regmatches(raw, gregexpr("%s", raw, fixed = TRUE)))
    do.call(fpa_screen, c(list(k), as.list(rep("1", n))))
  }
}, warning = function(w) { warned <<- c(warned, conditionMessage(w)); invokeRestart("muffleWarning") })
check("no banner sentence warns about its arguments", !length(warned))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
