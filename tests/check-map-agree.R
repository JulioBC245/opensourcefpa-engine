# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Carte des liens and the Dans le calcul column read the same flag, one card per series.
# Run from the opensourcefpa-engine root: Rscript tests/check-map-agree.R

`%||%` <- function(a, b) if (is.null(a)) b else a
root <- if (file.exists("app.R")) "." else ".."
suppressPackageStartupMessages(library(shiny))
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-driver-map.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-driver-grade.R"), encoding = "UTF-8")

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

row <- function(id, name, line, tier, verdict, saved, used, proved = FALSE, failed = FALSE, r = 0.8, euro = 1e6) {
  data.frame(
    series_id = id, series_name = name, target_line = line, tier = tier, flag = "",
    score = 0.7, independence_r = 0.5, independence_status = "measured",
    impact_eur = euro, impact_status = "fit", impact_reason = "",
    causal_lag = 0, lag_status = "chosen", evidence_r = r, evidence_sig = "TRUE", n = 11,
    relation = "independent", bottom_r = r, bottom_sig = "TRUE", bottom_n = 11,
    verdict = verdict, saved_verdict = saved,
    state_used = used, state_proved = proved, state_failed = failed,
    stringsAsFactors = FALSE
  )
}
grades <- rbind(
  row("s12__heures_machine", "heures_machine", "OPEX_OTHER", "confirmed", "Optional", "Keep", TRUE),
  row("s13__kwh", "kwh", "OPEX_OTHER", "confirmed", "Optional", "Keep", TRUE),
  row("s14__prix_matiere", "prix_matiere", "COGS", "watch", "Reject", "Reject", FALSE),
  row("s15__tonnes", "tonnes", "REV", "confirmed", "Optional", "Keep", FALSE, failed = TRUE),
  row("s11__quantite", "quantite", "REV", "mechanism", "Optional", "Keep", TRUE, proved = TRUE),
  row("s16__quantite", "quantite", "REV", "watch", "Needs more history", "", FALSE),
  row("s11__capacite", "capacite", "REV", "confirmed", "Optional", "Keep", TRUE, proved = TRUE),
  row("s16__capacite", "capacite", "REV", "watch", "Reject", "", FALSE),
  row("s11__tarif", "tarif", "REV", "watch", "Optional", "", FALSE)
)

table_oui <- unique(vapply(grades$series_name[vapply(seq_len(nrow(grades)), function(i) {
  identical(fpa_shiny_calc_pill(grades[i, , drop = FALSE])$kind, "yes")
}, logical(1))], fpa_shiny_bottom_label, character(1)))
check("the shared flag matches the pill row by row",
      identical(fpa_shiny_calc_used(grades), vapply(seq_len(nrow(grades)), function(i) identical(fpa_shiny_calc_pill(grades[i, , drop = FALSE])$kind, "yes"), logical(1))))

pick <- fpa_shiny_map_pick(grades)
check("one card per series name", nrow(pick) == length(unique(grades$series_name)) && !anyDuplicated(pick$series_name))
check("the read row wins over its unread twin", "s11__quantite" %in% pick$series_id && "s11__capacite" %in% pick$series_id)

out <- html(fpa_shiny_driver_map(grades, NULL))
cards <- regmatches(out, gregexpr("<g class=\"fpa-g-card[^\"]*\" data-id=\"[^\"]+\"", out))[[1]]
card_id <- sub(".*data-id=\"([^\"]+)\"", "\\1", cards)
card_idle <- grepl("is-idle", cards, fixed = TRUE)
name_of <- function(ids) vapply(grades$series_name[match(ids, grades$series_id)], fpa_shiny_bottom_label, character(1))
sharp <- sort(unname(name_of(card_id[!card_idle])))
faded <- sort(unname(name_of(card_id[card_idle])))
check("one card on the map per series", length(cards) == length(unique(grades$series_name)) && !anyDuplicated(card_id))
check("the sharp set equals the Oui set", identical(sharp, sort(table_oui)))
check("tonnes, kept but not read, is faded", "tonnes" %in% faded)
n_kept <- as.integer(sub(".*Séries retenues · ([0-9]+).*", "\\1", out))
check("Séries retenues counts the Oui rows", identical(n_kept, length(table_oui)))
foot <- regmatches(out, regexpr("Hors du calcul, cartes estompées : [^<]*", out))
check("the footer lists every faded series", length(foot) == 1L && all(vapply(faded, function(n) grepl(n, foot, fixed = TRUE), logical(1))))
check("the footer lists no series that is in the calculation", length(foot) == 1L && !any(vapply(table_oui, function(n) grepl(n, foot, fixed = TRUE), logical(1))))
check("the filter fades only cards out of the calculation", grepl(".fpa-g-card.is-idle:not(.is-on)", out, fixed = TRUE) && !grepl("data-tier='watch']:not(.is-on)", out, fixed = TRUE))

all_in <- grades[grades$series_name %in% c("heures_machine", "kwh"), , drop = FALSE]
out2 <- html(fpa_shiny_driver_map(all_in, NULL))
check("no filter and no footer when every series is in the calculation",
      !grepl("fpaGraphKept\"", out2, fixed = TRUE) && !grepl("Hors du calcul", out2, fixed = TRUE))

cat("MAP_AGREE pass=", pass, " fail=", fail, "\n", sep = "")
quit(status = if (fail == 0L) 0L else 1L)
