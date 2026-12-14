# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# The Drivers banner lists exactly the series the « Dans le calcul » column marks Oui.
# Run from the engine root: Rscript tests/check-drv-one-rule.R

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
plain <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", " ", gsub("&#39;", "'", as.character(htmltools::renderTags(x)$html), fixed = TRUE)))

row <- function(id, name, used, failed = FALSE, proved = FALSE, saved = "", verdict = "Keep", line = "REV") {
  data.frame(
    series_id = id, series_name = name, source_id = "", target_line = line,
    verdict = verdict, relation = "independent", tier = "confirmed",
    state_used = used, state_failed = failed, state_proved = proved, state_stat = TRUE,
    state_configured = TRUE, evidence_r = 0.9, evidence_sig = TRUE, permutation_rank = 0,
    lag_status = "", independence_status = "not_available", independence_r = NA,
    bottom_r = NA, bottom_rank = NA, bottom_sig = FALSE, n = 11, causal_lag = 0,
    saved_verdict = saved, stringsAsFactors = FALSE
  )
}
lead <- function(g) plain(fpa_shiny_driver_lead(g, NULL))
oui <- function(g) unique(as.character(g$series_name[fpa_shiny_calc_used(g)]))
named <- function(txt) {
  m <- regmatches(txt, regexpr("(séries|série) : [^.]+\\.", txt))
  if (!length(m)) return(character())
  strsplit(sub("^(séries|série) : ", "", sub("\\.$", "", m)), ", ", fixed = TRUE)[[1]]
}

grades <- rbind(
  row("a", "quantite", TRUE),
  row("b", "prix", TRUE, failed = TRUE, saved = "Keep"),
  row("c", "capacite", TRUE, failed = TRUE),
  row("d", "kwh", FALSE, proved = TRUE),
  row("e", "tonnes", TRUE, saved = "Reject"),
  row("f", "headcount", FALSE),
  row("g", "quantite", TRUE, line = "COGS")
)
txt <- lead(grades)
check("a kept series whose formula misses the books is Oui and named", "prix" %in% oui(grades) && "prix" %in% named(txt))
check("a failed series with no decision is not Oui and not named", !"capacite" %in% oui(grades) && !"capacite" %in% named(txt))
check("a series a formula proves is Oui and named", "kwh" %in% oui(grades) && "kwh" %in% named(txt))
check("a series you set aside that is still read is not named", !"tonnes" %in% oui(grades) && !"tonnes" %in% named(txt))
check("a series on two lines is named once", sum(named(txt) == "quantite") == 1L)
check("banner names equal the Oui rows", setequal(named(txt), oui(grades)))
check("the count equals the Oui series", grepl(sprintf("se sert aujourd'hui de %d séries", length(oui(grades))), txt, fixed = TRUE))

one <- grades[grades$series_id %in% c("b", "f"), ]
check("one Oui reads in the singular", grepl("d'une série : prix.", lead(one), fixed = TRUE))
open <- grades[grades$series_id %in% c("c", "e", "f"), ]
check("no Oui while the forecast still reads a series says so",
      grepl("Aucune série n’est à Oui dans la colonne « Dans le calcul »", lead(open), fixed = TRUE) && !length(oui(open)))
none <- grades[grades$series_id == "f", ]
check("nothing read keeps the no-series sentence", grepl("ne se sert d'aucune série", lead(none), fixed = TRUE))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
