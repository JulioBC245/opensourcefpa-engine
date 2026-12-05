# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# A series whose declared formula misses the accounts leaves the forecast sentence.
# The badge stays the engine verdict until the owner saves a new call.
# Run from the opensourcefpa-engine root: Rscript tests/check-driver-sentence.R

`%||%` <- function(a, b) if (is.null(a)) b else a
root <- if (file.exists("app.R")) "." else ".."
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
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

grades <- data.frame(
  series_id = c("src__prix", "src__tarif", "src__tonnes"),
  series_name = c("prix", "tarif", "tonnes"),
  target_line = c("REV", "REV", "REV"),
  verdict = c("Optional", "Keep", "Optional"),
  relation = c("independent", "independent", "independent"),
  tier = c("watch", "confirmed", "watch"),
  state_used = c(TRUE, TRUE, TRUE),
  state_failed = c(TRUE, FALSE, TRUE),
  state_proved = c(FALSE, TRUE, FALSE),
  state_stat = c(FALSE, TRUE, FALSE),
  state_configured = c(TRUE, TRUE, TRUE),
  evidence_r = c(0.26, 0.94, NA),
  evidence_sig = c(FALSE, TRUE, FALSE),
  permutation_rank = c(1, 0, NA),
  lag_status = c("", "", ""),
  independence_status = c("not_available", "not_available", "not_available"),
  independence_r = c(0.17, NA, NA),
  bottom_r = c(NA, NA, NA),
  bottom_rank = c(NA, NA, NA),
  bottom_sig = c(FALSE, FALSE, FALSE),
  n = c(10, 10, 10),
  causal_lag = c(0, 0, NA),
  stringsAsFactors = FALSE
)

lead <- html(fpa_shiny_driver_lead(grades, NULL))
uses <- regmatches(lead, regexpr("La prévision se sert de [^<]+", lead))
check("prix and tonnes leave the forecast sentence",
      length(uses) == 1L && !grepl("prix", uses, fixed = TRUE) && !grepl("tonnes", uses, fixed = TRUE))
check("a series whose formula holds stays in the sentence",
      length(uses) == 1L && grepl("tarif", uses, fixed = TRUE))

old <- list(list(series_id = "src__prix", verdict = "Keep"))
shown <- html(fpa_shiny_driver_work(fpa_shiny_apply_confirmations(grades, old), old, "", NULL))
check("an earlier Garder leaves the engine badge",
      grepl("À trancher", shown, fixed = TRUE) && !grepl(">Garder<", shown, fixed = TRUE) &&
        grepl("Votre avis : Garder", shown, fixed = TRUE))

fresh <- list(list(series_id = "src__prix", verdict = "Keep", overrides_badge = TRUE))
again <- html(fpa_shiny_driver_work(fpa_shiny_apply_confirmations(grades, fresh), fresh, "", NULL))
n_tag <- function(pattern, s) lengths(regmatches(s, gregexpr(pattern, s, fixed = TRUE)))
check("a new save replaces the engine badge",
      n_tag("fpa-bil is-called", again) == 1L && n_tag(">Garder<", again) == 1L &&
        n_tag("fpa-bil is-decide", again) == 1L)

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
