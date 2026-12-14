# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Formula tolerance: validée, utilisable, indicative, à revoir; the
# analyst's choice; the constant-ratio unit hint; the report assumptions.
# Run from the opensourcefpa-engine root: Rscript tests/check-formula-tolerance.R

`%||%` <- function(a, b) if (is.null(a)) b else a
root <- if (file.exists("app.R")) "." else ".."
suppressPackageStartupMessages(library(shiny))
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-driver-map.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-driver-grade.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-forecast.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-report.R"), encoding = "UTF-8")
if (!exists("fpa_segment_kind", mode = "function")) fpa_segment_kind <- function(config, col) "count"

exprs <- parse(file.path(root, "app.R"), encoding = "UTF-8")
for (e in exprs) {
  if (!is.call(e) || !identical(as.character(e[[1]]), "<-") || !is.name(e[[2]])) next
  rhs <- e[[3]]
  if (is.call(rhs) && (identical(rhs[[1]], as.name("function")) || identical(rhs[[1]], as.name("new.env")))) eval(e, globalenv())
}

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

set.seed(7)
n <- 11L
a <- 100 + 1:n * 3
b <- 2 + (1:n %% 3) / 10
prod <- a * b
noise <- c(0.95, 1.21, 0.88, 1.18, 0.9, 1.15, 0.86, 1.2, 0.92, 1.17, 0.89)
monthly <- list(s_a = a, s_b = b, s_t1 = prod * 1.01, s_t2 = prod * 1.10, s_t3 = prod * 1.10 * noise,
                s_t4 = prod * 1.30 * noise, s_t5 = prod * 4.4261, s_few = c(prod[1:5] * 1.5, rep(NA, 6)))
names_of <- c(s_a = "a", s_b = "b", s_t1 = "t1", s_t2 = "t2", s_t3 = "t3", s_t4 = "t4", s_t5 = "t5", s_few = "few")
form <- function(id, target) list(id = id, label = id, target = target, factors = list("a", "b"))
config <- list(driver_formulas = list(form("f1", "t1"), form("f2", "t2"), form("f3", "t3"),
                                      form("f4", "t4"), form("f5", "t5"), form("ffew", "few")))
keys <- sprintf("2026-%02d", 1:n)
run <- function(cfg) fpa_driver_check_formulas(cfg, monthly, names_of, list(), keys)
f <- run(config)
row <- function(id, df = f) df[df$id == id, , drop = FALSE]

check("1 % gap is validée and drives", identical(row("f1")$tier, "validee") && isTRUE(row("f1")$verified) && isTRUE(row("f1")$auto))
check("a stable 10 % gap is usable, drives, and keeps its ratio for display",
  identical(row("f2")$tier, "recalee") && isTRUE(row("f2")$stable) && isTRUE(row("f2")$verified) && abs(row("f2")$factor - 1.10) < 1e-9)
check("an unstable 10 % gap does not drive",
  isFALSE(row("f3")$stable) && isFALSE(row("f3")$verified) && grepl("instable|moves", row("f3")$note))
check("a 15 to 40 % gap is indicative and does not drive", identical(row("f4")$tier, "indicative") && isFALSE(row("f4")$verified))
check("a 77 % constant gap is à revoir with a unit hint",
  identical(row("f5")$tier, "a_revoir") && isFALSE(row("f5")$verified) && isTRUE(row("f5")$unit_hint) && abs(row("f5")$factor - 4.4261) < 1e-6)
check("fewer than 8 months never drives, even when chosen",
  isFALSE(run(modifyList(config, list(formula_choices = "ffew"))) [6, "verified"]))

g <- run(modifyList(config, list(formula_choices = c("f4", "f5"))))
check("a chosen indicative formula drives as the analyst's choice",
  isTRUE(row("f4", g)$verified) && isTRUE(row("f4", g)$analyst_choice) && isFALSE(row("f4", g)$auto))
check("a chosen à revoir formula can still be switched on", isTRUE(row("f5", g)$analyst_choice))
check("choosing does not touch the formulas that drive on their own",
  identical(g$verified[g$id %in% c("f1", "f2", "f3")], f$verified[f$id %in% c("f1", "f2", "f3")]))

tight <- run(modifyList(config, list(driver_formula_tolerance = list(validated = 0.12))))
check("thresholds come from config, in share or in percent",
  identical(row("f2", tight)$tier, "validee") &&
    identical(fpa_formula_tolerance(list(driver_formula_tolerance = list(indicative = 50)))$indicative, 0.5))

tmp <- tempfile("fpa-choices-")
dir.create(file.path(tmp, "config"), recursive = TRUE)
cp <- file.path(tmp, "fpa-config.json")
path <- fpa_formula_choices_path(cp)
check("the choices file sits in config next to the decisions", identical(normalizePath(dirname(path), winslash = "/"), normalizePath(file.path(tmp, "config"), winslash = "/")) && identical(basename(path), "formula-choices.json"))
invisible(fpa_formula_choices_write(path, fpa_formula_choices_set(character(), "f4", TRUE)))
check("a saved choice reads back", identical(fpa_formula_choices_read(path), "f4"))
invisible(fpa_formula_choices_write(path, fpa_formula_choices_set(fpa_formula_choices_read(path), "f4", FALSE)))
check("switching off removes it", length(fpa_formula_choices_read(path)) == 0L)
writeLines("[\"f5\", \"f5\", \"\"]", path)
check("a hand-written array is accepted and cleaned", identical(fpa_formula_choices_read(path), "f5"))
writeLines("{ broken", path)
check("a broken file reads as no choice", length(fpa_formula_choices_read(path)) == 0L)

grades <- data.frame(series_name = c("a", "b", "t4", "zz"), relation = "independent", evidence_class = "", stringsAsFactors = FALSE)
st <- fpa_driver_state(grades, g, list())
check("factors of a chosen formula carry the choice tag, not a failure",
  identical(st$state_choice, c(FALSE, FALSE, TRUE, FALSE)) && !any(st$state_failed[st$state_choice]))
st_old <- fpa_driver_state(grades, f[, c("id", "target", "factors", "verified")], list())
check("an older formula file without the new columns still reads", all(st_old$state_choice == FALSE))

as <- fpa_shiny_formula_assumptions(g)
check("the report lists each chosen formula once", length(as) == 2L && all(grepl("choix de l'analyste", as)))
html <- fpa_rep_html(list(), list(title = "R", assumptions = c(as, as[[1]]), assumptions_title = "Hypothèses retenues"))
check("the report prints one Hypothèses retenues section",
  lengths(regmatches(html, gregexpr("Hypothèses retenues", html, fixed = TRUE))) == 1L &&
    lengths(regmatches(html, gregexpr("<li>", html, fixed = TRUE))) == 2L)

tip <- fpa_shiny_formula_tier_sentence(row("f5"), "T5 = A × B")
check("the à revoir tip says high gap and points at the unit", grepl("Écart élevé", tip) && grepl("4,43 fois", tip))
check("the choice sentence matches the agreed wording",
  identical(sprintf(fpa_copy$drv_pil_form_choice[["fr"]], "30,0", 11), "Utilisée par choix, écart de 30,0 % sur 11 mois. Gardez-la à l'œil."))

customer <- c(unlist(fpa_copy$drv_formula_switch_note_on), unlist(fpa_copy$drv_pil_form_recal),
              unlist(fpa_copy$loc_formula_recalee), unlist(fpa_copy$drv_pil_form_unstable), unlist(fpa_copy$drv_ftier_recalee),
              unlist(fpa_copy[names(fpa_copy) == "drv_stat_formula_bar"][[1]]))
check("no customer text names the choices file", !any(grepl("formula-choices|config/", customer)))
check("no customer text says the ratio corrects the formula",
  !any(grepl("corrige|recalée|recalibrat|corrects", customer)) && grepl("affiché pour information", fpa_copy$drv_pil_form_recal[["fr"]], fixed = TRUE))
check("the switch note keeps the choice in plain words",
  grepl("Votre choix est gardé pour les prochains calculs.", fpa_copy$drv_formula_switch_note_on[["fr"]], fixed = TRUE))

chosen_row <- data.frame(series_name = "t4", target_line = "OPEX_OTHER", state_choice = TRUE, state_proved = TRUE,
                         state_failed = FALSE, state_used = TRUE, evidence_r = NA_real_, independence_r = NA_real_,
                         independence_status = "not_available", relation = "part_whole", lag_status = "", stringsAsFactors = FALSE)
pil <- fpa_drv_pillars(chosen_row, g)
check("a switched-on formula cell shows its tier with the gap", identical(pil$formula$state, "choice") && grepl("^indicative · ", pil$formula$num))
bil <- fpa_drv_bilan(chosen_row, pil)
check("a series by choice reads Par choix, not Sans preuve", identical(bil$kind, "chosen") && identical(bil$label, "Par choix"))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
