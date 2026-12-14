# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Driver test cells say how strong a failed link is and whether its sign fits.
# Run from the opensourcefpa-engine root: Rscript tests/check-driver-graded.R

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
fpa_driver_oi_sign <- function(line) {
  if (line %in% c("REV", "OTHER_OP_INC")) return(1)
  if (line %in% c("COGS", "PAYROLL", "OPEX_OTHER", "D_A")) return(-1)
  NA_real_
}

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
html <- function(x) as.character(htmltools::renderTags(x)$html)

row <- function(ev_r, ind_r = NA_real_, b_r = NA_real_, sig = FALSE, rank = 0.3,
                lag = "suggested", line = "OPEX_OTHER", name = "effectif", src = "src-a") {
  data.frame(
    series_id = paste0(src, "__", name), source_id = src, series_name = name,
    target_line = line, verdict = "Reject", tier = "watch", relation = "independent",
    lag_status = lag, state_used = FALSE, state_proved = FALSE, state_failed = FALSE,
    state_stat = TRUE, state_configured = FALSE,
    evidence_r = ev_r, evidence_r_crit = 0.6, evidence_sig = sig,
    independence_r = ind_r, independence_status = if (is.finite(ind_r)) "measured" else "not_available",
    n = 11L, line_n = 11L, causal_lag = 0L, permutation_rank = rank,
    bottom_r = b_r, bottom_rank = 0.4, bottom_sig = FALSE,
    impact_eur = NA_real_, impact_status = "not_available", impact_reason = "",
    stringsAsFactors = FALSE
  )
}

check("grade: 0,2 is almost nothing", identical(fpa_drv_r_grade(0.2), "faint"))
check("grade: -0,25 is almost nothing whatever the sign", identical(fpa_drv_r_grade(-0.25), "faint"))
check("grade: 0,45 is a little", identical(fpa_drv_r_grade(0.45), "weak"))
check("grade: -0,58 is a little, the sign only counts above 0,6", identical(fpa_drv_r_grade(-0.58), "weak"))
check("grade: -0,73 against a positive rule is reversed", identical(fpa_drv_r_grade(-0.73, 1), "reversed"))
check("grade: -0,73 on a cost line read against the result is the expected sign", identical(fpa_drv_r_grade(-0.73, -1), "strong"))
check("grade: no rule means no reversed", identical(fpa_drv_r_grade(-0.9, NA_real_), "strong"))

faint <- fpa_drv_pillars(row(0.2, ind_r = 0.1), NULL)
check("line r 0,20: grey dashed state and plain sentence",
      identical(faint$line$state, "faint") && grepl("ne suit presque pas", faint$line$tip, fixed = TRUE))
check("indep r 0,10: almost nothing beyond volume",
      identical(faint$indep$state, "faint") && grepl("presque rien de plus que le volume", faint$indep$tip, fixed = TRUE))

weak <- fpa_drv_pillars(row(0.45, ind_r = 0.59), NULL)
check("line r 0,45: a little, too weak to count",
      identical(weak$line$state, "weak") && grepl("trop faiblement pour compter", weak$line$tip, fixed = TRUE))
check("indep r 0,59: a little, too weak",
      identical(weak$indep$state, "weak") && grepl("apporte un peu, trop faible pour compter", weak$indep$tip, fixed = TRUE))

rev <- fpa_drv_pillars(row(-0.68, ind_r = -0.70), NULL)
check("line r -0,68: amber triangle and the sign sentence",
      identical(rev$line$state, "reversed") && grepl("lien fort mais inversé, à vérifier", rev$line$tip, fixed = TRUE) &&
        grepl("sa ligne devrait monter aussi", rev$line$tip, fixed = TRUE))
check("indep r -0,70 that the engine passes on |r| is shown reversed, not passed",
      identical(rev$indep$state, "reversed"))

lagrev <- fpa_drv_pillars(row(-0.73, ind_r = -0.24, lag = "refused_reverse_causality", line = "REV", name = "prix"), NULL)
check("prix r -0,73 with reverse timing: reversed, and the timing is still said",
      identical(lagrev$line$state, "reversed") && grepl("la ligne qui entraîne la série", lagrev$line$tip, fixed = TRUE))
check("prix indep r -0,24: almost nothing", identical(lagrev$indep$state, "faint"))

clear <- fpa_drv_pillars(row(0.66, lag = "refused_reverse_causality", line = "REV", name = "prix"), NULL)
check("r 0,66 with the line moving first stays a red cross", identical(clear$line$state, "fail"))
strong <- fpa_drv_pillars(row(0.68, rank = 0.2), NULL)
check("r 0,68 with the right sign that chance matches stays a red cross",
      identical(strong$line$state, "fail") && grepl("le hasard fait aussi bien", strong$line$tip, fixed = TRUE))
good <- fpa_drv_pillars(row(0.9, sig = TRUE, rank = 0.001), NULL)
check("r 0,90 significant stays a pass", identical(good$line$state, "pass"))

res_cost <- fpa_drv_pillars(row(0.9, sig = TRUE, rank = 0.001, b_r = 0.75), NULL)
check("result r +0,75 on a cost line: reversed, the result should fall",
      identical(res_cost$result$state, "reversed") && grepl("le résultat devrait baisser", res_cost$result$tip, fixed = TRUE))
res_low <- fpa_drv_pillars(row(0.9, sig = TRUE, rank = 0.001, b_r = -0.4), NULL)
check("result r -0,40 on a cost line: a little", identical(res_low$result$state, "weak"))

b <- fpa_drv_bilan(row(-0.68, ind_r = 0.45), fpa_drv_pillars(row(-0.68, ind_r = 0.45), NULL))
check("bilan counts graded cells as measured, not passed", b$run == 2L && b$np == 0L)

forms <- data.frame(target = c("LINE:OPEX_OTHER", "LINE:REV"), factors = c("effectif x cout_moyen", "capacite x prix"),
                    verified = c(FALSE, FALSE), median_gap = c(0.301, 0.774), n = c(11L, 11L), stringsAsFactors = FALSE)
fr <- row(0.9, sig = TRUE, rank = 0.001); fr$state_failed <- TRUE
near <- fpa_drv_pillars(fr, forms)
check("formula gap 30,1 %: half circle, comes close without matching",
      identical(near$formula$state, "weak") && grepl("approche les comptes sans les redonner", near$formula$tip, fixed = TRUE) &&
        grepl("30,1 %", near$formula$tip, fixed = TRUE))
fp <- row(0.9, sig = TRUE, rank = 0.001, line = "REV", name = "prix"); fp$state_failed <- TRUE
far <- fpa_drv_pillars(fp, forms)
check("formula gap 77,4 %: clear fail, red cross", identical(far$formula$state, "fail"))
check("bilan still asks for a call on a near formula", identical(fpa_drv_bilan(fr, near)$kind, "decide"))
tiered <- forms; tiered$tier <- c("indicative", "a_revoir")
if (exists("fpa_shiny_formula_tier_sentence", mode = "function")) {
  check("an indicative formula shows the half circle with its tier word",
        identical(fpa_drv_pillars(fr, tiered)$formula$state, "weak") && grepl("indicative", fpa_drv_pillars(fr, tiered)$formula$num, fixed = TRUE))
  check("a formula to review stays a red cross", identical(fpa_drv_pillars(fp, tiered)$formula$state, "fail"))
}

twins <- rbind(row(0.2, name = "effectif", src = "src-a"), row(0.45, name = "effectif", src = "src-b"), row(0.3, name = "kwh", src = "src-a"))
page <- html(fpa_shiny_driver_work(twins, list(), "", NULL, c(`src-a` = "volumes.csv", `src-b` = "volumes 2026.csv")))
check("same name from two files shows each file under the name",
      grepl("fpa-w-src\">volumes.csv<", page, fixed = TRUE) && grepl("fpa-w-src\">volumes 2026.csv<", page, fixed = TRUE))
check("a name that appears once gets no file line", lengths(regmatches(page, gregexpr("fpa-w-src", page, fixed = TRUE))) == 2L)
check("the legend shows the three graded icons",
      grepl("presque rien", page, fixed = TRUE) && grepl("un peu, trop peu pour compter", page, fixed = TRUE) &&
        grepl("fort, mais à l", page, fixed = TRUE) && grepl("envers", page, fixed = TRUE))
check("each new icon draws", all(vapply(c("faint", "weak", "reversed"), function(s) grepl("<path|<circle", as.character(fpa_drv_pil_icon(s))), logical(1))))

tips <- unlist(lapply(list(faint, weak, rev, lagrev, res_cost, res_low, near), function(p) vapply(p, function(x) x$tip, "")))
check("every graded tooltip is a full sentence with no %% or %s left",
      all(nzchar(tips)) && !any(grepl("%%|%s", tips)) && all(grepl("[.]$", tips)))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
