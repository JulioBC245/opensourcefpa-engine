# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Impact tab: every click on Calculer ce scénario ends on a visible answer that
# points at one scenario, and the results sit in their own panel.
# Run from the opensourcefpa-engine root: Rscript tests/check-impact-split.R

root <- if (file.exists("app.R")) "." else ".."
source(file.path(root, "tests", "helpers.R"), encoding = "UTF-8")
suppressPackageStartupMessages(library(shiny))
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
source(file.path(root, "R", "fpa-impact.R"), encoding = "UTF-8")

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
count <- function(s, pat) lengths(regmatches(s, gregexpr(pat, s, fixed = TRUE)))

a <- list(assum = list(dso = 0), lines = list(REV = 10))
b <- list(assum = list(dso = -7), lines = list(REV = 0))
entry <- function(d, gap) list(
  at = "2026-12-14 15:39:15", moves = "Chiffre d'affaires +10 %",
  cash_close = 114227150, cash_delta = gap, oi = 59876332, oi_fy = 59876332, oi_fy_delta = 9977929,
  oi_last = 1, oi_last_delta = 1, low = 111434104, low_month = "2026-01", under = 0,
  deltas = d
)
one <- fpa_shiny_scn_log_add(list(), entry(a, -14484091))
two <- fpa_shiny_scn_log_add(one$log, entry(b, 500))
dup <- fpa_shiny_scn_log_add(two$log, entry(a, -14484091))
check("a new scenario reports its place", isTRUE(two$added) && identical(two$index, 2L))
check("a repeated setting points at the scenario already there", !isTRUE(dup$added) && identical(dup$index, 1L))

lv <- list(ids = c("dso"), lines = c("REV"), keys = list())
page <- html(fpa_shiny_scn_log_ui(two$log, NULL, NULL, focus = 1L))
check("the focused scenario is marked once in the bars and once in the table",
  count(page, "fpa-scn-col is-click is-focus") == 1L && count(page, "class=\"is-focus\"") == 1L)
page2 <- html(fpa_shiny_scn_log_ui(two$log, NULL, NULL, focus = 2L))
check("moving the focus moves the mark", grepl("is-focus", page2, fixed = TRUE) &&
  regexpr("is-focus", page2) != regexpr("is-focus", page))

base <- list(close = 128711241, oi_fy = 49898403, low = 98296098, low_month = "2027-12", under = 0)
none <- html(fpa_shiny_imp_side(base, NULL, list(), 35L))
check("without a scenario the panel says so and shows the reference",
  grepl("Aucun scénario calculé", none, fixed = TRUE) && grepl("128 711 241 EUR", none, fixed = TRUE) &&
    !grepl("Référence :", none, fixed = TRUE))
shown <- html(fpa_shiny_imp_side(base, one$log[[1]], list(), 35L))
check("with a scenario each figure carries the reference and the gap",
  count(shown, "Référence :") == 4L && grepl("114 227 150 EUR", shown, fixed = TRUE) &&
    grepl("-14 484 091 EUR", shown, fixed = TRUE))
check("a lower cash end is written in the negative colour class", grepl("class=\"d neg\"", shown, fixed = TRUE))
check("the month reads as a month, not a code", !grepl("2026-01", shown, fixed = TRUE))
check("an unchanged month count shows no gap", !grepl(">+0<", shown, fixed = TRUE) && !grepl(">0</span><span class=\"d", shown, fixed = TRUE))

src <- paste(readLines(file.path(root, "app.R"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
check("the tab has a controls column and a results column",
  grepl("class = \"fpa-imp-left\"", src, fixed = TRUE) && grepl("class = \"fpa-imp-right\"", src, fixed = TRUE))
check("Objectif starts closed", !grepl("class = \"fpa-scn-sens fpa-obj\", open = \"open\"", src, fixed = TRUE))
check("Ordre des leviers sits in a closed fold", grepl("class = \"fpa-fold fpa-imp-rankfold\"", src, fixed = TRUE))
check("the eight cards fold into the results panel", grepl("fpa-imp-allkpi", src, fixed = TRUE))
check("every path of the click ends on an answer", count(src, "scn_here(list(kind = \"error\"") >= 2L &&
  grepl("scn_here(list(kind = \"same\"", src, fixed = TRUE))
copy_src <- paste(readLines(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
check("no screen text says nothing was added", !grepl("Rien n'a été ajouté", copy_src, fixed = TRUE))
keys <- c("scn_here_error", "scn_running", "imp_side_title", "imp_side_ref", "imp_side_none",
  "imp_side_shown", "imp_k_cash", "imp_k_months", "imp_all_kpi")
both <- vapply(keys, function(k) {
  fr <- tryCatch(fpa_txt(k), error = function(e) "")
  m <- regmatches(copy_src, regexpr(paste0(k, " = c\\([^)]*en = \"[^\"]+\""), copy_src))
  nzchar(fr) && length(m) == 1L
}, logical(1))
check("each new sentence exists in French and English", all(both))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
