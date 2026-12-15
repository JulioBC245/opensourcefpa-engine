# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# The AI tab is called « Analyste IA » / « AI Analyst », the page title carries the
# « Option · avec votre clé » tag, the old « Atelier de l'analyste » name is gone from the
# screen copy, and the tab label stays short enough for the 1440 px header.
# Run from the opensourcefpa-engine root: Rscript tests/check-ai-name.R

root <- if (file.exists("app.R")) "." else ".."
sys.source(file.path(root, "R", "fpa-copy.R"), envir = globalenv())
pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
txt <- function(key, lang) unname(fpa_copy[[key]][[lang]])

check("the tab reads « Analyste IA » in French", identical(txt("nav_tab_ai", "fr"), "Analyste IA"))
check("the tab reads « AI Analyst » in English", identical(txt("nav_tab_ai", "en"), "AI Analyst"))
check("the page title reads « AI Analyst add-on » in English", identical(txt("ai_title", "en"), "AI Analyst add-on"))
check("the tag exists in French and English", identical(txt("ai_tag", "fr"), "Option \u00b7 avec votre cl\u00e9") && identical(txt("ai_tag", "en"), "Option \u00b7 bring your own key"))
all_fr <- unlist(lapply(fpa_copy, function(x) x[["fr"]]))
all_en <- unlist(lapply(fpa_copy, function(x) x[["en"]]))
check("no screen sentence still says « Atelier de l'analyste »", !any(grepl("Atelier de l'analyste", all_fr, fixed = TRUE)))
check("no screen sentence still says « Analyst workshop »", !any(grepl("workshop", all_en, ignore.case = TRUE)))
check("the tab label is no longer than the other long tabs", nchar(txt("nav_tab_ai", "fr")) <= nchar("Graphique Expert"))

app <- readLines(file.path(root, "app.R"), encoding = "UTF-8", warn = FALSE)
check("the page title shows the tag", any(grepl('fpa_screen("ai_tag")', app, fixed = TRUE)))

cat(sprintf("\n%d pass, %d fail\n", pass, fail))
if (fail) quit(status = 1L)
