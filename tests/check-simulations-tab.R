# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# The four cases live in one Simulations tab. Compte de résultat and Trésorerie keep one link to it.
# Run from the opensourcefpa-engine root: Rscript tests/check-simulations-tab.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

src <- paste(readLines("app.R", encoding = "UTF-8", warn = FALSE), collapse = "\n")
panel_at <- function(value) regexpr(paste0("value = \"", value, "\""), src, fixed = TRUE)[[1]]
starts <- gregexpr("bslib::nav_panel(", src, fixed = TRUE)[[1]]
panel_text <- function(value) {
  at <- panel_at(value)
  if (at < 0) return("")
  open <- max(starts[starts < at])
  nxt <- starts[starts > at]
  close <- if (length(nxt)) min(nxt) - 1L else nchar(src)
  substr(src, open, close)
}
sim <- panel_text("Simulations")
pnl <- panel_text("Compte de r\u00e9sultat")
cash <- panel_text("Tr\u00e9sorerie")

check("the Simulations tab exists", nzchar(sim))
check("it sits after Trésorerie and before Bilan", panel_at("Tr\u00e9sorerie") < panel_at("Simulations") && panel_at("Simulations") < panel_at("Bilan"))
ids <- c("equip_strip", "hire_strip", "copper_strip", "runway_strip")
check("the four tiles are in Simulations", all(vapply(ids, function(id) grepl(paste0("uiOutput(\"", id, "\")"), sim, fixed = TRUE), TRUE)))
cards <- c("equipCard", "hireCard", "copperCard", "runwayCard")
check("the four case forms are in Simulations", all(vapply(cards, function(id) grepl(paste0("id = \"", id, "\""), sim, fixed = TRUE), TRUE)))
check("each tile and form is declared once", all(vapply(c(paste0("uiOutput(\"", ids, "\")"), paste0("id = \"", cards, "\"")), function(k) lengths(regmatches(src, gregexpr(k, src, fixed = TRUE))) == 1L, TRUE)))
row <- function(group, a, b) paste0(
  "fpa_screen(\"", group, "\")),\n          shiny::div(class = \"fpa-sim-row\", shiny::uiOutput(\"", a, "\"), shiny::uiOutput(\"", b, "\"))"
)
check("Projets holds Équipement then Embauche", grepl(row("sim_group_projects", "equip_strip", "hire_strip"), sim, fixed = TRUE))
check("Marge et trésorerie holds the copper then the DSO case", grepl(row("sim_group_levers", "copper_strip", "runway_strip"), sim, fixed = TRUE))
check("the tile rows are two columns side by side", grepl(".fpa-sim-row { display:grid; grid-template-columns:repeat(2, minmax(0, 1fr));", sim, fixed = TRUE))
check("Compte de résultat has no case left", !any(vapply(c(ids, cards), function(k) grepl(k, pnl, fixed = TRUE), TRUE)))
check("Trésorerie has no case left", !any(vapply(c(ids, cards), function(k) grepl(k, cash, fixed = TRUE), TRUE)))
check("each of the two tabs has one link to Simulations", all(vapply(list(pnl, cash), function(t) lengths(regmatches(t, gregexpr("fpa_screen(\"sim_link\")", t, fixed = TRUE))) == 1L, TRUE)) && grepl("tab:'Simulations'", pnl, fixed = TRUE))
check("Impact is unchanged by this tab", nzchar(panel_text("Impact")) && !grepl("fpa-sim", panel_text("Impact"), fixed = TRUE))
check("a tile click closes the other open cases", grepl("closest('.fpa-sim .fpa-uc-card')", sim, fixed = TRUE) && all(vapply(c("fpaCopperToggle", "fpaHireToggle", "fpaEquipToggle", "fpaRunwayToggle"), function(k) grepl(k, sim, fixed = TRUE), TRUE)))
check("the new labels have French and English", all(vapply(c("sim_tab", "sim_group_projects", "sim_group_levers", "sim_link"), function(k) all(nzchar(fpa_copy[[k]][c("fr", "en")])), TRUE)))

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
