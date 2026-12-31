# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Hidden Clôture, P&L and Écarts outputs wait until their tab is shown.
# Run from the opensourcefpa-engine root: Rscript tests/check-hidden-tab-outputs.R

root <- if (file.exists("app.R")) "." else ".."
pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) {
    pass <<- pass + 1L
    cat("PASS", label, "\n")
  } else {
    fail <<- fail + 1L
    cat("FAIL", label, "\n")
  }
}

txt <- paste(readLines(file.path(root, "app.R"), encoding = "UTF-8", warn = FALSE), collapse = "\n")

check("scenario partner waits for the Scénarios tab", grepl("output$pnl_partner <- shiny::renderUI({\n    # DEFAULT: these folds live on Scénarios. Keep suspendWhenHidden = FALSE so a closed fold does not flash empty, but wait until that tab is shown.\n    shiny::req(identical(input$main_nav, \"Scénarios\"))", txt, fixed = TRUE))
check("scenario drivers wait for the Scénarios tab", grepl("output$pnl_drivers <- shiny::renderUI({\n    shiny::req(identical(input$main_nav, \"Scénarios\"))", txt, fixed = TRUE))
check("scenario ranges wait for the Scénarios tab", grepl("output$pnl_ranges <- shiny::renderUI({\n    shiny::req(identical(input$main_nav, \"Scénarios\"))", txt, fixed = TRUE))
check("Écarts price-volume flag waits for the Écarts tab", grepl("output$var_pv_on <- shiny::reactive({\n    shiny::req(identical(input$main_nav, \"Écarts\"))", txt, fixed = TRUE))
check("Écarts card facts wait for the Écarts tab", grepl("fact_out <- function(key) shiny::renderUI({\n    shiny::req(identical(input$main_nav, \"Écarts\"))", txt, fixed = TRUE))
check("Clôture steps wait for the Clôture tab", grepl("output$close_fact_steps <- shiny::renderUI({\n    shiny::req(identical(input$main_nav, \"Clôture\"))", txt, fixed = TRUE))
check("Clôture compare flag waits for the Clôture tab", grepl("output$close_cmp_on <- shiny::reactive({\n    shiny::req(identical(input$main_nav, \"Clôture\"))", txt, fixed = TRUE))
check("Clôture compare fact waits for the Clôture tab", grepl("output$close_fact_cmp <- shiny::renderUI({\n    shiny::req(identical(input$main_nav, \"Clôture\"))", txt, fixed = TRUE))
check("Clôture register fact waits for the Clôture tab", grepl("output$close_fact_reg <- shiny::renderUI({\n    shiny::req(identical(input$main_nav, \"Clôture\"))", txt, fixed = TRUE))
check("Clôture lock fact waits for the Clôture tab", grepl("output$close_fact_lock <- shiny::renderUI({\n    shiny::req(identical(input$main_nav, \"Clôture\"))", txt, fixed = TRUE))
check("Clôture budget fact waits for the Clôture tab", grepl("output$close_fact_bud <- shiny::renderUI({\n    shiny::req(identical(input$main_nav, \"Clôture\"))", txt, fixed = TRUE))

# Folding still needs the values while the output is CSS-hidden, so the flag stays.
check("P&L folds still compute while CSS-hidden", grepl("shiny::outputOptions(output, \"pnl_ranges\", suspendWhenHidden = FALSE)", txt, fixed = TRUE))
check("Écarts cards still compute while CSS-hidden", grepl("shiny::outputOptions(output, id, suspendWhenHidden = FALSE)", txt, fixed = TRUE))
check("Clôture folds still compute while CSS-hidden", grepl("for (nm in c(\"close_fact_steps\", \"close_fact_cmp\", \"close_fact_reg\", \"close_fact_lock\", \"close_fact_bud\"))", txt, fixed = TRUE))

cat("\nPASS", pass, "FAIL", fail, "\n")
if (fail > 0L) quit(status = 1)
