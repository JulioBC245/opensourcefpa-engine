# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Runway mapping waits until Simulations is shown.
# Run from the opensourcefpa-engine root: Rscript tests/check-defer-runway.R

source("tests/helpers.R", encoding = "UTF-8")
root <- fpa_test_bootstrap()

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

lines <- readLines(file.path(root, "app.R"), encoding = "UTF-8", warn = FALSE)
txt <- paste(lines, collapse = "\n")
map_i <- grep("mapped <- fpa_treso_map\\(src\\)", lines)
check("the runway mapping call is present once", length(map_i) == 1L)
window <- if (length(map_i) == 1L) paste(lines[max(1L, map_i - 8L):map_i], collapse = "\n") else ""
check("runway mapping waits until Simulations is shown", grepl('input$main_nav', window, fixed = TRUE) && grepl('"Simulations"', window, fixed = TRUE))
src_i <- grep("runway\\$src", lines)
check("Synthèse markup does not read runway$src", length(src_i) > 0L && all(src_i > 17090L))
check("the runway strip still reads runway$src", any(grepl("output$runway_strip", lines, fixed = TRUE)) && any(grepl("src <- runway$src", lines, fixed = TRUE)))
check("the Simulations tab still hosts the runway strip", grepl('shiny::uiOutput("runway_strip")', txt, fixed = TRUE) && grepl('value = "Simulations"', txt, fixed = TRUE))

# Mapping itself is unchanged: the same books still produce a period and a bank.
cfg <- fpa_fixture_config()
res <- fpa_run(cfg, write = TRUE, stop_on_error = TRUE)
mapped <- fpa_treso_map(res)
check("runway mapping still returns a period", is.list(mapped) && nzchar(as.character(mapped$period %||% "")))
check("runway mapping still returns a finite bank or marks it missing", is.list(mapped) && (is.finite(mapped$bank) || "bank" %in% (mapped$missing %||% character())))

cat("\nPASS", pass, "FAIL", fail, "\n")
if (fail > 0L) quit(status = 1)
