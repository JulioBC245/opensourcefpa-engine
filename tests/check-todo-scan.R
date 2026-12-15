# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# À faire: the anomaly scan behind the queue must only call functions of the R/ modules.
# Under Shiny, app.R lives in its own environment, so a call to an app.R helper from R/
# fails inside tryCatch and the queue silently loses every anomaly.
# Run from the opensourcefpa-engine root: Rscript tests/check-todo-scan.R

root <- if (file.exists("app.R")) "." else ".."
env <- new.env(parent = globalenv())
env$`%||%` <- function(a, b) if (is.null(a)) b else a
for (f in list.files(file.path(root, "R"), pattern = "\\.R$", full.names = TRUE)) {
  tryCatch(sys.source(f, envir = env, keep.source = FALSE), error = function(e) NULL)
}
pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

check("fpa_todo_parts is defined in the R/ modules", is.function(env$fpa_todo_parts))
calls <- codetools::findGlobals(env$fpa_todo_parts, merge = FALSE)$functions
own <- grep("^fpa_", calls, value = TRUE)
missing <- own[!vapply(own, function(fn) exists(fn, envir = env, inherits = FALSE), logical(1))]
check("the scan does not call the app.R helper fpa_shiny_volumes", !("fpa_shiny_volumes" %in% calls))
check(sprintf("every fpa_ function it calls is in R/ (%d called)", length(own)), !length(missing))
if (length(missing)) cat("  missing:", paste(missing, collapse = ", "), "\n")
check("volumes are read with fpa_read_volumes", "fpa_read_volumes" %in% calls)

dir <- tempfile("fpa-todo-")
dir.create(file.path(dir, "work"), recursive = TRUE)
cfg <- list(company = list(name = "Test"), sources = list())
parts <- tryCatch(env$fpa_todo_parts(cfg, list(work = file.path(dir, "work"), root = dir), list(pnl = NULL, bs = NULL, cash = NULL, period_status = NULL)),
                  error = function(e) NULL)
check("a project with no files still returns the four parts", is.list(parts) && all(c("absent", "scan", "nodes", "gaps") %in% names(parts)))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
