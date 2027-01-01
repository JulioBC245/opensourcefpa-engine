# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Shiny R/ autoload stays off because app.R already sources the engine modules.
# Run from the opensourcefpa-engine root: Rscript tests/check-boot-autoload.R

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

disable <- file.path(root, "R", "_disable_autoload.R")
check("the Shiny autoload disable file is present", file.exists(disable))
txt <- paste(readLines(file.path(root, "app.R"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
check("app.R still sources the engine modules itself", grepl("fpa_source_all(app_root)", txt, fixed = TRUE))
manifest <- readLines(file.path(root, "engine-modules.txt"), encoding = "UTF-8", warn = FALSE)
check("the disable file is not an engine module", !any(grepl("_disable_autoload", manifest, fixed = TRUE)))
check("the engine still loads fpa_run after bootstrap", exists("fpa_run", mode = "function"))
r_files <- list.files(file.path(root, "R"), pattern = "\\.[Rr]$")
r_files <- setdiff(r_files, "_disable_autoload.R")
manifest_files <- manifest[nzchar(manifest) & !grepl("^#", manifest)]
check("every top-level R file except the autoload disable is listed in engine-modules.txt", setequal(r_files, manifest_files))
check("every engine-modules.txt name exists as a top-level R file", all(manifest_files %in% r_files))

if (requireNamespace("shiny", quietly = TRUE)) {
  loadSupport <- get("loadSupport", envir = asNamespace("shiny"))
  loaded <- loadSupport(root)
  check("Shiny loadSupport leaves the helper env empty when autoload is disabled", !exists("fpa_run", envir = loaded, inherits = FALSE))
} else {
  check("Shiny loadSupport leaves the helper env empty when autoload is disabled", FALSE)
}

cat("\nPASS", pass, "FAIL", fail, "\n")
if (fail > 0L) quit(status = 1)
