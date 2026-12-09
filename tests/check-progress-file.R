# SPDX-License-Identifier: AGPL-3.0-or-later
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()
pass <- 0L
check <- function(ok, label) {
  stopifnot(isTRUE(ok))
  pass <<- pass + 1L
  cat("PASS", label, "\n")
}

path <- tempfile("fpa-search-progress-", fileext = ".rds")
warns <- 0L
got <- withCallingHandlers(
  fpa_impact_progress_read(path),
  warning = function(w) {
    warns <<- warns + 1L
    invokeRestart("muffleWarning")
  }
)
check(is.null(got) && warns == 0L, "a missing progress file stays quiet")

ok <- fpa_impact_progress_write(path, 3, 20)
got <- fpa_impact_progress_read(path)
check(
  isTRUE(ok) && identical(got$done, 3L) && identical(got$total, 20L) && !file.exists(paste0(path, ".tmp")),
  "the progress file is written whole"
)

fpa_impact_progress_write(path, 7, 20)
got <- fpa_impact_progress_read(path)
check(identical(got$done, 7L) && identical(got$total, 20L), "a later write replaces the file")
unlink(path)

cat("PASS", pass, "FAIL", 0L, "\n")
