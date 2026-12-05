# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# The same driver name from two files shows the source beside the name.
# Run from the opensourcefpa-engine root: Rscript tests/check-driver-source.R

`%||%` <- function(a, b) if (is.null(a)) b else a
root <- if (file.exists("app.R")) "." else ".."
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")
suppressPackageStartupMessages(library(shiny))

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

grades <- data.frame(
  series_id = c("src-sort-11__quantite", "src-sort-16__quantite", "src-sort-11__tarif"),
  series_name = c("quantite", "quantite", "tarif"),
  source_id = c("src-sort-11", "src-sort-16", "src-sort-11"),
  tier = c("mechanism", "mechanism", "watch"),
  state_used = c(TRUE, TRUE, TRUE),
  state_failed = c(FALSE, FALSE, FALSE),
  stringsAsFactors = FALSE
)
names_src <- c("src-sort-11" = "volumes.csv", "src-sort-16" = "volumes-2026 to 2028.csv")
lead <- html(fpa_shiny_driver_lead(grades, NULL, names_src))
check("the forecast sentence names both files",
      grepl("quantite · volumes.csv", lead, fixed = TRUE) &&
        grepl("quantite · volumes-2026 to 2028.csv", lead, fixed = TRUE) &&
        grepl("tarif · volumes.csv", lead, fixed = TRUE))
bare <- html(fpa_shiny_driver_lead(grades, NULL, NULL))
check("without a source list the sentence keeps the name",
      grepl("quantite", bare, fixed = TRUE) && !grepl("volumes.csv", bare, fixed = TRUE))

hero <- html(fpa_shiny_driver_hero(grades, NULL, 0L, 3L, names_src))
check("the chips name the source beside the driver",
      grepl("quantite · volumes.csv", hero, fixed = TRUE) &&
        grepl("quantite · volumes-2026 to 2028.csv", hero, fixed = TRUE))
same <- fpa_shiny_name_source("machine hours", "src-sort-12", c("src-sort-12" = "Machine hours"))
check("a source that only repeats the name shows the source id",
      identical(same, "machine hours \u00b7 src-sort-12"))
price <- fpa_shiny_name_source("material price", "src-sort-14", c("src-sort-14" = "Material price"))
check("material price shows its source id when the file name repeats it",
      identical(price, "material price \u00b7 src-sort-14"))
bare_id <- fpa_shiny_name_source("kwh", "src-sort-13", c("src-sort-13" = "src-sort-13"))
check("a source id is not printed in place of a file name",
      identical(bare_id, "kwh") && !grepl("src-sort-13", bare_id, fixed = TRUE))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
