# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# A closed year in the opening workbook must come back as a balance-sheet row.
# Run from the opensourcefpa-engine root: Rscript tests/check-health-years.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

check("a spaced European amount is a number", abs(fpa_amount_num("1 234,50") - 1234.50) < 1e-6)
src <- list(
  column_map = list("Balance Sheet as of:" = "libelle", "12 months Dec-31-2021" = "montant"),
  headers_declared = c("Balance Sheet as of:", "12 months Dec-31-2021")
)
got <- fpa_header_expect(src)
check("the expected headers are the mapped names",
  all(c("Balance Sheet as of:", "12 months Dec-31-2021") %in% got))

dir <- tempfile("fpa-years-")
dir.create(dir)
csv <- file.path(dir, "years.csv")
utils::write.csv(
  data.frame(
    "Balance Sheet as of:" = "Cash",
    "12 months Dec-31-2021" = "38",
    check.names = FALSE
  ),
  csv, row.names = FALSE
)
plain <- fpa_read_raw_file(csv)
named <- fpa_read_raw_file(csv, expect = got)
check("a csv still reads with no expect argument", is.null(plain$error) && nrow(plain$data) == 1L)
check("expect does not empty a csv", is.null(named$error) && nrow(named$data) == 1L)

cfg <- list(
  sources = list(list(
    file_role = "opening_bs",
    amount_scale = 1,
    column_map = src$column_map,
    headers_declared = src$headers_declared
  )),
  paths = list(opening_bs = csv),
  line_map_bs = list(Cash = "CASH")
)
years <- fpa_health_read_bs_years(cfg)
check("the closed year comes back as a row", is.data.frame(years) && nrow(years) == 1L)
check("that row is December 2021 cash",
  nrow(years) == 1L && identical(as.character(years$periode[[1]]), "2021-12") &&
    abs(years$CASH[[1]] - 38) < 1e-6)

xlsx <- file.path(dir, "years.xlsx")
wb <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb, "Cover")
openxlsx::writeData(wb, "Cover", data.frame(title = "not the statement"))
openxlsx::addWorksheet(wb, "Balance Sheet")
openxlsx::writeData(wb, "Balance Sheet", data.frame(note = "In millions"))
openxlsx::writeData(
  wb, "Balance Sheet",
  data.frame(
    "Balance Sheet as of:" = "Cash",
    "12 months Dec-31-2021" = "42",
    check.names = FALSE
  ),
  startRow = 3
)
openxlsx::saveWorkbook(wb, xlsx, overwrite = TRUE)
located <- fpa_read_raw_file(xlsx, expect = got)
check("expect finds the header row under the title",
  is.null(located$error) && "12 months Dec-31-2021" %in% names(located$data))
cfg$paths$opening_bs <- xlsx
cfg$sources[[1]]$amount_scale <- NULL
book <- fpa_health_read_bs_years(cfg)
check("a banner does not multiply the cell",
  is.data.frame(book) && nrow(book) == 1L &&
    identical(as.character(book$periode[[1]]), "2021-12") &&
    abs(book$CASH[[1]] - 42) < 1)
warn <- fpa_scale_conflict_findings(cfg)
check("a millions banner against euros is a warning",
  is.data.frame(warn) && nrow(warn) == 1L && identical(warn$severity[[1]], "warning") &&
    abs(book$CASH[[1]] - 42) < 1)

cat(sprintf("RESULT passed=%d failed=%d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
