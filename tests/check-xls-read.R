# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# A workbook must not be opened with read.csv. The runway line sum uses the financial reader.
# Run from the opensourcefpa-engine root: Rscript tests/check-xls-read.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

hits <- 0L
trace(utils::read.table, tracer = quote({
  f <- ""
  if (exists("file", inherits = FALSE)) f <- paste(as.character(file), collapse = " ")
  if (grepl("xls-read-guard|xls-read-wide", f)) hits <<- hits + 1L
}), print = FALSE, where = asNamespace("utils"))
on.exit(tryCatch(untrace(utils::read.table, where = asNamespace("utils")), error = function(e) NULL), add = TRUE)

ole <- tempfile(pattern = "xls-read-guard", fileext = ".xls")
writeBin(as.raw(c(0xd0, 0xcf, 0x11, 0xe0, 0x00, 0x00, 0x00, 0x00)), ole)
ole_cfg <- list(
  line_map = c("Salaires" = "PAYROLL", "Charges externes" = "OPEX_OTHER"),
  paths = list(pnl_actuals = ole),
  sources = list()
)
ole_sum <- fpa_treso_line_sum(ole_cfg, "2025-12", c("PAYROLL", "OPEX_OTHER"))
check("a workbook header is not opened with read.table", identical(hits, 0L))
check("an unreadable workbook returns no floor hint", is.na(ole_sum))

wrote <- FALSE
book <- tempfile(pattern = "xls-read-wide", fileext = ".xlsx")
if (requireNamespace("openxlsx", quietly = TRUE)) {
  df <- data.frame(
    Libelle = c("Salaires", "Charges externes"),
    "Dec-2025" = c(20000, 13000),
    FY2025 = c(999999, 999999),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  openxlsx::write.xlsx(df, book, colNames = TRUE)
  wrote <- file.exists(book)
} else if (requireNamespace("writexl", quietly = TRUE)) {
  df <- data.frame(
    Libelle = c("Salaires", "Charges externes"),
    Dec.2025 = c(20000, 13000),
    FY2025 = c(999999, 999999),
    stringsAsFactors = FALSE
  )
  names(df)[2] <- "Dec-2025"
  writexl::write_xlsx(df, book)
  wrote <- file.exists(book)
}

if (wrote) {
  cfg <- fpa_load_config(fpa_ensure_fixtures())
  cfg$paths$pnl_actuals <- book
  src_i <- which(vapply(cfg$sources, function(s) identical(as.character(s$file_role %||% ""), "pnl_actuals"), logical(1)))
  src <- cfg$sources[[src_i[[1]]]]
  src$file_layout <- "wide"
  src$column_map <- list("Libelle" = "libelle", "Dec-2025" = "periode_montant", "FY2025" = "periode_montant")
  src$periods <- list(
    list(header = "Dec-2025", period_end = "2025-12-31", grain = "month", user_label = "Dec-2025"),
    list(header = "FY2025", period_end = "2025-12-31", grain = "year", user_label = "FY2025")
  )
  cfg$sources[[src_i[[1]]]] <- src
  got <- fpa_treso_line_sum(cfg, "2025-12", c("PAYROLL", "OPEX_OTHER"))
  check("the workbook month is 33 000 and the year column is left out", is.finite(got) && abs(got - 33000) < 0.01)
  check("reading that workbook did not call read.table", identical(hits, 0L))
  got2 <- fpa_treso_line_sum(cfg, "2025-12", c("PAYROLL", "OPEX_OTHER"))
  check("a second read of the same workbook still returns 33 000", is.finite(got2) && abs(got2 - 33000) < 0.01)
} else {
  check("openxlsx or writexl is available to build the workbook fixture", FALSE)
}

cat("RESULT", pass, "passed", fail, "failed\n")
quit(status = if (fail) 1 else 0)
