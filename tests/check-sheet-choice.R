# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# A workbook cover is not the statement. The matching sheet is named, and a miss stops.
# Run from the opensourcefpa-engine root: Rscript tests/check-sheet-choice.R
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

dir <- tempfile("sheet-")
dir.create(dir)
ok_path <- file.path(dir, "statements.xlsx")
bad_path <- file.path(dir, "cover-only.xlsx")
wb <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb, "Key Stats")
openxlsx::writeData(wb, "Key Stats", data.frame(title = "cover", value = 1))
openxlsx::addWorksheet(wb, "Income Statement")
openxlsx::writeData(wb, "Income Statement", data.frame(
  libelle = c("Ventes", "Achats"),
  periode = c("2026-01-31", "2026-01-31"),
  montant = c(10, 4)
))
openxlsx::saveWorkbook(wb, ok_path, overwrite = TRUE)
wb2 <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb2, "Key Stats")
openxlsx::writeData(wb2, "Key Stats", data.frame(title = "cover", value = 1))
openxlsx::saveWorkbook(wb2, bad_path, overwrite = TRUE)

wanted <- c("libelle", "periode", "montant")
choice <- fpa_excel_sheet_choice(ok_path, wanted)
check("matching sheet is Income Statement", identical(choice$sheet, "Income Statement"))
check("two data rows", identical(choice$rows, 2L))
check("declared columns are named", all(c("libelle", "periode", "montant") %in% choice$columns))
check("choice is ok", isTRUE(choice$ok))

frame <- fpa_excel_declared_frame(ok_path, wanted)
check("declared frame keeps the body", is.data.frame(frame) && nrow(frame) == 2L)

miss <- fpa_excel_sheet_choice(bad_path, wanted)
check("cover only is not ok", !isTRUE(miss$ok))
check("stop names the file", grepl("cover-only.xlsx", miss$message, fixed = TRUE))
check("stop says the calculation stops", grepl("calcul", miss$message, fixed = TRUE))
check("declared frame does not return the cover", is.null(fpa_excel_declared_frame(bad_path, wanted)))

blocked <- fpa_sheet_block(list(list(error = "sheet", message = miss$message)))
check("a sheet error blocks the run", identical(blocked, miss$message))
check("a normal read does not block", is.null(fpa_sheet_block(list(list(error = NULL, message = NULL)))))

cat("RESULT", pass, "passed", fail, "failed\n")
if (fail) quit(status = 1)
