# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Declared workbook headers may sit under a title block, on a sheet that is not first.
root <- "."
source(file.path(root, "tests", "helpers.R"), encoding = "UTF-8")
fpa_test_bootstrap()

fail <- 0L
say <- function(ok, msg) {
  if (!ok) fail <<- fail + 1L
  cat(if (ok) "ok   " else "FAIL ", msg, "\n", sep = "")
}

raw <- data.frame(
  a = c("Scanfil cover", "", "For the Fiscal Period Ending", "Total Revenue"),
  b = c("", "", "12 months\nDec-31-2021", "10"),
  stringsAsFactors = FALSE
)
out <- fpa_frame_declared_header(raw, c("For the Fiscal Period Ending", "12 months Dec-31-2021"))
say(!is.null(out) && identical(names(out), c("For the Fiscal Period Ending", "12 months Dec-31-2021")),
    "title rows dropped and the newline header matches")
say(identical(as.character(out[[1]][[1]]), "Total Revenue"), "body starts on the first data row")

bs <- data.frame(
  a = c("cover", "Balance Sheet as of:", "Cash"),
  b = c(NA_real_, 44561, 12),
  stringsAsFactors = FALSE
)
bs_out <- fpa_frame_declared_header(bs, c("Balance Sheet as of:", "Dec-31-2021"))
say(!is.null(bs_out) && identical(names(bs_out)[[2]], "Dec-31-2021"), "excel serial header becomes Dec-31-2021")
say(identical(as.character(bs_out[[1]][[1]]), "Cash"), "balance sheet body kept")

say(is.null(fpa_frame_declared_header(raw, c("Not a header", "Still not"))), "two missing headers stay unmatched")
say(identical(fpa_header_one("44561"), "Dec-31-2021"), "a date serial stored as text becomes Dec-31-2021")

say(identical(fpa_screen("impact_calcul", "1"), "1 calcul"), "one calculation is singular")
say(identical(fpa_screen("impact_calculs", "4"), "4 calculs"), "several calculations stay plural")
say(identical(fpa_screen("obj_mix_ready", "1", "Résultat", "2026-12", "1", "+1"),
             "1 mix pour Résultat en 2026-12. Le plus proche atteint 1 EUR (écart +1). Ajoutez un mix aux scénarios pour le poser sur les curseurs."),
    "one mix is singular")
say(grepl("^2 mixes ", fpa_screen("obj_mixes_ready", "2", "Résultat", "2026-12", "1", "+1")),
    "several mixes stay plural")

if (requireNamespace("openxlsx", quietly = TRUE) && requireNamespace("readxl", quietly = TRUE)) {
  path <- file.path(tempdir(), "fpa-declared-header.xlsx")
  cover <- data.frame(title = "Key Stats", x = 1, stringsAsFactors = FALSE)
  body <- data.frame(
    c("For the Fiscal Period Ending", "Revenue"),
    c("12 months Dec-31-2021", "843"),
    stringsAsFactors = FALSE
  )
  names(body) <- c("c1", "c2")
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Key Stats")
  openxlsx::writeData(wb, "Key Stats", cover)
  openxlsx::addWorksheet(wb, "Income Statement")
  openxlsx::writeData(wb, "Income Statement", body, colNames = FALSE)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  frame <- fpa_excel_declared_frame(path, c("For the Fiscal Period Ending", "12 months Dec-31-2021"))
  say(!is.null(frame) && "12 months Dec-31-2021" %in% names(frame), "second sheet wins over the cover")
  say(identical(as.character(frame[["For the Fiscal Period Ending"]][[1]]), "Revenue"), "income statement body kept")
} else {
  say(TRUE, "openxlsx not installed, sheet pick skipped")
}

cat(if (fail) paste0("FAILED ", fail, "\n") else "ALL PASS\n")
quit(status = if (fail) 1L else 0L)
