# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# File preview lands on the current fiscal year when periode spans several years.
# Run from the opensourcefpa-engine root: Rscript tests/check-preview-fy.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

cfg <- list(company = list(fiscal_year_end_month = 12L))
status <- data.frame(
  periode = sprintf("2026-%02d", 1:11),
  status = "actual",
  stringsAsFactors = FALSE
)
vol <- data.frame(
  periode = c(sprintf("2021-%02d", 1:12), sprintf("2025-%02d", 1:12), sprintf("2026-%02d", 1:11)),
  quantite = seq_len(35),
  stringsAsFactors = FALSE
)
check("volumes spanning 2021 to 2026 land on January 2026",
      identical(fpa_preview_fy_row(vol, cfg, status), 25L) && identical(vol$periode[[25]], "2026-01"))
one <- data.frame(periode = sprintf("2026-%02d", 1:6), v = 1:6, stringsAsFactors = FALSE)
check("a single year does not move the preview", identical(fpa_preview_fy_row(one, cfg, status), 0L))
plain <- data.frame(item = c("a", "b"), v = 1:2, stringsAsFactors = FALSE)
check("a table without periode stays at the top", identical(fpa_preview_fy_row(plain, cfg, status), 0L))
late <- data.frame(periode = c(sprintf("2021-%02d", 1:12), sprintf("2022-%02d", 1:12)), v = 1:24, stringsAsFactors = FALSE)
check("when the current year is absent the preview lands on the newest row",
      identical(fpa_preview_fy_row(late, cfg, status), 24L))
long <- data.frame(
  periode = c(sprintf("2021-%02d", 1:12), sprintf("2022-%02d", 1:12), sprintf("2023-%02d", 1:12),
              sprintf("2024-%02d", 1:12), sprintf("2025-%02d", 1:12), sprintf("2026-%02d", 1:12)),
  v = 1:72,
  stringsAsFactors = FALSE
)
cut <- fpa_preview_slice(long, 20L, cfg, status)
check("a cap that would hide 2026 still shows January 2026",
      isTRUE(cut$cut) && identical(cut$df$periode[[cut$fy_row]], "2026-01"))
short <- fpa_preview_slice(vol, 200L, cfg, status)
check("a short file keeps every row and still marks January 2026",
      !isTRUE(short$cut) && nrow(short$df) == 35L && identical(short$df$periode[[short$fy_row]], "2026-01"))

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
