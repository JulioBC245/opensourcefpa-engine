# SPDX-License-Identifier: AGPL-3.0-or-later
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()
pass <- 0L
check <- function(ok, label) {
  stopifnot(isTRUE(ok))
  pass <<- pass + 1L
  cat("PASS", label, "\n")
}

check(identical(fpa_file_cell_text("Total Revenue", 843.75599999999997), "844"), "revenue rounds to a whole number")
check(identical(fpa_file_cell_text("Total Revenue", 1064.66667), "1 065"), "a thousands amount keeps a space")
check(identical(fpa_file_cell_text("Growth Over Prior Year", 0.212754), "21,3 %"), "growth is a percent with one decimal")
check(identical(fpa_file_cell_text("Margin %", 0.277127), "27,7 %"), "a margin is a percent with one decimal")
check(identical(fpa_file_cell_text("Diluted EPS Excl. Extra Items", 0.54), "0,54"), "EPS keeps two decimals")
check(identical(fpa_file_cell_text("Exchange Rate", 1), "1,00"), "the exchange rate keeps two decimals")
check(identical(fpa_file_cell_text("Share Price", 13.199999999999999), "13,20"), "the share price keeps two decimals")
check(identical(fpa_file_cell_text("TEV/EBITDA", 12.989808), "12,99"), "a multiple keeps two decimals")
check(identical(fpa_file_cell_text("Currency", "EUR"), "EUR"), "text is left as written")
check(identical(fpa_file_cell_text("Gross Profit", "-"), "-"), "a dash stays a dash")
check(identical(fpa_file_cell_text("Total Revenue", "843.75599999999997"), "844"), "a stored float still rounds")
check(identical(fpa_file_cell_text("Margin %", "0.27712700000000001"), "27,7 %"), "a stored margin still becomes a percent")

cat("PASS", pass, "FAIL", 0L, "\n")
