# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Anomaly decisions: the file survives hand edits, a decided row stays hidden
# until its amount moves, and identical rows group into one with their months.
# Run from the opensourcefpa-engine root: Rscript tests/check-anomaly-decisions.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

months <- sprintf("2026-%02d", 1:6)
scan <- rbind(
  fpa_anomaly_row("books", "break", months, "BS", 100, 90, 26849000),
  fpa_anomaly_row("season", "watch", "2026-03", "REV", 500000, 300000, 200000),
  fpa_anomaly_row("books", "clear", "", "CASH", NA_real_, NA_real_, 0)
)

groups <- fpa_anomaly_group(scan[scan$level != "clear", , drop = FALSE])
check("six identical months form one group", length(groups) == 2L && groups[[1]]$n == 6L &&
  identical(groups[[1]]$first, "2026-01") && identical(groups[[1]]$last, "2026-06"))
check("a different row stays on its own", groups[[2]]$n == 1L && identical(groups[[2]]$rows$line_id, "REV"))
moved <- scan
moved$gap[[3]] <- 26849000 + 5000
g2 <- fpa_anomaly_group(moved[moved$level != "clear", , drop = FALSE])
check("a month with another amount leaves the group", length(g2) == 3L && g2[[1]]$n == 5L)

dir <- file.path(tempdir(), "anom-dec")
unlink(dir, recursive = TRUE)
path <- fpa_anomaly_decisions_path(file.path(dir, "fpa-config.json"))
check("the file sits in config beside the configuration", grepl("config[/\\\\]anomaly-decisions\\.json$", path))
check("no file reads as no decision", nrow(fpa_anomaly_decisions_read(path)) == 0L)

dec <- fpa_anomaly_decisions_set(fpa_anomaly_decisions_read(path), scan, groups[[1]]$keys, "expliqué", at = "2026-12-14 17:30")
fpa_anomaly_decisions_write(path, dec)
back <- fpa_anomaly_decisions_read(path)
check("a batch writes one entry per month", nrow(back) == 6L && all(back$status == "expliqué") &&
  all(abs(back$amount - 26849000) < 0.01))

applied <- fpa_anomaly_apply_decisions(scan, back)
check("decided rows are hidden", all(applied$hidden[1:6]) && !applied$hidden[[7]])
check("the all-clear row is never marked", !applied$hidden[[8]] && !nzchar(applied$decision[[8]]))

small <- scan
small$gap[1:6] <- 26849000 + 900
check("a move under 1 000 EUR and under 5 % keeps the row hidden", all(fpa_anomaly_apply_decisions(small, back)$hidden[1:6]))
big <- scan
big$gap[[2]] <- 26849000 + 1500
a_big <- fpa_anomaly_apply_decisions(big, back)
check("a move over 1 000 EUR brings the row back", !a_big$hidden[[2]] && a_big$moved[[2]] && a_big$hidden[[1]])
pct_dec <- fpa_anomaly_decisions_set(back[0, ], scan, fpa_anomaly_key("season", "REV", "2026-03"), "ignoré")
pct_dec$amount <- 800
tiny <- scan
tiny$gap[[7]] <- 850
check("a move over 5 % brings a small row back", fpa_anomaly_apply_decisions(tiny, pct_dec)$moved[[7]])

check("the counts outside the page drop decided rows",
  nrow(fpa_anomaly_drop_decided(scan, file.path(dir, "fpa-config.json"))) == 2L)

hand <- '{
  "decisions": [
    {"check": "Books", "line": "BS", "month": "2026-1", "status": "Expliquée", "amount": "26 849 000"},
    {"check": "books", "line": "BS", "month": "2026/02", "status": "ignored"},
    {"check": "books", "line": "BS", "month": "2026-03", "status": "peut-être"},
    {"check": "", "line": "BS", "month": "2026-04", "status": "journal"},
    {"check": "season", "line": "REV", "month": "mars", "status": "journal"},
    "texte libre",
    {"check": "books", "line": "BS", "month": "2026-02", "status": "Journal"}
  ]
}'
writeLines(hand, path, useBytes = TRUE)
h <- fpa_anomaly_decisions_read(path)
check("hand edits are read: case, accents, short months, amounts with spaces",
  nrow(h) == 2L && identical(h$month, c("2026-01", "2026-02")) && identical(h$status[[1]], "expliqué") &&
    abs(h$amount[[1]] - 26849000) < 0.01)
check("the last entry for a month wins", identical(h$status[[2]], "journal"))
writeLines('{"books|BS|2026-05": {"status": "ignoré", "amount": 26849000}}', path, useBytes = TRUE)
check("an object keyed by check|line|month is read", identical(fpa_anomaly_decisions_read(path)$key, "books|BS|2026-05"))
writeLines("{ broken", path, useBytes = TRUE)
check("a broken file reads as no decision", nrow(fpa_anomaly_decisions_read(path)) == 0L)

cleared <- fpa_anomaly_decisions_set(back, scan, groups[[1]]$keys[1:2], "")
check("reopening removes the decision", nrow(cleared) == 4L)

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
