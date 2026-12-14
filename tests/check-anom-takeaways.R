# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Anomalies header: a headline with the count and the floor, a grey line on the
# central forecast, and an À retenir strip of at most three chips that scroll.
# Run from the opensourcefpa-engine root: Rscript tests/check-anom-takeaways.R

root <- if (file.exists("app.R")) "." else ".."
source(file.path(root, "R", "fpa-copy.R"), encoding = "UTF-8")

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

both <- function(key, ...) {
  vapply(c("fr", "en"), function(l) sprintf(fpa_copy[[key]][[l]], ...), character(1))
}

check("headline states the count and the floor",
  identical(unname(both("anom_head", 35, "1 000")[["fr"]]), "35 points à regarder, chacun au-dessus de 1 000 EUR."))
check("headline has a singular form", grepl("^1 point à regarder", both("anom_head_one", "1 000")[["fr"]]))
check("the old Prudent ou ambitieux sentence is gone",
  !any(grepl("n'en crée pas", unlist(fpa_copy[c("anom_head", "anom_central")]), fixed = TRUE)))
check("the grey line names the central forecast in French and English",
  grepl("prévision centrale", fpa_copy$anom_central[["fr"]], fixed = TRUE) &&
    grepl("central forecast", fpa_copy$anom_central[["en"]], fixed = TRUE))
check("the act chip carries the real figure and month",
  identical(unname(both("anom_take_act", "Livres", "26 969 000 EUR", "avril 2027")[["fr"]]),
            "Livres : écart de 26 969 000 EUR en avril 2027."))
check("watch and hold chips have singular, plural and empty forms",
  all(c("anom_take_watch", "anom_take_watch_one", "anom_take_watch_none", "anom_take_hold", "anom_take_hold_one") %in% names(fpa_copy)))
check("every new key has French and English",
  all(vapply(grep("^anom_take_|^anom_head", names(fpa_copy), value = TRUE),
             function(k) all(nzchar(fpa_copy[[k]][c("fr", "en")])), logical(1))))

src <- paste(readLines(file.path(root, "app.R"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
row_call <- regmatches(src, regexpr("fpa-anom-takes-row\", act_chip, watch_chip, hold_chip\\)", src, perl = TRUE))
check("the strip holds at most three chips", length(row_call) == 1L)
check("headline and chips count open groups after decisions",
  grepl("n_open <- sum(vapply(families, function(g) length(open_groups(g$id)), integer(1)))", src, fixed = TRUE) &&
    grepl("act_gr <- band_groups(\"act\")", src, fixed = TRUE))
check("a group chip names its month span",
  identical(sprintf(fpa_copy$anom_take_act_span[["fr"]], "Livres", "26 849 000 EUR", 33, "janvier 2026", "novembre 2028"),
            "Livres : écart de 26 849 000 EUR sur 33 mois, de janvier 2026 à novembre 2028."))
check("each band has an id a chip can scroll to", grepl("id = paste0(\"fpa-anom-band-\", id)", src, fixed = TRUE))
check("chips stack below 600 px", grepl("@media (max-width:600px) { .fpa-anom-takes-row { flex-direction:column; }", src, fixed = TRUE))
check("a chip click opens the fold and scrolls, without a pop-up",
  grepl("if (d) d.open = true;", src, fixed = TRUE) && grepl("scrollIntoView", src, fixed = TRUE))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
