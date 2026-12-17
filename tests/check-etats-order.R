# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# The ÉTATS menu lists the three statements, then Simulations.
# Run from the engine root: Rscript tests/check-etats-order.R
src <- readLines("app.R", encoding = "UTF-8", warn = FALSE)
a <- grep("data-group` = \"etats\"", src, fixed = TRUE)
b <- grep("data-group` = \"controle\"", src, fixed = TRUE)
if (length(a) != 1L || length(b) != 1L || a[[1]] >= b[[1]]) stop("group markers")
chunk <- paste(src[a[[1]]:b[[1]]], collapse = "\n")
want <- c("Compte de résultat", "Bilan", "Trésorerie", "Simulations")
pos <- vapply(want, function(k) regexpr(sprintf("value = \"%s\"", k), chunk, fixed = TRUE), integer(1))
ok <- all(pos > 0L) && !is.unsorted(pos)
cat(if (ok) "PASS" else "FAIL", "ÉTATS order is Compte de résultat, Bilan, Trésorerie, Simulations\n")
cat(as.integer(ok), "pass", as.integer(!ok), "fail\n")
if (!ok) quit(status = 1)
