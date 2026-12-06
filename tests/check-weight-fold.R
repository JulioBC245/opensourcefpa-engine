# Weight fold under the link map, rendered at the extremes: nothing, no open month,
# one open month, one sales lever. Run from the repository root: Rscript tests/check-weight-fold.R
source("tests/helpers.R", encoding = "UTF-8")
root <- fpa_test_bootstrap()
suppressPackageStartupMessages(library(shiny))

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

FPA_HAS_PLOTLY <- FALSE
src <- readLines("app.R", encoding = "UTF-8")
grab <- function(from, to) {
  i0 <- grep(from, src)[[1]]
  i1 <- grep(to, src)[[1]] - 1L
  eval(parse(text = paste(src[i0:i1], collapse = "\n"), encoding = "UTF-8"), envir = globalenv())
}
fpa_shiny_eur <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  if (!length(x) || !is.finite(x[[1]])) return("n/a")
  format(round(x[[1]]), big.mark = " ", scientific = FALSE, trim = TRUE)
}
fpa_shiny_eur_signed <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  if (!length(x) || !is.finite(x[[1]])) return("n/a")
  paste0(if (x[[1]] >= -0.5) "+" else "", fpa_shiny_eur(x[[1]]))
}
fpa_shiny_fr_num <- function(x, digits) formatC(as.numeric(x), format = "f", digits = digits, decimal.mark = ",")
fpa_shiny_month_short <- function(p) c("janv.", "févr.", "mars", "avr.", "mai", "juin", "juil.", "août", "sept.", "oct.", "nov.", "déc.")[as.integer(substr(p, 6, 7))]
fpa_shiny_line_name <- function(id) switch(as.character(id), REV = "Chiffre d'affaires", COGS = "Achats", PAYROLL = "Masse salariale", OPEX_OTHER = "Autres charges", as.character(id))
fpa_shiny_bottom_label <- function(name) gsub("_", " ", as.character(name))
grab("^fpa_shiny_eur_compact <- function", "^fpa_shiny_scn_axis_short <- function")
grab("^fpa_shiny_weight_fold <- function", "^fpa_shiny_driver_map <- function")

html <- function(x) as.character(htmltools::renderTags(x)$html)
cfg <- list(mechanisms = list(variable_cost_pct_or_unit = TRUE, qty_x_price = TRUE),
            scenario_ranges = list(inputs = data.frame(id = c("quantite", "prix", "dso"), label = c("Volume vendu", "Prix unitaire", "Délai clients"),
                                                      low_pct = 10, high_pct = 10, stringsAsFactors = FALSE)))
pnl <- fpa_pnl_derive(data.frame(periode = c("2026-10", "2026-11"), REV = 100, OTHER_OP_INC = 0, COGS = 40, PAYROLL = 0,
                                 OPEX_OTHER = 10, D_A = 0, FIN = 0, EXCEP = 0, TAX = 0, stringsAsFactors = FALSE))

h0 <- html(fpa_shiny_weight_fold(NULL))
check("no weight: empty sentence, no table", grepl(fpa_screen("wt_empty"), h0, fixed = TRUE) && !grepl("<table", h0))

closed <- fpa_driver_weight(pnl, cfg, c("2026-10", "2026-11"), "qty_x_price")
h1 <- html(fpa_shiny_weight_fold(closed))
check("no open month: empty sentence", grepl(fpa_screen("wt_empty"), h1, fixed = TRUE) && !grepl("<table", h1))

one <- fpa_driver_weight(pnl, cfg, "2026-10", "qty_x_price")
h2 <- html(fpa_shiny_weight_fold(one, c("quantite", "kwh")))
check("one open month: lead in the singular", grepl("sur le seul mois ouvert (nov. 2026)", h2, fixed = TRUE))
check("one open month: table rendered with both sales levers", grepl("<table", h2) && grepl("Volume vendu", h2) && grepl("Prix unitaire", h2))
check("together row present with two sales levers", grepl(fpa_screen("wt_together_row"), h2, fixed = TRUE))
check("negatives carry the brand red", grepl("color:#8c3a3a;", h2, fixed = TRUE))
check("thousand separator and sign", grepl("+6</td>", h2, fixed = TRUE) || grepl(">+6<", h2, fixed = TRUE))
check("cash-only lever named once", lengths(regmatches(h2, gregexpr("Délai clients", h2, fixed = TRUE))) == 1L)
check("map series outside the calculation listed", grepl("kwh", h2, fixed = TRUE))
check("straight sentence shown", grepl(substr(fpa_screen("wt_straight"), 1, 40), h2, fixed = TRUE))
check("no raw engine id on screen", !grepl("cout.variable.pct|qty_x_price|other_identity|cash_only", h2))

solo_cfg <- cfg
solo_cfg$mechanisms$qty_x_price <- FALSE
solo_cfg$scenario_ranges$inputs <- solo_cfg$scenario_ranges$inputs[1, ]
solo <- fpa_driver_weight(pnl, solo_cfg, "2026-10", "")
h3 <- html(fpa_shiny_weight_fold(solo))
check("one sales lever: no together row", !grepl(fpa_screen("wt_together_row"), h3, fixed = TRUE))
check("one sales lever: no interaction sentence", !grepl("bougés ensemble", h3, fixed = TRUE))

check("compact: 88,8 M", identical(fpa_shiny_eur_compact(88766280), "+88,8 M EUR"))
check("compact: negative billions", identical(fpa_shiny_eur_compact(-1.2e9), "\u22121,2 Md EUR"))
check("compact: zero has no sign", identical(fpa_shiny_eur_compact(0), "0 EUR"))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
