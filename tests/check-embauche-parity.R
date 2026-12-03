# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Hiring card against the website formulas. The fixture is written by running the
# website embaucheCalc.ts in node (tests/parity/embauche-web.json); the inputs are test data.
# Run from the opensourcefpa-engine root: Rscript tests/check-embauche-parity.R

source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}
num <- function(x) if (is.null(x)) NA_real_ else as.numeric(unlist(x))
same <- function(a, b, tol = 0.005) {
  a <- num(a)
  b <- num(b)
  length(a) == length(b) && all((is.na(a) & is.na(b)) | abs(a - b) < tol)
}

fx <- jsonlite::fromJSON("tests/parity/embauche-web.json", simplifyVector = FALSE)
today <- fx$today

for (name in names(fx$cases)) {
  cs <- fx$cases[[name]]
  ip <- cs$input
  margin <- fpa_embauche_value_of(ip$kind, ip$marginFull, ip$savingsFull)
  res <- fpa_embauche_compute(ip$grossAnnual, ip$ratePct, ip$rampMonths, margin)
  w <- cs$res
  check(paste(name, "costs, 641 and 645"), same(
    c(res$annual_cost, res$monthly_cost, res$salary_month, res$charges_month, res$salary_year, res$charges_year),
    c(w$annualCost, w$monthlyCost, w$salaryMonth, w$chargesMonth, w$salaryYear, w$chargesYear)
  ))
  check(paste(name, "monthly margin and cumulative curves"),
    same(res$margin, w$margin) && same(res$cum_cost, w$cumCost) && same(res$cum_margin, w$cumMargin) && same(res$cum, w$cum))
  check(paste(name, "break-even month"), identical(as.integer(res$payback %||% NA_integer_), as.integer(w$payback %||% NA_integer_)))

  fy <- fpa_embauche_fy_impact(res, ip$startYm)
  part_ok <- function(a, b) identical(as.integer(a$year), as.integer(b$year)) && identical(as.integer(a$months), as.integer(b$months)) &&
    same(c(a$cost, a$margin, a$net), c(b$cost, b$margin, b$net))
  check(paste(name, "fiscal-year effect"), part_ok(fy$cur, cs$fy$cur) && part_ok(fy[["next"]], cs$fy[["next"]]) && part_ok(fy$rest, cs$fy$rest))

  inp <- list(gross = ip$grossAnnual, rate = ip$ratePct, ramp = ip$rampMonths, margin = margin)
  win <- fpa_embauche_window(inp, ip$startYm, today)
  months_ok <- length(win$months) == 24L && all(vapply(seq_len(24L), function(i) {
    a <- win$months[[i]]
    b <- cs$win$months[[i]]
    identical(a$ym, b$ym) && identical(as.integer(a$since_start), as.integer(b$sinceStart)) &&
      same(c(a$salary, a$charges, a$cost, a$margin, a$net), c(b$salary, b$charges, b$cost, b$margin, b$net))
  }, logical(1)))
  fy_ok <- all(vapply(1:2, function(i) {
    a <- win$fy[[i]]
    b <- cs$win$fy[[i]]
    identical(as.integer(a$year), as.integer(b$year)) &&
      same(c(a$salary, a$charges, a$cost, a$margin, a$net, a$worst_hit), c(b$salary, b$charges, b$cost, b$margin, b$net, b$worstHit))
  }, logical(1)))
  check(paste(name, "24-month window and its two fiscal years"), months_ok && fy_ok)

  sug <- fpa_embauche_suggest(ip$grossAnnual, ip$ratePct, ip$rampMonths, margin, today)
  check(paste(name, "suggested month and window outflows"),
    identical(sug$month, cs$sug$month) && identical(sug$from, cs$sug$from) && identical(sug$to, cs$sug$to) &&
      same(sug$win_out, cs$sug$winOut) && same(sug$now_out, cs$sug$nowOut) && same(sug$outs, cs$sug$outs))

  g <- fpa_embauche_chart_geom(res)
  wg <- cs$geom
  mk_ok <- identical(as.integer(g$marker$month), as.integer(wg$marker$month)) && identical(isTRUE(g$marker$crossed), isTRUE(wg$marker$crossed)) &&
    same(c(g$marker$x, g$marker$y, g$marker$value), c(wg$marker$x, wg$marker$y, wg$marker$value), 1e-6) &&
    (isTRUE(g$marker$crossed) || same(g$marker$y_cost, wg$marker$yCost, 1e-6))
  pts <- function(m) as.numeric(t(m))
  check(paste(name, "chart scale, points and marker"),
    same(g$y_max, wg$yMax) && same(g$base_y, wg$baseY, 1e-6) && mk_ok &&
      same(pts(g$cost), unlist(wg$cost), 1e-6) && same(pts(g$margin), unlist(wg$margin), 1e-6))
}

# Paul's frozen landing case: 42 000 EUR, 41 %, 4 months, 12 000 EUR.
d <- fx$cases$site_default
check("landing case: break-even month 3 and 59 220 EUR a year", identical(as.integer(d$res$payback), 3L) && same(d$res$annualCost, 59220))
ex <- FPA_EMBAUCHE_EXAMPLE
check("example prefill is the website default, never scaled", same(
  c(ex$gross, ex$rate, ex$ramp, ex$margin, ex$savings),
  c(d$input$grossAnnual, d$input$ratePct, d$input$rampMonths, d$input$marginFull, d$input$savingsFull)
) && identical(ex$kind, d$input$kind))

# Screen pieces: sentences and tables follow the website wording.
res <- fpa_embauche_compute(42000, 41, 4, 12000)
svg <- fpa_emw_chart(res, "2026-12", "rev", "fr")
check("chart labels the break-even month like the website", grepl("\u00e9quilibre atteint au mois 3 \u00b7 f\u00e9vr. 2027", svg, fixed = TRUE))
check("chart axis ends on 24 mois and starts on d\u00e9c. 2026", grepl(">24 mois<", svg, fixed = TRUE) && grepl(">d\u00e9c. 2026<", svg, fixed = TRUE))
svg0 <- fpa_emw_chart(res, "2026-12", "none", "fr")
check("neither: only the cost line is drawn", lengths(regmatches(svg0, gregexpr("<path", svg0))) == 1L && !grepl("hirePayLab", svg0, fixed = TRUE))
rn <- fpa_embauche_compute(42000, 41, 4, 3000)
check("no break-even says so on the chart", grepl("\u00e9quilibre non atteint sur 24 mois", fpa_emw_chart(rn, "2026-12", "rev", "fr"), fixed = TRUE))
pnl <- fpa_emw_pnl(res, "2026-12", "fr")
check("income statement: 641, 645 and total per month and per year",
  grepl("3\u202f500\u00a0\u20ac", pnl$table) && grepl("1\u202f435\u00a0\u20ac", pnl$table) && grepl("4\u202f935\u00a0\u20ac", pnl$table) &&
    grepl("59\u202f220\u00a0\u20ac", pnl$table) && grepl("d\u00e9cembre 2026", pnl$from, fixed = TRUE))
imp <- fpa_emw_fy_impact(res, "2026-12", "rev", "fr")
check("fiscal-year table: 2026 (1 mois) at \u22121 935 and 2027 (12 mois)",
  grepl("2026 (1 mois)", imp, fixed = TRUE) && grepl("\u22121\u202f935\u00a0\u20ac", imp, fixed = TRUE) && grepl("2027 (12 mois)", imp, fixed = TRUE))
imp0 <- fpa_emw_fy_impact(res, "2026-12", "none", "fr")
check("neither drops the margin column", !grepl("Marge", imp0, fixed = TRUE) && grepl("Marge", imp, fixed = TRUE))
check("savings rename the margin column", grepl("\u00c9conomies", fpa_emw_fy_impact(res, "2026-12", "cost", "fr"), fixed = TRUE))
win <- fpa_embauche_window(list(gross = 42000, rate = 41, ramp = 4, margin = 12000), "2026-12", "2026-12")
st <- fpa_emw_strip(win, "2026-12", "rev", "fr")
check("strip: 24 months, one start marker, two fiscal-year rows",
  lengths(regmatches(st$svg, gregexpr("<rect", st$svg))) == 13L && lengths(regmatches(st$svg, gregexpr("<path", st$svg))) == 1L &&
    lengths(regmatches(st$table, gregexpr("<tr>", st$table))) == 3L)
sug <- fpa_embauche_suggest(42000, 41, 4, 12000, "2026-12")
sl <- fpa_emw_suggest_line(sug, "2026-12", "rev", "fr")
check("suggestion names the month, the rule and the chosen state",
  startsWith(sl$text, "Mois sugg\u00e9r\u00e9 : d\u00e9cembre 2026.") && isTRUE(sl$chosen) && grepl("C\u2019est le mois choisi.", sl$text, fixed = TRUE))
det <- fpa_emw_detail(res, "2026-12", "rev", "fr")
check("detail: 24 rows and the break-even row highlighted", lengths(regmatches(det, gregexpr("<td>[0-9]+ \u00b7", det))) == 24L &&
  grepl('<tr class="hit"><td>3 \u00b7', det, fixed = TRUE))
fl <- fpa_emw_fy_line(res, "2026-12", "fr")
check("fiscal-year line under the banner", grepl("^Effet r\u00e9sultat : 2026 \u22121\u202f935.\u20ac \u00b7 2027 \\+75\u202f780.\u20ac$", fl))
half <- fpa_embauche_compute(45000, 41, 4, 3000)
check("the banner fiscal-year line stays in whole euros when a month has cents", !grepl(",[0-9]{2}", fpa_emw_fy_line(half, "2027-12", "fr")))
r0 <- res
r0$start_ym <- "2026-12"
other <- r0
other$payback <- NULL
other$kind_other <- TRUE
bo <- fpa_banner("embauche", other)
check("neither keeps the one headline template with its own note", identical(bo$template, "hire_main") && grepl("autres crit\u00e8res", bo$addon, fixed = TRUE))
gap <- fpa_embauche_compute(42000, 41, 4, 3000)
gap$start_ym <- "2026-12"
check("no break-even note gives the gap at month 24 in whole euros", grepl("\u00c9cart au mois 24", fpa_banner("embauche", gap)$addon, fixed = TRUE))

cat(sprintf("PASS %d FAIL %d\n", pass, fail))
quit(status = if (fail) 1L else 0L)
