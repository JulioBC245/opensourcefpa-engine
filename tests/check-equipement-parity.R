# check-equipement-parity.R — The Shiny equipment case gives the same numbers as opensourcefpa.com.
# The fixture tests/parity/equipement-web.json holds the website formula outputs
# (fpa-web lib/events/equipementCalc.ts, run with node) for frozen inputs.
# Run from the opensourcefpa-engine root: Rscript tests/check-equipement-parity.R
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()
local({
  fx <- jsonlite::fromJSON("tests/parity/equipement-web.json", simplifyVector = FALSE)
  pass <- 0L
  fail <- 0L
  ok <- function(cond, label) {
    if (isTRUE(cond)) pass <<- pass + 1L else {
      fail <<- fail + 1L
      cat("FAIL:", label, "\n")
    }
  }
  near <- function(a, b, tol = 1e-6) {
    a <- unlist(a)
    b <- unlist(b)
    if (is.null(a) && is.null(b)) return(TRUE)
    length(a) == length(b) && all(abs(as.numeric(a) - as.numeric(b)) <= tol)
  }
  same_null <- function(a, b) (is.null(a) && is.null(b)) || (!is.null(a) && !is.null(b) && near(a, b))
  for (name in names(fx$cases)) {
    cs <- fx$cases[[name]]
    i <- cs$inp
    inp <- list(
      price = i$price, loan = i$loan, rate = i$ratePct, term = i$termYears, life = i$lifeYears,
      method = i$daMethod, margin = i$marginMonth, savings = i$savingsMonth, delay = i$delayWeeks, start_ym = i$startYm
    )
    r <- fpa_equipement_calc(inp)
    w <- cs$res
    lab <- function(x) paste0(name, ": ", x)
    ok(near(r$instalment, w$instalment), lab("instalment"))
    ok(near(r$total_interest, w$totalInterest), lab("total interest"))
    ok(near(r$down, w$down) && near(r$loan, w$loan) && r$n == w$n && r$H == w$H, lab("down, loan, n, H"))
    ok(near(r$inst, w$inst) && near(r$interest, w$interest) && near(r$outstanding, w$outstanding), lab("loan table"))
    ok(near(r$da, w$da), lab("depreciation by month"))
    ok(identical(r$da_method, w$daMethod) && near(r$monthly_da, w$monthlyDA), lab("depreciation method and monthly charge"))
    ok(same_null(r$da_switch_year, w$daSwitchYear) && identical(r$da_start_ym, w$daStartYm) &&
         identical(r$da_end_ym %||% NA, w$daEndYm %||% NA), lab("depreciation dates"))
    ok(near(vapply(r$da_fy, function(f) f$amount, 0), vapply(w$daFy, function(f) f$amount, 0)), lab("depreciation by fiscal year"))
    ok(near(r$margin_m, w$marginM) && near(r$cash, w$cash), lab("margin and cash by month"))
    ok(near(r$cum_out, w$cumOut) && near(r$cum_in, w$cumIn) && near(r$cum, w$cum), lab("cumulative cash"))
    ok(near(r$cum_result, w$cumResult), lab("cumulative result"))
    ok(same_null(r$cross, w$cross) && same_null(r$cash_cross, w$cashCross) && same_null(r$payback, w$payback), lab("break-even months"))
    ok(r$op_month == w$opMonth && r$full_month == w$fullMonth && near(r$delay_months, w$delayMonths), lab("go-live months"))
    win <- fpa_equipement_window(inp, i$startYm, fx$today)
    for (b in 1:2) {
      a <- win$fy[[b]]
      e <- cs$win$fy[[b]]
      ok(a$year == e$year && near(c(a$net, a$margin, a$result, a$da, a$interest, a$cash_out, a$worst_hit),
                                  c(e$net, e$margin, e$result, e$da, e$interest, e$cashOut, e$worstHit)), lab(paste("fiscal year", e$year)))
    }
    ok(near(vapply(win$months, function(m) m$net, 0), vapply(cs$win$months, function(m) m$net, 0)), lab("net cash by calendar month"))
    sug <- fpa_equipement_suggest(inp, fx$today)
    ok(identical(sug$month, cs$sug$month) && near(sug$outs, cs$sug$outs) && near(sug$win_out, cs$sug$winOut), lab("suggested month"))
    g <- fpa_equipement_chart_geom(r)
    ok(near(g$y_max, cs$geom$yMax) && near(g$y_min, cs$geom$yMin) && near(g$base_y, cs$geom$baseY), lab("chart axis"))
    ok(near(g$marker$x, cs$geom$marker$x) && near(g$marker$y, cs$geom$marker$y) && identical(g$marker$crossed, cs$geom$marker$crossed), lab("break-even marker"))
  }
  cat(sprintf("check-equipement-parity: %d passed, %d failed\n", pass, fail))
  if (fail > 0L) quit(status = 1L)
})
