source("tests/helpers.R")
fpa_test_bootstrap()

# Équipement screen: the sentences and figures the website page shows for its default case.
# Expected strings were read on https://opensourcefpa.com/use-cases/equipement (2026-12-02, today 2026-12).

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) pass <<- pass + 1L else {
    fail <<- fail + 1L
    cat("FAIL:", label, "\n")
  }
}
has <- function(s, x) grepl(x, s, fixed = TRUE)

inp <- list(price = 120000, loan = 104000, rate = 4.5, term = 5, life = 7, method = "lin",
  margin = 3500, savings = 0, delay = 8, start_ym = "2027-01")
res <- fpa_equipement_calc(inp)

options(fpa.lang = "fr")
check("money cents fr", identical(fpa_eqw_money(1938.87), "1\u202f938,87\u00a0\u20ac"))
check("money whole fr", identical(fpa_eqw_money(120000), "120\u202f000\u00a0\u20ac"))
check("money negative fr", identical(fpa_eqw_money(-16000), "\u221216\u202f000\u00a0\u20ac"))
check("signed fr", identical(fpa_eqw_signed(3500), "+3\u202f500\u00a0\u20ac"))
check("kEuro fr", identical(fpa_eqw_k(150000), "150\u00a0k\u20ac"))
check("kEuro small fr", identical(fpa_eqw_k(7500), "7,5\u00a0k\u20ac"))
check("pct fr", identical(fpa_eqw_pct(4.5), "4,5\u00a0%"))
check("month long fr", identical(fpa_eqw_month("2028-02"), "f\u00e9vrier 2028"))
check("month short fr", identical(fpa_eqw_month("2027-02", TRUE), "f\u00e9vr. 2027"))
check("rate cost fr", identical(fpa_eqw_rate_cost(res), "\u00c9ch\u00e9ance : 1\u202f938,87\u00a0\u20ac par mois. Co\u00fbt total du cr\u00e9dit : 12\u202f332,49\u00a0\u20ac."))
check("loan hint fr", identical(fpa_eqw("hintLoan", fpa_eqw_money(res$down)), "Le reste, 16\u202f000\u00a0\u20ac, est votre apport, pay\u00e9 le mois d\u2019achat."))
dv <- fpa_eqw_delay_value(8, res$delay_months)
check("delay value fr", identical(dv$text, "8 semaines"))
check("delay chip fr", identical(dv$chip, "+1,8 mois"))

svg <- fpa_eqw_chart_cash(res, "2027-01", TRUE)
check("cash svg viewBox", has(svg, 'viewBox="0 0 360 220"'))
check("cash svg payback label", has(svg, "\u00e9quilibre atteint au mois 15 \u00b7 mars 2028"))
check("cash svg cash label", has(svg, "comptant : mois 37"))
check("cash svg install band", has(svg, "fill:#fbe3d4"))
check("cash svg brand colour", has(svg, "var(--eq-out)") && has(svg, "var(--eq-in)"))
check("cash svg axis end", has(svg, "120 mois"))
check("negative axis label uses a hyphen like the website", has(svg, ">-20\u00a0k\u20ac<"))
check("an exact half rounds up like toFixed (payback label x)", has(svg, 'x="93.3" y="159.9"'))
check("cash path matches the website", has(svg, 'd="M48.0,178.9L48.0,88.4L346.0,88.4"'))

rv <- fpa_eqw_chart_result(res, inp, "2027-01")
check("result svg has three methods", lengths(regmatches(rv$svg, gregexpr("<path", rv$svg))) == 3L)
check("result legend chosen", has(rv$legend, "Lin\u00e9aire (mode choisi)"))

kf <- fpa_eqw_kf(res, 7, TRUE, "rev")
check("kf instalment", has(kf, "1\u202f938,87\u00a0\u20ac"))
check("kf break-even", has(kf, "Mois 15") || has(kf, "mois 15"))
check("kf da", has(kf, "1\u202f428,57\u00a0\u20ac par mois"))

pnl <- fpa_eqw_pnl(res, "2027-01", TRUE, "rev")
check("pnl from", identical(pnl$from, "\u00c0 partir de janvier 2027."))
check("pnl 6811 row", has(pnl$table, "6811"))
check("pnl bs line", has(pnl$bs, "104\u202f000\u00a0\u20ac"))

det <- fpa_eqw_detail(res, "2027-01")
check("detail rows", lengths(regmatches(det, gregexpr("<tr", det))) == res$H + 1L)
check("detail hit row", has(det, '<tr class="hit"><td>15 \u00b7'))

win <- fpa_equipement_window(inp, "2027-01", "2026-12")
st <- fpa_eqw_strip(win, "2027-01", TRUE, "rev")
check("strip bars", lengths(regmatches(st$svg, gregexpr("<rect", st$svg))) >= 12L)
check("fy table years", has(st$table, "<td>2026</td>") && has(st$table, "<td>2027</td>"))
check("fy table ebitda", has(st$table, "EBITDA"))
st0 <- fpa_eqw_strip(win, "2027-01", FALSE, "other")
check("fy table no ebitda without benefit", !has(st0$table, "EBITDA"))

sug <- fpa_equipement_suggest(inp, "2026-12")
sl <- fpa_eqw_suggest_line(sug, "2027-01", "rev")
check("suggest month", identical(sug$month, "2027-12"))
check("suggest line names month", has(sl$text, "d\u00e9cembre 2027"))
check("suggest not chosen", identical(sl$chosen, FALSE))

check("da hint lin late", has(fpa_eqw_da_hint(res, FALSE), "mise en service"))
check("delay line part", has(fpa_eqw_delay_line(res, 8, "rev"), "mois 2"))

options(fpa.lang = "en")
check("money cents en", identical(fpa_eqw_money(1938.87), "\u20ac1,938.87"))
check("kEuro en", identical(fpa_eqw_k(150000), "\u20ac150k"))
check("month short en", identical(fpa_eqw_month("2027-09", TRUE), "Sept 2027"))
check("month long en", identical(fpa_eqw_month("2028-02"), "February 2028"))
svg_en <- fpa_eqw_chart_cash(res, "2027-01", TRUE)
check("cash svg payback en", has(svg_en, "break-even in month 15 \u00b7 Mar 2028"))
check("english copy has no dash", !any(grepl("[\u2013\u2014]", vapply(grep("^eqw_", names(fpa_copy), value = TRUE), function(k) fpa_copy[[k]][["en"]] %||% "", ""))))
options(fpa.lang = "fr")

cat(sprintf("check-equipement-screen: %d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
