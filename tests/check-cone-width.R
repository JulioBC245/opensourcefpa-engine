# A finished forecast month stays in the ribbon, and 10 percent is narrower than 20.
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

npass <- 0L
nfail <- 0L
check <- function(ok, msg) {
  npass <<- npass + 1L
  if (isTRUE(ok)) cat("PASS", msg, "\n") else { cat("FAIL", msg, "\n"); nfail <<- nfail + 1L }
}

open <- c("2026-11", "2026-12", "2027-01")
today <- as.Date("2026-12-09")
check(identical(fpa_cone_month_role("2026-10", open, today), "bank"), "a closed month is banked")
check(identical(fpa_cone_month_role("2026-11", open, today), "fan"), "a finished forecast month stays in the ribbon")
check(identical(fpa_cone_month_role("2026-12", open, today), "split"), "the month that contains today is split")
check(identical(fpa_cone_month_role("2027-01", open, today), "fan"), "a later forecast month stays in the ribbon")

pnl <- data.frame(
  periode = c("2026-10", "2026-11", "2026-12"),
  REV = c(100, 100, 100),
  OTHER_OP_INC = c(0, 0, 0),
  COGS = c(40, 40, 40),
  PAYROLL = c(20, 20, 20),
  OPEX_OTHER = c(10, 10, 10),
  D_A = c(0, 0, 0),
  FIN = c(0, 0, 0),
  EXCEP = c(0, 0, 0),
  TAX = c(0, 0, 0),
  stringsAsFactors = FALSE
)
pnl <- fpa_pnl_derive(pnl)
span_of <- function(pct) {
  inputs <- data.frame(id = "prix", low_pct = pct, high_pct = pct, stringsAsFactors = FALSE)
  cfg <- list(scenario_ranges = list(inputs = inputs))
  built <- fpa_scenarios_build(pnl, NULL, cfg, "2026-10", NULL, NULL)
  one <- function(case_id) sum(built$REV[built$case == case_id & built$periode %in% c("2026-11", "2026-12")])
  c(low = one("low"), base = one("base"), high = one("high"))
}
wide <- span_of(20)
narrow <- span_of(10)
check(abs(wide[["base"]] - 200) < 1e-6 && abs(narrow[["base"]] - 200) < 1e-6, "the centre path stays put")
check(abs((wide[["high"]] - wide[["low"]]) - 80) < 1e-6, "20 percent opens a span of 80")
check(abs((narrow[["high"]] - narrow[["low"]]) - 40) < 1e-6, "10 percent opens a span of 40")
check((wide[["high"]] - wide[["low"]]) > (narrow[["high"]] - narrow[["low"]]), "the narrower width draws the narrower band")
rows <- data.frame(
  id = c("taux_utilisation", "quantite", "prix"),
  low_pct = c(20, 20, 20),
  high_pct = c(20, 20, 20),
  stringsAsFactors = FALSE
)
check(abs(fpa_scenario_rev_extra(rows, "low") - 0.8) < 1e-9, "occupancy already carries volume, so 20 percent price leaves 0.8")
rows$low_pct <- c(20, 10, 10)
rows$high_pct <- c(20, 10, 10)
check(abs(fpa_scenario_rev_extra(rows, "low") - 0.9) < 1e-9, "10 percent price leaves 0.9 when occupancy is present")
check(fpa_scenario_rev_extra(rows, "low") > 0.8, "10 percent price stays closer to the plan than 20")
plain <- data.frame(id = c("quantite", "prix"), low_pct = c(20, 20), high_pct = c(20, 20), stringsAsFactors = FALSE)
check(abs(fpa_scenario_rev_extra(plain, "low") - 0.64) < 1e-9, "without occupancy, volume and price at 20 percent leave 0.64")
both <- data.frame(
  id = c("taux_utilisation", "quantite", "prix"),
  low_pct = c(5, 5, 5), high_pct = c(5, 5, 5), stringsAsFactors = FALSE
)
check(abs(fpa_scenario_rev_factor(both, "low") - 0.95 * 0.95) < 1e-9, "5 percent occupancy and price share volume, so revenue is 0.9025")
check(abs(fpa_scenario_rev_factor(both, "low") - (0.95 ^ 3)) > 0.01, "volume is not counted a second time")
cat("PASS", npass - nfail, "FAIL", nfail, "\n")
if (nfail) quit(status = 1)
