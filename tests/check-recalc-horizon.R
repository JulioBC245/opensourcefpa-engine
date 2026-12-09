# A recalculation forecasts forward even when the import has no empty tail.
# The 12/18/24 radio wins over a config "fy" that would otherwise stop early.
# Run from the repository root: Rscript tests/check-recalc-horizon.R
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
say <- function(ok, msg) {
  if (isTRUE(ok)) pass <<- pass + 1L else fail <<- fail + 1L
  cat(if (isTRUE(ok)) "PASS " else "FAIL ", msg, "\n", sep = "")
}

periods <- c("2026-09", "2026-10")
co <- list(company = list(fiscal_year_end_month = 12L))
say(identical(fpa_horizon_fy_end(co), 12L), "company fiscal year ends in December")
say(identical(fpa_horizon_months(co, periods, "fy"), 2L), "fy from October reaches December")
say(identical(fpa_horizon_months(list(fiscal_year_end_month = 10L), periods, "fy"), 0L),
    "fy is 0 when the close is already the fiscal year-end")

root <- tempfile("hz-radio-")
dir.create(root)
dir.create(file.path(root, "_FPA"))
cfg_path <- file.path(root, "fpa-config.json")
writeLines("{}", cfg_path)
beside <- file.path(root, "fpa-config.local.json")
writeLines("{\"cash_floor\":0}", beside)
legacy <- file.path(root, "_FPA", "fpa-config.local.json")
writeLines("{\"horizon_months\":24}", legacy)
config <- list(.config_path = cfg_path, company = list(fiscal_year_end_month = 12L))
say(identical(fpa_horizon_months_read(config), 24L), "a shadowed legacy radio of 24 is kept")
say(identical(fpa_horizon_resolve(config, periods, NULL), 24L), "resolve uses 24 with no empty tail")
say(identical(fpa_horizon_resolve(c(config, list(horizon_months = "fy")), periods, NULL), 24L),
    "config fy does not cancel the radio")

writeLines("{\"cash_floor\":0,\"horizon_months\":12}", beside)
say(identical(fpa_horizon_months_read(config), 12L), "a beside radio of 12 wins over the legacy 24")
say(identical(fpa_horizon_resolve(config, periods, NULL), 12L), "12 still reaches December")
say(identical(fpa_horizon_resolve(config, periods, 0L), 0L), "an explicit 0 stays historical")

invisible(file.remove(beside))
invisible(file.remove(legacy))
say(identical(fpa_horizon_months_read(config), 18L), "no saved radio defaults to 18")
say(identical(fpa_horizon_resolve(config, periods, NULL), 18L), "the default radio forecasts 18 months")

cat("PASS ", pass, " FAIL ", fail, "\n", sep = "")
if (fail > 0L) quit(status = 1)
