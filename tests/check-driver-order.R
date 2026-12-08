# Order: strongest link first on a line, strongest lever first when no saved rank.
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

g <- data.frame(
  series_id = c("weak", "strong", "watch"),
  series_name = c("alpha", "capacite", "tonnes"),
  target_line = c("REV", "REV", "REV"),
  r = c(0.2, 0.4, 0.99),
  n = c(40L, 40L, 40L),
  r_crit = c(0.3, 0.3, 0.3),
  sig = c(TRUE, TRUE, TRUE),
  euro = c(NA, NA, NA),
  euro_state = c("missing", "missing", "missing"),
  lag = c(0, 0, 0),
  lag_status = c("suggested", "suggested", "suggested"),
  tier = c("mechanism", "confirmed", "watch"),
  stringsAsFactors = FALSE
)
lay <- fpa_driver_map_layout(g)
check("confirmed before a weaker mechanism", identical(lay$series_id[[1]], "strong"))
check("watch last even with a higher r", identical(lay$series_id[[3]], "watch"))

s <- data.frame(
  id = c("dso", "prix"), line = c(NA, "REV"), up10 = c(NA, 67000000),
  stringsAsFactors = FALSE
)
ord <- fpa_impact_strength_order(c("assum:dso", "line:COGS", "line:REV"), s)
check("revenue lever before a cash lever", identical(ord[[1]], "line:REV"))
check("cash lever is not first", !identical(ord[[1]], "assum:dso"))

cat("PASS", pass, "FAIL", fail, "\n")
if (fail) quit(status = 1)
