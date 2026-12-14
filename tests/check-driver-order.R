# Order: Mechanism, then Confirmed by strength, then Watch on a line. A saved rank is not a user drag unless impact_user_order is true.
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
check("mechanism before a confirmed link", identical(lay$series_id[[1]], "weak"))
check("confirmed second", identical(lay$series_id[[2]], "strong"))
check("watch last even with a higher r", identical(lay$series_id[[3]], "watch"))

s <- data.frame(
  id = c("dso", "prix"), line = c(NA, "REV"), up10 = c(NA, 67000000),
  stringsAsFactors = FALSE
)
ord <- fpa_impact_strength_order(c("assum:dso", "line:COGS", "line:REV"), s)
check("revenue lever before a cash lever", identical(ord[[1]], "line:REV"))
check("cash lever is not first", !identical(ord[[1]], "assum:dso"))

dir <- tempfile("impact-order")
dir.create(dir)
cfg_path <- file.path(dir, "fpa-config.json")
writeLines("{}", cfg_path)
jsonlite::write_json(
  list(
    impact_rank = list("assum:dso", "line:REV"),
    impact_ignored = list("line:COGS")
  ),
  file.path(dir, "fpa-config.local.json"),
  auto_unbox = TRUE
)
split <- fpa_impact_split_read(list(.config_path = cfg_path))
check("overlay with rank and ignored is explicit", isTRUE(split$explicit))
check("that overlay is not a user drag", !isTRUE(split$user_order))
shown <- fpa_impact_display_included(
  c("assum:dso", "line:REV", "line:COGS"), split, s
)
check("strongest lever first despite the saved rank", identical(shown[[1]], "line:REV"))
split$user_order <- TRUE
kept <- fpa_impact_display_included(
  c("assum:dso", "line:REV", "line:COGS"), split, s
)
check("a user drag keeps the saved order", identical(kept[[1]], "assum:dso"))
unlink(dir, recursive = TRUE)

cat("PASS", pass, "FAIL", fail, "\n")
if (fail) quit(status = 1)
