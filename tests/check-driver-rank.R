# One ranking rule for every driver view: Mechanism, then Confirmed by |r| and
# euro weight, then Watch. Grade rows and link rows rank the same way.
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

g <- data.frame(
  series_id = c("w1", "c_low", "m1", "c_high", "c_tie_big", "c_tie_small", "w_strong", "none"),
  series_name = c("veille_a", "conf_low", "meca", "conf_high", "conf_tie_b", "conf_tie_a", "veille_b", "sans_tier"),
  target_line = "REV",
  tier = c("watch", "confirmed", "mechanism", "confirmed", "confirmed", "confirmed", "watch", NA),
  evidence_r = c(0.2, 0.55, NA, -0.91, 0.70, -0.70, 0.99, 0.95),
  impact_eur = c(1e6, 9e6, 2e6, 1e5, -5e6, 4e6, 1e3, 1e9),
  impact_status = c("fit", "fit", "formula", "fit", "fit", "fit", "fit", "fit"),
  score = c(0.9, 0.1, 0.85, 0.2, 0.3, 0.3, 0.1, 0.99),
  causal_lag = 0, lag_status = "suggested",
  stringsAsFactors = FALSE
)
ranked <- g$series_id[fpa_driver_rank_order(g)]
check("mechanism first", identical(ranked[[1]], "m1"))
check("confirmed by |r|, negative r counts", identical(ranked[2:3], c("c_high", "c_tie_big")))
check("equal |r| breaks on euro weight", identical(ranked[3:4], c("c_tie_big", "c_tie_small")))
check("weaker confirmed last of its tier", identical(ranked[[5]], "c_low"))
check("watch after confirmed, strongest first", identical(ranked[6:7], c("w_strong", "w1")))
check("no tier sorts last", identical(ranked[[8]], "none"))
check("score is not a key", !identical(ranked[[1]], "none"))

bad <- g
bad$impact_status[bad$series_id == "c_tie_small"] <- "not_available"
bad$impact_eur[bad$series_id == "c_tie_big"] <- 1
check("euro outside a usable status is ignored",
  identical(bad$series_id[fpa_driver_rank_order(bad)][3:4], c("c_tie_big", "c_tie_small")))

links <- fpa_driver_map_links(g)
links$tier <- g$tier
check("link rows rank like grade rows",
  identical(links$series_id[fpa_driver_rank_order(links)], ranked))
lay <- fpa_driver_map_layout(links)
check("map layout follows the rule inside a line", identical(lay$series_id, ranked))

two <- rbind(transform(links, target_line = "COGS")[1:2, ], links[3:4, ])
lay2 <- fpa_driver_map_layout(two)
check("map layout still groups by line", identical(lay2$target_line, c("COGS", "COGS", "REV", "REV")))

s <- data.frame(
  id = c("dso", "prix", "quantite"), line = c(NA, "REV", NA), up10 = c(NA, 67000000, -7e7),
  stringsAsFactors = FALSE
)
toks <- c("assum:dso", "line:REV", "assum:quantite", "line:COGS")
check("Scénarios levers: euro weight, then name",
  identical(fpa_impact_strength_order(toks, s), c("assum:quantite", "line:REV", "assum:dso", "line:COGS")))

check("empty input", identical(fpa_driver_rank_order(g[0, ]), integer()))

app <- readLines("app.R", encoding = "UTF-8", warn = FALSE)
uses <- sum(grepl("fpa_driver_rank_order(", app, fixed = TRUE))
check("work table, review, tier columns and next series use the rule", uses >= 4L)

cat("PASS", pass, "FAIL", fail, "\n")
if (fail) quit(status = 1)
