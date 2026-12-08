# An edge shows the +10 % amount only when its series id is the lever id.
# Run from the repository root: Rscript tests/check-map-weight-edge.R
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS", label, "\n") } else { fail <<- fail + 1L; cat("FAIL", label, "\n") }
}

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
fpa_shiny_fr_num <- function(x, digits) formatC(as.numeric(x), format = "f", digits = digits, decimal.mark = ",")
grab("^fpa_shiny_eur_compact <- function", "^fpa_shiny_scn_axis_short <- function")

s <- data.frame(
  id = c("prix", "quantite", "cout.variable.pct", "charges.fixes"),
  up10 = c(67005171, 67005171, -136252437, -47772437),
  stringsAsFactors = FALSE
)
prix <- fpa_driver_map_weight_euro("prix", s)
quantite <- fpa_driver_map_weight_euro("quantite", s)
cost <- fpa_driver_map_weight_euro("cout.variable.pct", s)
fixed <- fpa_driver_map_weight_euro("charges.fixes", s)
check("prix carries the compact amount", grepl("67,0 M EUR", prix, fixed = TRUE) && !grepl("Pas chiffr", prix))
check("quantite carries the same amount", identical(quantite, prix))
check("the cost lever id carries its own amount", grepl("136,3 M EUR", cost, fixed = TRUE))
check("the fixed-cost lever id carries its own amount", grepl("47,8 M EUR", fixed, fixed = TRUE))
check("a display name does not match the lever id", identical(fpa_driver_map_weight_euro("Co\u00fbt variable", s), ""))
check("prix_matiere does not match prix", identical(fpa_driver_map_weight_euro("prix_matiere", s), ""))
check("a missing amount stays blank", identical(fpa_driver_map_weight_euro("prix", data.frame(id = "prix", up10 = NA_real_)), ""))
check("an unknown series stays blank", identical(fpa_driver_map_weight_euro("tonnes", s), ""))

cat("PASS", pass, "FAIL", fail, "\n")
if (fail) quit(status = 1)
